(** Topology expansion. *)

open Check_env
open Check_tu_env

type t = {
  topo : Ast.def_topology;
  full_name : string;
  own : Ast.topology_member Ast.node Ast.annotated list;
  members : Ast.topology_member Ast.node Ast.annotated list;
  parts : t list;
  env : tu_env;
  errors : (Ast.loc * string) list;
}

type ctx = {
  root : tu_env;
  expanded : (string, t) Hashtbl.t;
  mutable expanding : string list;  (** Topologies whose expansion has begun. *)
  comps : (string, Ast.def_component_instance * Ast.def_component) Hashtbl.t;
}

let ctx root =
  {
    root;
    expanded = Hashtbl.create 16;
    expanding = [];
    comps = Hashtbl.create 64;
  }

(* ── Full names ────────────────────────────────────────────────────── *)

let split_name full =
  match List.rev (String.split_on_char '.' full) with
  | name :: path -> (List.rev path, name)
  | [] -> ([], full)

let qual_ident_of_name loc full : Ast.qual_ident =
  String.split_on_char '.' full
  |> List.map (Ast.node loc)
  |> Ast.qual_ident_of_list

(** The definition with a full name, and the environment around it. *)
let definition root field full =
  let path, name = split_name full in
  let env = List.fold_left enter_module root path in
  Option.map (fun x -> (env, x)) (SMap.find_opt name (field env))

let full_name env kind (qi : Ast.qual_ident Ast.node) =
  match find_symbol ~want:[ kind ] env qi.data with
  | Some s when s.kind = kind -> Some s.full_name
  | _ -> None

let qualify env kind (qi : Ast.qual_ident Ast.node) =
  match full_name env kind qi with
  | Some full -> { qi with data = qual_ident_of_name qi.loc full }
  | None -> qi

(** Replace an expression by its value, so that it no longer depends on [env].
*)
let reduce env (e : Ast.expr Ast.node) =
  match eval_expr ~scope:"" env e with
  | Val_int n, [] when n >= 0 ->
      { e with data = Ast.Expr_literal (Ast.Lit_int (string_of_int n)) }
  | _ -> e

(* ── Components ────────────────────────────────────────────────────── *)

let resolve_port env (p : Ast.spec_port_instance) : Ast.spec_port_instance =
  match p with
  | Port_general g ->
      Port_general
        {
          g with
          gen_size = Option.map (reduce env) g.gen_size;
          gen_port = Option.map (qualify env Sk_port) g.gen_port;
        }
  | Port_special _ -> p

let interface_ports env qi =
  let rec go visited env (qi : Ast.qual_ident Ast.node) =
    match find env (fun env -> env.interfaces) qi.data with
    | None -> []
    | Some (_, i) when List.memq i visited -> []
    | Some (env, i) ->
        List.concat_map
          (fun ann ->
            let n = Ast.unannotate ann in
            match n.Ast.data with
            | Ast.Intf_spec_port_instance p -> [ (n.loc, resolve_port env p) ]
            | Ast.Intf_spec_import qi -> go (i :: visited) env qi)
          i.Ast.intf_members
  in
  go [] env qi

let resolve_component env (comp : Ast.def_component) =
  let comp_members =
    List.concat_map
      (fun ((pre, n, post) as member) ->
        match n.Ast.data with
        | Ast.Comp_spec_port_instance p ->
            let data = Ast.Comp_spec_port_instance (resolve_port env p) in
            [ (pre, { n with data }, post) ]
        | Ast.Comp_spec_import_interface qi ->
            List.map
              (fun (loc, p) ->
                ([], Ast.node loc (Ast.Comp_spec_port_instance p), []))
              (interface_ports env qi)
        | _ -> [ member ])
      comp.comp_members
  in
  { comp with comp_members }

let instance ctx full =
  match Hashtbl.find_opt ctx.comps full with
  | Some _ as r -> r
  | None ->
      let r =
        Option.bind
          (definition ctx.root (fun env -> env.instances) full)
          (fun (env, (i : Ast.def_component_instance)) ->
            Option.map
              (fun (env, comp) -> (i, resolve_component env comp))
              (find env (fun env -> env.components) i.inst_component.data))
      in
      Option.iter (Hashtbl.replace ctx.comps full) r;
      r

(* ── Members ───────────────────────────────────────────────────────── *)

let instance_names members =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Topo_spec_comp_instance ci ->
          Some (Ast.qual_ident_to_string ci.ci_instance.data, ci)
      | _ -> None)
    members

let connected_instances members =
  let name (p : Ast.port_instance_id Ast.node) =
    Ast.qual_ident_to_string p.data.pid_component.data
  in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Topo_spec_connection_graph (Graph_direct g) ->
          List.concat_map
            (fun ann ->
              let c : Ast.connection = (Ast.unannotate ann).Ast.data in
              [ name c.conn_from_port; name c.conn_to_port ])
            g.graph_connections
      | _ -> [])
    members

(** What another topology gets from this one: no private instance, and nothing
    that is connected to one. *)
let public_members members =
  let hidden =
    List.filter_map
      (fun (name, (ci : Ast.spec_comp_instance)) ->
        if ci.ci_visibility = `Private then Some name else None)
      (instance_names members)
  in
  if hidden = [] then members
  else
    let visible (qi : Ast.qual_ident Ast.node) =
      not (List.mem (Ast.qual_ident_to_string qi.data) hidden)
    in
    let port_visible (p : Ast.port_instance_id Ast.node) =
      visible p.data.pid_component
    in
    List.filter_map
      (fun ((pre, n, post) as member) ->
        match n.Ast.data with
        | Ast.Topo_spec_comp_instance ci ->
            if visible ci.ci_instance then Some member else None
        | Ast.Topo_spec_connection_graph (Graph_direct g) ->
            let graph_connections =
              List.filter
                (fun ann ->
                  let c : Ast.connection = (Ast.unannotate ann).Ast.data in
                  port_visible c.conn_from_port && port_visible c.conn_to_port)
                g.graph_connections
            in
            let data =
              Ast.Topo_spec_connection_graph
                (Graph_direct { g with graph_connections })
            in
            Some (pre, { n with data }, post)
        | _ -> Some member)
      members

(** Keep the last occurrence of each instance, so that a topology can redeclare
    an instance of its parts. *)
let dedup_instances members =
  let seen = Hashtbl.create 16 in
  List.fold_left
    (fun acc member ->
      match (Ast.unannotate member).Ast.data with
      | Ast.Topo_spec_comp_instance ci ->
          let name = Ast.qual_ident_to_string ci.ci_instance.data in
          if Hashtbl.mem seen name then acc
          else (
            Hashtbl.replace seen name ();
            member :: acc)
      | _ -> member :: acc)
    [] (List.rev members)

let rec part_names t =
  List.concat_map (fun p -> p.full_name :: part_names p) t.parts

let rec expand ctx full env (topo : Ast.def_topology) =
  match Hashtbl.find_opt ctx.expanded full with
  | Some t -> t
  | None ->
      ctx.expanding <- full :: ctx.expanding;
      let t = expand_members ctx full env topo in
      ctx.expanding <- List.tl ctx.expanding;
      Hashtbl.replace ctx.expanded full t;
      t

and expand_members ctx full env topo =
  let errors = ref [] in
  let errorf loc fmt =
    Fmt.kstr (fun msg -> errors := (loc, msg) :: !errors) fmt
  in
  let interface_instance (qi : Ast.qual_ident Ast.node) =
    find_symbol ~want:[ Sk_instance; Sk_topology ] env qi.data
  in
  let part (qi : Ast.qual_ident Ast.node) =
    match interface_instance qi with
    | Some { kind = Sk_topology; full_name; _ } ->
        if List.mem full_name ctx.expanding then (
          errorf qi.loc "topology '%s' contains itself" full_name;
          None)
        else
          Option.map
            (fun (env, t) -> (qi.loc, expand ctx full_name env t))
            (definition ctx.root (fun env -> env.topologies) full_name)
    | _ -> None
  in
  let seen = Hashtbl.create 8 in
  let parts =
    List.filter_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Topo_spec_comp_instance { ci_instance = qi; _ }
        | Ast.Topo_spec_top_import qi -> (
            match part qi with
            | Some (loc, t) when Hashtbl.mem seen t.full_name ->
                errorf loc "duplicate instance '%s' in topology" t.full_name;
                None
            | Some (_, t) ->
                Hashtbl.replace seen t.full_name ();
                Some t
            | None -> None)
        | _ -> None)
      topo.Ast.topo_members
  in
  let inner = List.concat_map (fun p -> p.full_name :: part_names p) parts in
  (* [instance.port], or [topology.port] for a port of one of the parts *)
  let port_of_topology loc name port =
    match Hashtbl.find_opt ctx.expanded name with
    | _ when not (List.mem name inner) ->
        errorf loc "instance '%s' not in topology" name;
        None
    | None -> None
    | Some t -> (
        let alias =
          List.find_map
            (fun ann ->
              match (Ast.unannotate ann).Ast.data with
              | Ast.Topo_spec_port p when p.tp_name.data = port ->
                  Some p.tp_port.data
              | _ -> None)
            t.own
        in
        match alias with
        | Some _ -> alias
        | None ->
            errorf loc "'%s' is not a port of topology '%s'" port name;
            None)
  in
  let port (p : Ast.port_instance_id Ast.node) =
    let qi = p.data.pid_component in
    match interface_instance qi with
    | Some { kind = Sk_instance; full_name; _ } ->
        let pid_component =
          { qi with data = qual_ident_of_name qi.loc full_name }
        in
        Some { p with data = { p.data with pid_component } }
    | Some { kind = Sk_topology; full_name; _ } ->
        Option.map
          (fun (target : Ast.port_instance_id) ->
            let at_use (n : _ Ast.node) = { n with Ast.loc = qi.loc } in
            let data =
              {
                Ast.pid_component = at_use target.pid_component;
                pid_port = at_use target.pid_port;
              }
            in
            { p with data })
          (port_of_topology p.loc full_name p.data.pid_port.data)
    | _ -> Some p
  in
  let connection ((pre, n, post) : Ast.connection Ast.node Ast.annotated) =
    let c = n.Ast.data in
    match (port c.conn_from_port, port c.conn_to_port) with
    | Some conn_from_port, Some conn_to_port ->
        let data =
          {
            c with
            conn_from_port;
            conn_to_port;
            conn_from_index = Option.map (reduce env) c.conn_from_index;
            conn_to_index = Option.map (reduce env) c.conn_to_index;
          }
        in
        Some (pre, { n with data }, post)
    | _ -> None
  in
  let qualify_instance = qualify env Sk_instance in
  let channel (qi : Ast.qual_ident Ast.node) =
    match qi.data with
    | Ast.Qualified (inst, name) ->
        { qi with data = Ast.Qualified (qualify_instance inst, name) }
    | Ast.Unqualified _ -> qi
  in
  let packet_member ((pre, n, post) as member) =
    match n.Ast.data with
    | Ast.Tlm_packet p ->
        let packet_channels = List.map channel p.packet_channels in
        let data = Ast.Tlm_packet { p with packet_channels } in
        (pre, { n with data }, post)
    | Ast.Tlm_include _ -> member
  in
  let seen_ports = Hashtbl.create 8 in
  let own =
    List.filter_map
      (fun ((pre, n, post) as member) ->
        let some data = Some (pre, { n with Ast.data }, post) in
        match n.Ast.data with
        | Ast.Topo_spec_top_import _ -> None
        | Ast.Topo_spec_comp_instance ci -> (
            match interface_instance ci.ci_instance with
            | Some { kind = Sk_instance; _ } ->
                let ci_instance = qualify_instance ci.ci_instance in
                some (Ast.Topo_spec_comp_instance { ci with ci_instance })
            | _ -> None)
        | Ast.Topo_spec_connection_graph (Graph_direct g) ->
            let graph_connections =
              List.filter_map connection g.graph_connections
            in
            some
              (Ast.Topo_spec_connection_graph
                 (Graph_direct { g with graph_connections }))
        | Ast.Topo_spec_connection_graph (Graph_pattern p) ->
            let pattern_source = qualify_instance p.pattern_source in
            let pattern_targets = List.map qualify_instance p.pattern_targets in
            some
              (Ast.Topo_spec_connection_graph
                 (Graph_pattern { p with pattern_source; pattern_targets }))
        | Ast.Topo_spec_tlm_packet_set ps ->
            let packet_set_members =
              List.map packet_member ps.packet_set_members
            in
            let packet_set_omit = List.map channel ps.packet_set_omit in
            some
              (Ast.Topo_spec_tlm_packet_set
                 { ps with packet_set_members; packet_set_omit })
        | Ast.Topo_spec_port p ->
            let name = p.tp_name.data in
            if Hashtbl.mem seen_ports name then (
              errorf p.tp_name.loc "duplicate topology port '%s'" name;
              None)
            else (
              Hashtbl.replace seen_ports name ();
              Option.bind (port p.tp_port) (fun tp_port ->
                  some (Ast.Topo_spec_port { p with tp_port })))
        | Ast.Topo_spec_include _ -> Some member)
      topo.Ast.topo_members
  in
  let members =
    dedup_instances
      (List.concat_map (fun p -> public_members p.members) parts @ own)
  in
  (* An instance is found by its full name in [env], and its component by the
     same name. *)
  let env =
    List.fold_left
      (fun env full ->
        match instance ctx full with
        | None -> env
        | Some (i, comp) ->
            let inst_component =
              Ast.node i.inst_component.loc
                (Ast.Unqualified (Ast.node i.inst_component.loc full))
            in
            {
              env with
              instances = SMap.add full { i with inst_component } env.instances;
              components = SMap.add full comp env.components;
            })
      { ctx.root with instances = SMap.empty }
      (instance_names members |> List.map fst
      |> List.append (connected_instances own))
  in
  let errors = List.rev !errors in
  { topo; full_name = full; own; members; parts; env; errors }

(* ── Entry points ──────────────────────────────────────────────────── *)

(** The topologies of a translation unit, with their full name and scope. *)
let topologies root (tu : Ast.translation_unit) =
  let rec walk ~path env members =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Mod_def_topology t -> [ (path ^ t.topo_name.data, env, t) ]
        | Ast.Mod_def_module m ->
            let name = m.module_name.data in
            let path = path ^ name ^ "." in
            walk ~path (enter_module env name) m.module_members
        | _ -> [])
      members
  in
  walk ~path:"" root (merge_modules tu.tu_members)

let expand_all (tu : Ast.translation_unit) =
  let root = build_tu_env tu.tu_members in
  let ctx = ctx root in
  List.map (fun (full, env, t) -> expand ctx full env t) (topologies root tu)

(* ── Connections ───────────────────────────────────────────────────── *)

type endpoint = { instance : string; port : string; index : int option }
type connection = { graph : string; from : endpoint; to_ : endpoint }

let pattern_graphs : Ast.graph_pattern_kind -> string list = function
  | Pattern_command -> [ "Command"; "CommandRegistration"; "CommandResponse" ]
  | Pattern_event -> [ "Events" ]
  | Pattern_health -> [ "Health" ]
  | Pattern_param -> [ "Parameters" ]
  | Pattern_telemetry -> [ "Telemetry" ]
  | Pattern_text_event -> [ "TextEvents" ]
  | Pattern_time -> [ "Time" ]

let ports (comp : Ast.def_component) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Comp_spec_port_instance p -> Some p
      | _ -> None)
    comp.comp_members

let special_port comp kind =
  List.find_map
    (function
      | Ast.Port_special s when s.special_kind = kind ->
          Some s.special_name.data
      | _ -> None)
    (ports comp)

(* The general port of a type, in a direction: what a pattern connects to. *)
let typed_port comp ~input ty =
  let names =
    List.filter_map
      (function
        | Ast.Port_general
            ({ gen_port = Some qi; gen_kind; gen_name; _ } :
              Ast.port_instance_general)
          when Ast.qual_ident_to_string qi.data = ty
               && gen_kind <> Output = input ->
            Some gen_name.data
        | _ -> None)
      (ports comp)
  in
  match names with [ name ] -> Some name | _ -> None

type item = {
  graph : string;
  from_ : string * string;
  to_ : string * string;
  src : int option * int option;
  mutable num_from : int option;
  mutable num_to : int option;
  loc : Ast.loc;
  unmatched : bool;
}
(** A connection being numbered. [src] are the numbers written in the source,
    which order the connections; [num] are those assigned so far. *)

let int_of_index (e : Ast.expr Ast.node option) =
  match e with
  | Some { Ast.data = Ast.Expr_literal (Ast.Lit_int s); _ } ->
      int_of_string_opt s
  | _ -> None

let direct_items members =
  let ends (p : Ast.port_instance_id Ast.node) =
    (Ast.qual_ident_to_string p.data.pid_component.data, p.data.pid_port.data)
  in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Topo_spec_connection_graph (Graph_direct g) ->
          List.map
            (fun ann ->
              let n = Ast.unannotate ann in
              let c : Ast.connection = n.Ast.data in
              let f = int_of_index c.conn_from_index in
              let t = int_of_index c.conn_to_index in
              {
                graph = g.graph_name.data;
                from_ = ends c.conn_from_port;
                to_ = ends c.conn_to_port;
                src = (f, t);
                num_from = f;
                num_to = t;
                loc = n.loc;
                unmatched = c.conn_unmatched;
              })
            g.graph_connections
      | _ -> [])
    members

let pattern_items env members loc kind source targets =
  let comp name = SMap.find_opt name env.components in
  let targets =
    if targets <> [] then targets else List.map fst (instance_names members)
  in
  let item graph from_ to_ =
    {
      graph;
      from_;
      to_;
      src = (None, None);
      num_from = None;
      num_to = None;
      loc;
      unmatched = false;
    }
  in
  let each f =
    List.filter_map (fun t -> Option.bind (comp t) (fun tc -> f t tc)) targets
  in
  match comp source with
  | None -> []
  | Some scomp -> (
      let input = typed_port scomp ~input:true in
      let output = typed_port scomp ~input:false in
      (* [special -> source input], for each target with the special port *)
      let into graph kind ty =
        match input ty with
        | None -> []
        | Some sport ->
            each (fun t tc ->
                Option.map
                  (fun tport -> item graph (t, tport) (source, sport))
                  (special_port tc kind))
      in
      let open Ast in
      match kind with
      | Pattern_command ->
          (match output "Fw.Cmd" with
            | None -> []
            | Some sport ->
                each (fun t tc ->
                    Option.map
                      (fun tport -> item "Command" (source, sport) (t, tport))
                      (special_port tc Command_recv)))
          @ into "CommandRegistration" Command_reg "Fw.CmdReg"
          @ into "CommandResponse" Command_resp "Fw.CmdResponse"
      | Pattern_event -> into "Events" Event "Fw.Log"
      | Pattern_param ->
          into "Parameters" Param_get "Fw.PrmGet"
          @ into "Parameters" Param_set "Fw.PrmSet"
      | Pattern_telemetry -> into "Telemetry" Telemetry "Fw.Tlm"
      | Pattern_text_event -> into "TextEvents" Text_event "Fw.LogText"
      | Pattern_time -> into "Time" Time_get "Fw.Time"
      | Pattern_health -> (
          match (input "Svc.Ping", output "Svc.Ping") with
          | Some sin, Some sout ->
              List.concat
                (each (fun t tc ->
                     match
                       ( t <> source,
                         typed_port tc ~input:true "Svc.Ping",
                         typed_port tc ~input:false "Svc.Ping" )
                     with
                     | true, Some tin, Some tout ->
                         Some
                           [
                             item "Health" (t, tout) (source, sin);
                             item "Health" (source, sout) (t, tin);
                           ]
                     | _ -> None))
          | _ -> []))

(* Spec §5.16.2 step 9: a pattern adds only the connections not already
   there. *)
let items env members =
  let direct = direct_items members in
  let same a b = a.from_ = b.from_ && a.to_ = b.to_ in
  List.fold_left
    (fun acc ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Topo_spec_connection_graph (Graph_pattern p) ->
          let name (qi : Ast.qual_ident Ast.node) =
            Ast.qual_ident_to_string qi.data
          in
          let loc = (Ast.unannotate ann).Ast.loc in
          let made =
            pattern_items env members loc p.pattern_kind (name p.pattern_source)
              (List.map name p.pattern_targets)
          in
          acc @ List.filter (fun i -> not (List.exists (same i) acc)) made
      | _ -> acc)
    direct members

(* ── Port numbering (spec §5.16.2, automatic numbering of ports) ─────── *)

(* Spec §5.16.4: endpoints by full name, then by the number written in the
   source when both have one; connections by their output, then their input
   endpoint. Connections equal in this order keep their order. *)
let compare_items a b =
  let endpoint (i, p) n (i', p') n' =
    match String.compare (i ^ "." ^ p) (i' ^ "." ^ p') with
    | 0 -> ( match (n, n') with Some n, Some n' -> Int.compare n n' | _ -> 0)
    | c -> c
  in
  match endpoint a.from_ (fst a.src) b.from_ (fst b.src) with
  | 0 -> endpoint a.to_ (snd a.src) b.to_ (snd b.src)
  | c -> c

let port_size env (inst, port) =
  match SMap.find_opt inst env.components with
  | None -> max_int
  | Some comp -> (
      let size =
        List.find_map
          (function
            | Ast.Port_general g when g.gen_name.data = port -> (
                match int_of_index g.gen_size with
                | Some n -> Some n
                | None -> Some (if g.gen_size = None then 1 else max_int))
            | Ast.Port_special s when s.special_name.data = port -> Some 1
            | _ -> None)
          (ports comp)
      in
      match size with Some n -> n | None -> max_int)

(* The number of [i] at the end that is port [at], and how to set it. *)
let at_end at i =
  if i.from_ = at then Some (i.num_from, fun n -> i.num_from <- Some n)
  else if i.to_ = at then Some (i.num_to, fun n -> i.num_to <- Some n)
  else None

let other_instance at i = if i.from_ = at then fst i.to_ else fst i.from_

let used items at =
  List.filter_map
    (fun i -> match at_end at i with Some (n, _) -> n | None -> None)
    items

let lowest ~size used =
  let rec go n =
    if n >= size then None else if List.mem n used then go (n + 1) else Some n
  in
  go 0

let matched_numbering env members items error =
  let errorf loc fmt = Fmt.kstr (error loc) fmt in
  List.iter
    (fun (inst, _) ->
      match SMap.find_opt inst env.components with
      | None -> ()
      | Some comp ->
          List.iter
            (fun ann ->
              match (Ast.unannotate ann).Ast.data with
              | Ast.Comp_spec_port_matching m ->
                  let p1 = (inst, m.match_port1.data)
                  and p2 = (inst, m.match_port2.data) in
                  let at p = List.filter (fun i -> at_end p i <> None) items in
                  let at1 = at p1 and at2 = at p2 in
                  List.iter
                    (fun (p, at) ->
                      let ns = used at p in
                      List.iter
                        (fun n ->
                          if List.length (List.filter (( = ) n) ns) > 1 then
                            errorf (List.hd at).loc
                              "duplicate port number %d at %s.%s" n (fst p)
                              (snd p))
                        (List.sort_uniq Int.compare ns))
                    [ (p1, at1); (p2, at2) ];
                  let m1 = List.filter (fun i -> not i.unmatched) at1 in
                  let m2 = List.filter (fun i -> not i.unmatched) at2 in
                  let pairs =
                    List.filter_map
                      (fun c1 ->
                        let other = other_instance p1 c1 in
                        match
                          List.filter
                            (fun c2 -> other_instance p2 c2 = other)
                            m2
                        with
                        | [ c2 ] -> Some (c1, c2)
                        | [] ->
                            errorf c1.loc
                              "no match for this connection at port %s.%s" inst
                              (snd p2);
                            None
                        | _ ->
                            errorf c1.loc
                              "several connections at port %s.%s match this one"
                              inst (snd p2);
                            None)
                      m1
                  in
                  List.iter
                    (fun c2 ->
                      if not (List.exists (fun (_, c) -> c == c2) pairs) then
                        errorf c2.loc
                          "no match for this connection at port %s.%s" inst
                          (snd p1))
                    m2;
                  let size = min (port_size env p1) (port_size env p2) in
                  let unnumbered =
                    List.filter
                      (fun (c1, c2) ->
                        match (at_end p1 c1, at_end p2 c2) with
                        | Some (Some n1, _), Some (Some n2, _) ->
                            if n1 <> n2 then
                              errorf c1.loc
                                "port numbers %d at %s.%s and %d at %s.%s do \
                                 not match"
                                n1 inst (snd p1) n2 inst (snd p2);
                            false
                        | Some (Some n, _), Some (None, set) ->
                            if List.mem n (used items p2) then
                              errorf c2.loc
                                "port number %d is already used at %s.%s" n inst
                                (snd p2)
                            else set n;
                            false
                        | Some (None, set), Some (Some n, _) ->
                            if List.mem n (used items p1) then
                              errorf c1.loc
                                "port number %d is already used at %s.%s" n inst
                                (snd p1)
                            else set n;
                            false
                        | _ -> true)
                      pairs
                  in
                  List.iter
                    (fun (c1, c2) ->
                      match lowest ~size (used items p1 @ used items p2) with
                      | Some n -> (
                          match (at_end p1 c1, at_end p2 c2) with
                          | Some (_, s1), Some (_, s2) ->
                              s1 n;
                              s2 n
                          | _ -> ())
                      | None ->
                          errorf c1.loc
                            "no port number available at %s.%s and %s.%s" inst
                            (snd p1) inst (snd p2))
                    (List.stable_sort
                       (fun (a, _) (b, _) -> compare_items a b)
                       unnumbered)
              | _ -> ())
            comp.comp_members)
    (instance_names members)

let general_numbering env items =
  List.iter
    (fun i ->
      (if i.num_from = None then
         let at = i.from_ in
         let used =
           List.filter_map
             (fun j -> if j.from_ = at then j.num_from else None)
             items
         in
         i.num_from <- lowest ~size:(port_size env at) used);
      if i.num_to = None then i.num_to <- Some 0)
    (List.stable_sort compare_items items)

let numbered env members =
  let errors = ref [] in
  let error loc msg = errors := (loc, msg) :: !errors in
  let items = items env members in
  matched_numbering env members items error;
  general_numbering env items;
  let endpoint (instance, port) index = { instance; port; index } in
  let conns =
    List.map
      (fun i ->
        ({
           graph = i.graph;
           from = endpoint i.from_ i.num_from;
           to_ = endpoint i.to_ i.num_to;
         }
          : connection))
      items
  in
  (conns, List.rev !errors)

let connections env members = fst (numbered env members)
let numbering_errors env members = snd (numbered env members)
