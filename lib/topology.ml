open Check_env
open Check_tu_env

type t = {
  topo : Ast.def_topology;
  full_name : string;
  own : Ast.topology_member Ast.node Ast.annotated list;
  members : Ast.topology_member Ast.node Ast.annotated list;
  parts : t list;
  env : tu_env;
  components : Ast.def_component SMap.t;
  errors : (Ast.loc * string) list;
}

type ctx = {
  root : tu_env;
  expanded : (Ast.loc, t) Hashtbl.t;
      (** The expansions, by the location of the name of their definition. *)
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

(* The contexts of the translation units still alive, by physical identity, so
   that each consumer of a unit shares its expansions. *)
module Units = Ephemeron.K1.Make (struct
  type t = Ast.translation_unit

  let equal = ( == )
  let hash = Hashtbl.hash
end)

let units = Units.create 4

let of_translation_unit (tu : Ast.translation_unit) =
  match Units.find_opt units tu with
  | Some c -> c
  | None ->
      let c = ctx (build_tu_env tu.tu_members) in
      Units.replace units tu c;
      c

let root c = c.root

let qual_ident_of_name loc full =
  Ast.qual_ident_of_path loc (String.split_on_char '.' full)

let definition g root full = named g root (String.split_on_char '.' full)

let qualify env kind (qi : Ast.qual_ident Ast.node) =
  match full_name_of kind env qi.data with
  | Some full -> { qi with data = qual_ident_of_name qi.loc full }
  | None -> qi

(** [value env e] is [e] as the literal of its value in [env], negated when the
    value is negative, when that value is a number, a Boolean or a string, so
    that it does not depend on [env]. *)
let value env (e : Ast.expr Ast.node) =
  let literal l = { e with data = Ast.Literal l } in
  let signed negative l =
    if negative then { e with data = Ast.Unop (Minus, literal l) }
    else literal l
  in
  match fst (eval_expr ~scope:[] env e) with
  | Int n -> signed (n < 0) (Int (string_of_int (abs n)))
  | Float f ->
      signed (f < 0.)
        (Fmt.kstr (fun s : Ast.literal -> Float s) "%.17g" (Float.abs f))
  | Bool b -> literal (Bool b)
  | String s -> literal (String s)
  | Enum _ | Array _ | Struct _ | Unknown -> e

let resolve_port env (p : Ast.spec_port_instance) : Ast.spec_port_instance =
  match p with
  | General g ->
      General
        {
          g with
          size = Option.map (value env) g.size;
          port = Option.map (qualify env Port) g.port;
          priority = Option.map (value env) g.priority;
        }
  | Special s -> Special { s with priority = Option.map (value env) s.priority }

let interface_members env (qi : Ast.qual_ident Ast.node) =
  List.map
    (fun (env, (pre, (n : _ Ast.node), post)) ->
      (pre, { n with data = resolve_port env n.data }, post))
    (interface_ports env qi.data)

let resolve_component env (comp : Ast.def_component) =
  let comp_members =
    List.concat_map
      (fun ((pre, n, post) as member) ->
        match n.Ast.data with
        | Ast.Spec_port_instance p ->
            let data = Ast.Spec_port_instance (resolve_port env p) in
            [ (pre, { n with data }, post) ]
        | Ast.Spec_import_interface qi ->
            List.map
              (fun (_, (n : _ Ast.node), _) ->
                ([], { n with data = Ast.Spec_port_instance n.data }, []))
              (interface_members env qi)
        | _ -> [ member ])
      comp.members
  in
  { comp with members = comp_members }

type instance_def = {
  inst : Ast.def_component_instance;
  inst_env : tu_env;
  comp_name : string;
  comp : Ast.def_component;
  comp_env : tu_env;
}

let instance_def ctx full =
  match definition `Instance ctx.root full with
  | Some (inst_env, { def = Instance_def inst; _ }) -> (
      let qi = inst.component in
      match find `Component inst_env qi.data with
      | Some (comp_env, ({ def = Component_def comp; _ } as s)) ->
          let comp_name = Check_tu_env.full_name s in
          Ok { inst; inst_env; comp_name; comp; comp_env }
      | Some _ | None ->
          Fmt.error "component %s not found" (Ast.string_of_qual_ident qi.data))
  | Some _ | None -> Stdlib.Error "no such instance"

let instance ctx full =
  match Hashtbl.find_opt ctx.comps full with
  | Some _ as r -> r
  | None ->
      let r =
        Option.map
          (fun d -> (d.inst, resolve_component d.comp_env d.comp))
          (Result.to_option (instance_def ctx full))
      in
      Option.iter (Hashtbl.replace ctx.comps full) r;
      r

let instance_names members =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Comp_instance ci ->
          Some (Ast.string_of_qual_ident ci.instance.data, ci)
      | _ -> None)
    members

let pp ppf t =
  let instance ppf (name, _) = Fmt.pf ppf "@,instance %s" name in
  Fmt.pf ppf "@[<v>@[<v 2>topology %s {%a@]@,}@]" t.full_name
    Fmt.(list ~sep:nop instance)
    (instance_names t.members)

let connection_ends members =
  let name (p : Ast.port_instance_id Ast.node) =
    Ast.string_of_qual_ident p.data.component.data
  in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Connection_graph (Direct g) ->
          List.concat_map
            (fun ann ->
              let c : Ast.connection = (Ast.unannotate ann).Ast.data in
              [ name c.from_port; name c.to_port ])
            g.graph_connections
      | _ -> [])
    members

(** Keep the last occurrence of each instance, so that a topology can redeclare
    an instance of its parts. *)
let dedup_instances members =
  let seen = Hashtbl.create 16 in
  List.fold_left
    (fun acc member ->
      match (Ast.unannotate member).Ast.data with
      | Ast.Comp_instance ci ->
          let name = Ast.string_of_qual_ident ci.instance.data in
          if Hashtbl.mem seen name then acc
          else (
            Hashtbl.replace seen name ();
            member :: acc)
      | _ -> member :: acc)
    [] (List.rev members)

(* The topologies that [parts] are and contain, at any depth, each once and
   after those that it contains. *)
let transitive_parts parts =
  let rec add acc t =
    if List.exists (fun p -> p.full_name = t.full_name) acc then acc
    else t :: List.fold_left add acc t.parts
  in
  List.rev (List.fold_left add [] parts)

(** [errorf error loc fmt] reports the message [fmt] at [loc] to [error]. *)
let errorf error loc fmt = Fmt.kstr (error loc) fmt

let interface_instance env (qi : Ast.qual_ident Ast.node) =
  symbol `Instance env qi.data

(** [port_of_topology error ~inner loc name port] is the instance port that the
    port [port] of the topology [name] stands for, if its instance is in that
    topology: the topology reports it otherwise. [inner] is the expansions of
    the topologies in scope. *)
let port_of_topology error ~inner loc name port =
  match List.find_opt (fun t -> t.full_name = name) inner with
  | None ->
      errorf error loc "instance '%s' not in topology" name;
      None
  | Some t -> (
      let alias =
        List.find_map
          (fun (ann : Ast.topology_member Ast.node Ast.annotated) ->
            match (Ast.unannotate ann).Ast.data with
            | Ast.Port p when p.name.data = port -> Some p.port.data
            | _ -> None)
          t.own
      in
      let member (p : Ast.port_instance_id) =
        List.mem_assoc
          (Ast.string_of_qual_ident p.component.data)
          (instance_names t.members)
      in
      match alias with
      | Some p when member p -> alias
      | Some _ -> None
      | None ->
          errorf error loc "'%s' is not a port of topology '%s'" port name;
          None)

(** [defined env error qi] is [true] iff [qi] names an instance or a topology.
    It reports to [error] what [qi] names otherwise. *)
let defined env error (qi : Ast.qual_ident Ast.node) =
  match check_symbol_as Instance ~scope:[] env qi with
  | [] -> true
  | ds ->
      List.iter (fun (d : diagnostic) -> error d.loc d.msg) ds;
      false

(** [resolve_port_id env error ~inner p] is [p], [instance.port] or
    [topology.port], as a port of an instance named by its full name, or [None]
    when it names no instance or topology. *)
let resolve_port_id env error ~inner (p : Ast.port_instance_id Ast.node) =
  let qi = p.data.component in
  match interface_instance env qi with
  | Some ({ def = Instance_def _; _ } as s) ->
      let full_name = Check_tu_env.full_name s in
      let pid_component =
        { qi with data = qual_ident_of_name qi.loc full_name }
      in
      Some { p with data = { p.data with component = pid_component } }
  | Some ({ def = Topology_def _; _ } as s) ->
      let full_name = Check_tu_env.full_name s in
      Option.map
        (fun (target : Ast.port_instance_id) ->
          let at_use (n : _ Ast.node) = { n with Ast.loc = qi.loc } in
          let data =
            {
              Ast.component = at_use target.component;
              port = at_use target.port;
            }
          in
          { p with data })
        (port_of_topology error ~inner p.loc full_name p.data.port.data)
  | _ -> if defined env error qi then Some p else None

let resolve_connection env ~port
    ((pre, n, post) : Ast.connection Ast.node Ast.annotated) =
  let c = n.Ast.data in
  match (port c.from_port, port c.to_port) with
  | Some conn_from_port, Some conn_to_port ->
      let data =
        {
          c with
          from_port = conn_from_port;
          to_port = conn_to_port;
          from_index = Option.map (value env) c.from_index;
          to_index = Option.map (value env) c.to_index;
        }
      in
      Some (pre, { n with data }, post)
  | _ -> None

(* The channel [qi] with the full name of its instance, or [None] when its
   instance is not defined. *)
let channel env error (qi : Ast.qual_ident Ast.node) =
  match qi.data with
  | Ast.Qualified (inst, name) ->
      if defined env error inst then
        Some { qi with data = Ast.Qualified (qualify env Instance inst, name) }
      else None
  | Ast.Unqualified _ | Ast.Absolute _ -> Some qi

let qualify_packet_set env error (ps : Ast.spec_tlm_packet_set) =
  let channel = channel env error in
  let packet_member ((pre, n, post) as member) =
    match n.Ast.data with
    | Ast.Packet p ->
        let packet_channels = List.filter_map channel p.channels in
        let data = Ast.Packet { p with channels = packet_channels } in
        (pre, { n with data }, post)
    | Ast.Include _ -> member
  in
  let packet_set_members = List.map packet_member ps.members in
  let packet_set_omit = List.filter_map channel ps.omit in
  { ps with members = packet_set_members; omit = packet_set_omit }

(** [own_member env error ~port seen_ports member] is [member] with full names
    for its instances and ports, or [None] when it is an import, names no
    instance, or is a duplicate of a port in [seen_ports]. It reports to [error]
    the instances of connections, ports and packet channels that are not
    defined. *)
let own_member env error ~port seen_ports
    ((pre, (n : Ast.topology_member Ast.node), post) as member) =
  let some (data : Ast.topology_member) =
    Some (pre, { n with Ast.data }, post)
  in
  let qualify_instance = qualify env Instance in
  match n.Ast.data with
  | Ast.Top_import _ -> None
  | Ast.Comp_instance ci -> (
      match interface_instance env ci.instance with
      | Some { def = Instance_def _; _ } ->
          let instance = qualify_instance ci.instance in
          let params = List.map (fun (p, v) -> (p, value env v)) ci.params in
          some (Ast.Comp_instance { instance; params })
      | _ -> None)
  | Ast.Connection_graph (Direct g) ->
      let graph_connections =
        List.filter_map (resolve_connection env ~port) g.graph_connections
      in
      some (Ast.Connection_graph (Direct { g with graph_connections }))
  | Ast.Connection_graph (Pattern p) ->
      if not (defined env error p.pattern_source) then None
      else
        let pattern_source = qualify_instance p.pattern_source in
        let pattern_targets =
          List.filter (defined env error) p.pattern_targets
          |> List.map qualify_instance
        in
        some
          (Ast.Connection_graph
             (Pattern { p with pattern_source; pattern_targets }))
  | Ast.Tlm_packet_set ps ->
      some (Ast.Tlm_packet_set (qualify_packet_set env error ps))
  | Ast.Port p ->
      let name = p.name.data in
      if Hashtbl.mem seen_ports name then (
        errorf error p.name.loc "duplicate topology port '%s'" name;
        None)
      else (
        Hashtbl.replace seen_ports name ();
        Option.bind (port p.port) (fun tp_port ->
            some (Ast.Port { p with port = tp_port })))
  | Ast.Include _ -> Some member

(** [unique_members env error members] is [members] without the instances and
    imports that name an instance or a topology that one before them names. It
    reports each to [error] as fpp-check does, at the second. *)
let unique_members env error members =
  let seen = Hashtbl.create 8 in
  List.filter
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Comp_instance { instance = qi; _ } | Ast.Top_import qi -> (
          match interface_instance env qi with
          | Some s -> (
              let full_name = Check_tu_env.full_name s in
              match Hashtbl.find_opt seen full_name with
              | Some (first : Ast.loc) ->
                  errorf error n.loc
                    "duplicate instance '%s' in topology (first at %a)"
                    (Check_tu_env.unqualified_name s)
                    Ast.pp_loc first;
                  false
              | None ->
                  Hashtbl.replace seen full_name n.loc;
                  true)
          | None -> true)
      | _ -> true)
    members

(** [instance_components ctx members own] is the component of each instance of
    [members], or connected in [own], by the full name of the instance. *)
let instance_components ctx members own =
  List.fold_left
    (fun components full ->
      match instance ctx full with
      | None -> components
      | Some (_, comp) -> SMap.add full comp components)
    SMap.empty
    (instance_names members |> List.map fst |> List.append (connection_ends own))

let rec expand ctx full env (topo : Ast.def_topology) =
  match Hashtbl.find_opt ctx.expanded topo.name.loc with
  | Some t -> t
  | None ->
      let outer = ctx.expanding in
      ctx.expanding <- full :: outer;
      let t =
        Fun.protect
          ~finally:(fun () -> ctx.expanding <- outer)
          (fun () -> expand_members ctx full env topo)
      in
      Hashtbl.replace ctx.expanded topo.name.loc t;
      t

and expand_members ctx full env topo =
  let errors = ref [] in
  let error loc msg = errors := (loc, msg) :: !errors in
  let unique = unique_members env error topo.Ast.members in
  let parts = expand_parts ctx env unique in
  let transitive = transitive_parts parts in
  let port = resolve_port_id env error ~inner:transitive in
  let seen_ports = Hashtbl.create 8 in
  let own = List.filter_map (own_member env error ~port seen_ports) unique in
  let members =
    dedup_instances (List.concat_map (fun p -> p.own) transitive @ own)
  in
  let components = instance_components ctx members own in
  let errors = List.rev !errors in
  {
    topo;
    full_name = full;
    own;
    members;
    parts;
    env = ctx.root;
    components;
    errors;
  }

(** [expand_parts ctx env members] is the expansions of the topologies that
    [members] contains directly. *)
and expand_parts ctx env members =
  let part (qi : Ast.qual_ident Ast.node) =
    match interface_instance env qi with
    | Some ({ def = Topology_def t; _ } as s) ->
        let full_name = Check_tu_env.full_name s in
        (* A cycle, which {!Check_sym} reports. *)
        if List.mem full_name ctx.expanding then None
        else
          Option.map
            (fun (env, _) -> expand ctx full_name env t)
            (definition `Instance ctx.root full_name)
    | _ -> None
  in
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Comp_instance { instance = qi; _ } | Ast.Top_import qi -> part qi
      | _ -> None)
    members

(** The topologies of a translation unit, with their full name and scope. *)
let scoped_topologies root (tu : Ast.translation_unit) =
  let topology ~scope env (n : Ast.module_member Ast.node) =
    match n.data with
    | Ast.Def_topology t -> [ (qualified scope t.name.data, env, t) ]
    | _ -> []
  in
  in_scopes topology ~scope:[] root (merge_modules tu.tu_members)

let expand_all (tu : Ast.translation_unit) =
  let ctx = of_translation_unit tu in
  List.map
    (fun (full, env, t) -> expand ctx full env t)
    (scoped_topologies ctx.root tu)

let topologies tu =
  List.map
    (fun (full, _, t) -> (full, t))
    (scoped_topologies (of_translation_unit tu).root tu)

let find all (topo : Ast.def_topology) =
  match List.find_opt (fun t -> t.topo == topo) all with
  | Some _ as t -> t
  | None -> List.find_opt (fun t -> t.topo.name.loc = topo.name.loc) all

let instances t =
  List.filter_map
    (fun (name, _) ->
      Option.map (fun comp -> (name, comp)) (SMap.find_opt name t.components))
    (instance_names t.members)

type endpoint = { instance : string; port : string; index : int option }
type connection = { graph : string; from : endpoint; to_ : endpoint }

(* The port instances written in [comp]. *)
let own_ports (comp : Ast.def_component) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance p -> Some p
      | _ -> None)
    comp.members

let port (comp : Ast.def_component) name =
  List.find_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Spec_port_instance p when (Ast.port_instance_name p).data = name ->
          Some { n with data = p }
      | _ -> None)
    comp.members

let special_port comp kind =
  List.find_map
    (function
      | Ast.Special s when s.kind = kind -> Some s.name.data | _ -> None)
    (own_ports comp)

(* A port as the general port it stands for. *)
let general : Ast.spec_port_instance -> Ast.port_instance_general = function
  | General g -> g
  | Special s -> general_of_special s

let port_size env comp name =
  Option.bind (port comp name) (fun p ->
      Check_tu_env.port_size env (general p.Ast.data))

type item = {
  graph : string;
  from_ : string * string;
  to_ : string * string;
  src : int option * int option;
  mutable num_from : int option;
  mutable num_to : int option;
  loc : Ast.loc;
  ends : Ast.loc * Ast.loc;
  unmatched : bool;
}
(** A connection being numbered. [src] are the numbers written in the source,
    which order the connections; [num] are those assigned so far. [ends] are the
    locations of its two ends. *)

let direct_items env members =
  let int_of_index e =
    Option.bind e (fun e ->
        fst (eval_nonneg_int32 ~scope:[] env e "port number"))
  in
  let ends (p : Ast.port_instance_id Ast.node) =
    (Ast.string_of_qual_ident p.data.component.data, p.data.port.data)
  in
  List.concat_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Connection_graph (Direct g) ->
          List.map
            (fun ann ->
              let n = Ast.unannotate ann in
              let c : Ast.connection = n.Ast.data in
              let f = int_of_index c.from_index in
              let t = int_of_index c.to_index in
              {
                graph = g.graph_name.data;
                from_ = ends c.from_port;
                to_ = ends c.to_port;
                src = (f, t);
                num_from = f;
                num_to = t;
                loc = n.loc;
                ends = (c.from_port.loc, c.to_port.loc);
                unmatched = c.unmatched;
              })
            g.graph_connections
      | _ -> [])
    members

(* What a pattern needs of an instance: the one port of a type in a
   direction, [what] it is for, or a special port. *)
type need =
  | Typed of { what : string; input : bool; ty : string }
  | Special_port of Ast.special_port_kind

(* FPP spec "Pattern graph specifiers", as fpp-check resolves them: the ports
   that a pattern of kind [kind] needs at its source and at each target, in
   the order that fpp-check looks for them, and the connections it makes, each
   with its graph, its ports at the source and at the target, and whether it
   goes into the source. *)
let pattern (kind : Ast.graph_pattern_kind) =
  let typed what ~input ty = Typed { what; input; ty } in
  (* The port of the type of the special port [k], for [what], by default the
     keywords of [k]. *)
  let typed_as ?what (k : Ast.special_port_kind) ~input =
    let what = Option.value what ~default:(Ast.string_of_special_port_kind k) in
    typed what ~input (String.concat "." (special_port_type k))
  in
  let into graph (kind : Ast.special_port_kind) =
    let input = typed_as kind ~input:true in
    ( [ input ],
      [ Special_port kind ],
      [ (graph, input, Special_port kind, true) ] )
  in
  match kind with
  | Command ->
      let reg = typed_as Command_reg ~input:true
      and send = typed_as ~what:"command send" Command_recv ~input:false
      and resp = typed_as Command_resp ~input:true in
      let reg_out = Special_port Command_reg
      and recv = Special_port Command_recv
      and resp_out = Special_port Command_resp in
      ( [ reg; send; resp ],
        [ reg_out; recv; resp_out ],
        [
          ("Command", send, recv, false);
          ("CommandRegistration", reg, reg_out, true);
          ("CommandResponse", resp, resp_out, true);
        ] )
  | Event -> into "Events" Event
  | Health ->
      let ping_in = typed "ping" ~input:true "Svc.Ping"
      and ping_out = typed "ping" ~input:false "Svc.Ping" in
      ( [ ping_in; ping_out ],
        [ ping_in; ping_out ],
        [
          ("Health", ping_in, ping_out, true);
          ("Health", ping_out, ping_in, false);
        ] )
  | Param ->
      let get, get_out, _ = into "Parameters" Param_get
      and set, set_out, _ = into "Parameters" Param_set in
      let link (s, t) = ("Parameters", s, t, true) in
      ( get @ set,
        get_out @ set_out,
        List.map link (List.combine (get @ set) (get_out @ set_out)) )
  | Telemetry -> into "Telemetry" Telemetry
  | Text_event -> into "TextEvents" Text_event
  | Time -> into "Time" Time_get

(* The port that [need] names on the instance [inst] of [comp], or why there
   is none, as fpp-check words it. *)
let needed_port inst comp need =
  let inst = snd (Ast.split_name inst) in
  let missing what = Fmt.error "instance %s has no %s port" inst what in
  match need with
  | Special_port kind -> (
      match special_port comp kind with
      | Some name -> Ok name
      | None -> missing (Ast.string_of_special_port_kind kind))
  | Typed { what; input; ty } -> (
      let what = what ^ if input then " input" else " output" in
      let names =
        List.filter_map
          (fun p ->
            match general p with
            | { port = Some qi; kind; name; _ }
              when Ast.string_of_qual_ident qi.data = ty
                   && kind <> Output = input ->
                Some name.data
            | _ -> None)
          (own_ports comp)
      in
      match names with
      | [ name ] -> Ok name
      | [] -> missing what
      | names ->
          Fmt.error "ambiguous pattern: instance %s has %s ports %s" inst what
            (String.concat ", " names))

(* The ports [needs] of the instance [inst] of [comp], or the error of the
   first that it lacks, at [loc]. *)
let needed_ports loc inst comp needs =
  List.fold_left
    (fun acc need ->
      Result.bind acc (fun found ->
          match needed_port inst comp need with
          | Ok port -> Ok ((need, port) :: found)
          | Error msg -> Error (loc, msg)))
    (Ok []) needs

(* A connection that a pattern at [loc] makes. *)
let pattern_item loc graph from_ to_ =
  {
    graph;
    from_;
    to_;
    src = (None, None);
    num_from = None;
    num_to = None;
    loc;
    ends = (loc, loc);
    unmatched = false;
  }

(* The targets [targets] of a pattern at [loc], each with the ports [needs],
   or the error of the first that lacks one; without [targets], the instances
   of [members] that have them. [comp] is the component of an instance. *)
let pattern_targets comp loc needs members targets =
  let target loc t =
    Option.map
      (fun tc ->
        Result.map (fun ports -> (t, ports)) (needed_ports loc t tc needs))
      (comp t)
  in
  match targets with
  | [] ->
      Ok
        (List.filter_map
           (fun (t, _) -> Option.bind (target loc t) Result.to_option)
           (instance_names members))
  | ts ->
      List.fold_left
        (fun acc (qi : Ast.qual_ident Ast.node) ->
          Result.bind acc (fun found ->
              match target qi.loc (Ast.string_of_qual_ident qi.data) with
              | None -> acc
              | Some r -> Result.map (fun t -> t :: found) r))
        (Ok []) ts
      |> Result.map List.rev

(* The connections that the pattern [kind] at [loc] makes from [source] to
   [targets], between the instances of [members], or the error that fpp-check
   reports on it. A source or a target that is not an instance takes no part:
   {!Check_topo} reports it. *)
let pattern_items t members loc kind (source : Ast.qual_ident Ast.node) targets
    =
  let comp name = SMap.find_opt name t.components in
  let at_source, at_target, links = pattern kind in
  let source_loc = source.loc
  and source = Ast.string_of_qual_ident source.data in
  let item = pattern_item loc in
  let targets = pattern_targets comp loc at_target members targets in
  (* As fpp-check, the connections of each graph go to each target in turn,
     and a health component does not ping itself. *)
  let to_target sports graph (t, tports) =
    if kind = Ast.Health && t = source then []
    else
      List.filter_map
        (fun (g, s, t', into) ->
          if g <> graph then None
          else
            let s = (source, List.assoc s sports)
            and t = (t, List.assoc t' tports) in
            Some (if into then item graph t s else item graph s t))
        links
  in
  let graphs =
    List.fold_left
      (fun acc (g, _, _, _) -> if List.mem g acc then acc else acc @ [ g ])
      [] links
  in
  match comp source with
  | None -> Ok []
  | Some scomp ->
      Result.bind (needed_ports source_loc source scomp at_source)
        (fun sports ->
          Result.map
            (fun targets ->
              List.concat_map
                (fun graph -> List.concat_map (to_target sports graph) targets)
                graphs)
            targets)

(* The connections that the patterns of [t] make among its instances and add
   to [before], the connections that [t] has without them, and the errors on
   them. FPP spec 5.16.2, step 9: a pattern adds only the connections not
   already there. *)
let own_patterns t before =
  let same a b = a.from_ = b.from_ && a.to_ = b.to_ in
  List.fold_left
    (fun (made, errors) ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | Ast.Connection_graph (Pattern p) -> (
          match
            pattern_items t t.members n.loc p.pattern_kind p.pattern_source
              p.pattern_targets
          with
          | Ok items ->
              let there i = List.exists (same i) (before @ made) in
              (made @ List.filter (fun i -> not (there i)) items, errors)
          | Error e -> (made, e :: errors))
      | _ -> (made, errors))
    ([], []) t.own

(* FPP spec 5.16.2, steps 7 to 9, as fpp-check resolves them: the connections
   of [t] before its own patterns are its direct connections, those of the
   topologies that it contains, and those that the patterns of each of these
   make in its own resolution, among its own instances. *)
let rec before_patterns t =
  direct_items t.env t.members
  @ List.concat_map
      (fun p -> fst (own_patterns p (before_patterns p)))
      (transitive_parts t.parts)

(* The connections of [t] and the errors of its own patterns. *)
let items t =
  let before = before_patterns t in
  let made, errors = own_patterns t before in
  (before @ made, errors)

(* Automatic port numbering, FPP spec 5.16.2. *)

(* FPP spec 5.16.4: endpoints by full name, then by the number written in the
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

let instance_port_size t (inst, port) =
  Option.bind (SMap.find_opt inst t.components) (fun comp ->
      port_size t.env comp port)

(* The number of [i] at the end that is port [at], and how to set it. *)
let at_end at i =
  if i.from_ = at then Some (i.num_from, fun n -> i.num_from <- Some n)
  else if i.to_ = at then Some (i.num_to, fun n -> i.num_to <- Some n)
  else None

let other_instance at i = if i.from_ = at then fst i.to_ else fst i.from_

(* The location of the end of [i] at the port [at]. *)
let end_loc at i = if i.from_ = at then fst i.ends else snd i.ends

let used items at =
  List.filter_map
    (fun i -> match at_end at i with Some (n, _) -> n | None -> None)
    items

(* The lowest number not in [used] and below each of [sizes]. *)
let lowest ~sizes used =
  let rec go n =
    if List.exists (fun size -> n >= size) sizes then None
    else if List.mem n used then go (n + 1)
    else Some n
  in
  go 0

(* Reports each number used more than once by the connections [at] at port
   [p]. *)
let check_duplicate_numbers error (p, at) =
  let ns = used at p in
  List.iter
    (fun n ->
      if List.length (List.filter (( = ) n) ns) > 1 then
        errorf error (List.hd at).loc "duplicate port number %d at %s.%s" n
          (fst p) (snd p))
    (List.sort_uniq Int.compare ns)

(** [match_pairs error (p1, m1) (p2, m2)] pairs each connection of [m1], at port
    [p1], with the connection of [m2], at port [p2], that goes to the same
    instance. It reports the connections with no match or several. *)
let match_pairs error (p1, m1) (p2, m2) =
  let inst = fst p1 in
  let pairs =
    List.filter_map
      (fun c1 ->
        let other = other_instance p1 c1 in
        match List.filter (fun c2 -> other_instance p2 c2 = other) m2 with
        | [ c2 ] -> Some (c1, c2)
        | [] ->
            errorf error c1.loc "no match for this connection at port %s.%s"
              inst (snd p2);
            None
        | _ ->
            errorf error c1.loc
              "several connections at port %s.%s match this one" inst (snd p2);
            None)
      m1
  in
  List.iter
    (fun c2 ->
      if not (List.exists (fun (_, c) -> c == c2) pairs) then
        errorf error c2.loc "no match for this connection at port %s.%s" inst
          (snd p1))
    m2;
  pairs

(** [copy_numbers error items p1 p2 pairs] gives each pair of [pairs] numbered
    at one end only the same number at the other, and is the pairs numbered at
    neither end. *)
let copy_numbers error items p1 p2 pairs =
  let inst = fst p1 in
  List.filter
    (fun (c1, c2) ->
      match (at_end p1 c1, at_end p2 c2) with
      | Some (Some n1, _), Some (Some n2, _) ->
          if n1 <> n2 then
            errorf error (end_loc p1 c1)
              "port numbers %d at %s.%s and %d at %s.%s do not match" n1 inst
              (snd p1) n2 inst (snd p2);
          false
      | Some (Some n, _), Some (None, set) ->
          if List.mem n (used items p2) then
            errorf error c2.loc "port number %d is already used at %s.%s" n inst
              (snd p2)
          else set n;
          false
      | Some (None, set), Some (Some n, _) ->
          if List.mem n (used items p1) then
            errorf error c1.loc "port number %d is already used at %s.%s" n inst
              (snd p1)
          else set n;
          false
      | _ -> true)
    pairs

(** [number_lowest t error items p1 p2 pairs] gives both ends of each pair of
    [pairs], in the order of {!compare_items}, the lowest number free at [p1]
    and [p2]. *)
let number_lowest t error items p1 p2 pairs =
  let inst = fst p1 in
  let sizes = List.filter_map (instance_port_size t) [ p1; p2 ] in
  List.iter
    (fun (c1, c2) ->
      match lowest ~sizes (used items p1 @ used items p2) with
      | Some n -> (
          match (at_end p1 c1, at_end p2 c2) with
          | Some (_, s1), Some (_, s2) ->
              s1 n;
              s2 n
          | _ -> ())
      | None ->
          errorf error c1.loc "no port number available at %s.%s and %s.%s" inst
            (snd p1) inst (snd p2))
    (List.stable_sort (fun (a, _) (b, _) -> compare_items a b) pairs)

(** [number_matching t error items p1 p2] numbers the connections of [items] at
    the ports [p1] and [p2] of [match p1 with p2]. *)
let number_matching t error items p1 p2 =
  let at p = List.filter (fun i -> at_end p i <> None) items in
  let at1 = at p1 and at2 = at p2 in
  List.iter (check_duplicate_numbers error) [ (p1, at1); (p2, at2) ];
  let matched = List.filter (fun i -> not i.unmatched) in
  let pairs = match_pairs error (p1, matched at1) (p2, matched at2) in
  number_lowest t error items p1 p2 (copy_numbers error items p1 p2 pairs)

let matched_numbering t members items error =
  List.iter
    (fun (inst, _) ->
      match SMap.find_opt inst t.components with
      | None -> ()
      | Some comp ->
          List.iter
            (fun ann ->
              match (Ast.unannotate ann).Ast.data with
              | Ast.Spec_port_matching m ->
                  number_matching t error items (inst, m.port1.data)
                    (inst, m.port2.data)
              | _ -> ())
            comp.members)
    (instance_names members)

let general_numbering t items =
  List.iter
    (fun i ->
      (if i.num_from = None then
         let at = i.from_ in
         let used =
           List.filter_map
             (fun j -> if j.from_ = at then j.num_from else None)
             items
         in
         let sizes = Option.to_list (instance_port_size t at) in
         i.num_from <- lowest ~sizes used);
      if i.num_to = None then i.num_to <- Some 0)
    (List.stable_sort compare_items items)

let numbered t =
  let members = t.members in
  let items, pattern_errors = items t in
  let errors = ref pattern_errors in
  let error loc msg = errors := (loc, msg) :: !errors in
  matched_numbering t members items error;
  general_numbering t items;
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

let connections t = fst (numbered t)
let connection_errors t = snd (numbered t)

let connected_instances t conns =
  let connected (name, _) =
    List.exists (fun c -> c.from.instance = name || c.to_.instance = name) conns
  in
  List.filter connected (instances t)

type async_kind = Port | Command | Internal | State_machine

type async_input = {
  kind : async_kind;
  name : string;
  loc : Ast.loc;
  port : string option;
  size : int option;
  priority : int option;
  queue_full : Ast.queue_full;
}

type queue = {
  instance : string;
  component : string;
  component_kind : Ast.component_kind;
  queue_size : int option;
  inputs : async_input list;
}

(* FPP spec 5.4: an asynchronous input with no queue full behavior asserts. *)
let queue_full = function
  | Some (q : Ast.queue_full Ast.node) -> q.data
  | None -> Ast.Assert

let async_inputs env (comp : Ast.def_component) =
  let priority p =
    Option.bind p (fun p -> fst (eval_numeric ~scope:[] env p "priority"))
  in
  let cmd_port = special_port comp Ast.Command_recv in
  List.filter_map
    (fun ann ->
      let (n : Ast.component_member Ast.node) = Ast.unannotate ann in
      let input ?port ?(size = Some 1) kind name p q =
        {
          kind;
          name;
          loc = n.loc;
          port;
          size;
          priority = priority p;
          queue_full = queue_full q;
        }
      in
      match n.data with
      | Ast.Spec_port_instance p when (general p).kind = Async_input ->
          let g = general p in
          let size = Check_tu_env.port_size env g in
          Some
            (input ~port:g.name.data ~size Port g.name.data g.priority
               g.queue_full)
      | Ast.Spec_command c when c.kind = Async ->
          Some
            (input ?port:cmd_port Command c.name.data c.priority c.queue_full)
      | Ast.Spec_internal_port i ->
          Some (input Internal i.name.data i.priority i.queue_full)
      | Ast.Spec_sm_instance s ->
          Some (input State_machine s.name.data s.priority s.queue_full)
      | _ -> None)
    comp.members

let queue ctx full =
  match instance_def ctx full with
  | Stdlib.Error _ -> None
  | Ok d when d.comp.kind = Passive -> None
  | Ok d ->
      Some
        {
          instance = full;
          component = d.comp_name;
          component_kind = d.comp.kind;
          queue_size =
            Option.bind d.inst.queue_size (fun e ->
                fst (eval_id ~scope:[] d.inst_env e "queue size"));
          inputs = async_inputs d.comp_env (resolve_component d.comp_env d.comp);
        }

let queues (tu : Ast.translation_unit) =
  let ctx = of_translation_unit tu in
  List.map
    (fun t ->
      ( t.full_name,
        List.filter_map
          (fun (name, _) -> queue ctx name)
          (instance_names t.members) ))
    (expand_all tu)

type port = {
  pre : string list;
  spec : Ast.spec_port_instance;
  env : tu_env;
  import : Ast.qual_ident Ast.node option;
}

let ports env (comp : Ast.def_component) =
  List.concat_map
    (fun ((pre, n, _) : Ast.component_member Ast.node Ast.annotated) ->
      match n.Ast.data with
      | Ast.Spec_port_instance spec -> [ { pre; spec; env; import = None } ]
      | Ast.Spec_import_interface qi ->
          List.map
            (fun (env, ((pre, n, _) : _ Ast.node Ast.annotated)) ->
              { pre; spec = n.Ast.data; env; import = Some qi })
            (interface_ports env qi.data)
      | _ -> [])
    comp.members
