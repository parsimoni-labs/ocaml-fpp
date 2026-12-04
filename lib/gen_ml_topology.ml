(* Topology to OCaml code generation: instance resolution, connection groups,
   functor applications, lazy group bindings and the matching .mli. *)

open Gen_ml_names

let pf = Fmt.pf

(* ── Annotation parsing ──────────────────────────────────────────── *)

let starts_with ~prefix s =
  let plen = String.length prefix in
  String.length s >= plen && String.sub s 0 plen = prefix

(** Extract [@ ocaml.sig Path] from pre-annotations, if present. *)
let extract_ocaml_sig (pre : string list) =
  List.find_map
    (fun s ->
      let s = String.trim s in
      if starts_with ~prefix:"ocaml.sig " s then
        Some (String.trim (String.sub s 10 (String.length s - 10)))
      else None)
    pre

(** Extract the sig path from a component's [import] declaration. If the import
    has an [@ ocaml.sig Path] annotation, that path is used instead of the FPP
    qualified identifier. This handles cases where the FPP interface hierarchy
    doesn't match the OCaml module type path (e.g. [Cohttp_mirage.Client.S] in
    FPP maps to [Cohttp_lwt.S.Client] in OCaml). *)
let import_sig_path (comp : Ast.def_component) =
  List.find_map
    (fun ann ->
      let pre, node, _post = ann in
      match node.Ast.data with
      | Ast.Spec_import_interface qi ->
          let default = Ast.string_of_qual_ident qi.data in
          Some (Option.value ~default (extract_ocaml_sig pre))
      | _ -> None)
    comp.members

(** Render an FPP default expression as an OCaml literal. *)
let rec ocaml_literal_of_expr (e : Ast.expr) =
  match e with
  | Literal (String s) -> Fmt.str "%S" s
  | Literal (Int s) -> s
  | Literal (Float s) -> s
  | Literal (Bool b) -> string_of_bool b
  | Ident id -> id.data
  | Paren e -> ocaml_literal_of_expr e.data
  | _ -> "()"

(** Extract (instance_name, pre_annotations, ci_params) triples from a topology.
    [ci_params] are the native FPP param overrides from the
    [instance name(param = value)] syntax. *)
let instance_annotations (topo : Ast.def_topology) =
  List.filter_map
    (fun ((pre, node, _) : Ast.topology_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Comp_instance ci ->
          let inst_name =
            match ci.instance.data with
            | Ast.Unqualified id -> id.data
            | Ast.Qualified _ -> Ast.string_of_qual_ident ci.instance.data
          in
          Some (inst_name, pre, ci.params)
      | _ -> None)
    topo.members

(** Find param overrides on an instance. Returns a mapping from param name to
    the OCaml literal string, from native FPP [instance name(param = expr)]
    syntax. *)
let instance_param_annotations inst_annots inst_name =
  let tbl = Hashtbl.create 4 in
  List.iter
    (fun (n, _annots, ci_params) ->
      if n = inst_name then
        List.iter
          (fun ((name : Ast.ident Ast.node), (value : Ast.expr Ast.node)) ->
            let param_name = snake_of_camel name.data in
            Hashtbl.replace tbl param_name (ocaml_literal_of_expr value.data))
          ci_params)
    inst_annots;
  tbl

(** Extract instance name from a port instance identifier. *)
let pid_inst_name (pid : Ast.port_instance_id) =
  match pid.component.data with
  | Ast.Unqualified id -> id.data
  | Ast.Qualified _ -> Ast.string_of_qual_ident pid.component.data

(* ── Runtime component convention ─────────────────────────────────── *)

(** A component named [Runtime] (possibly nested in a module, e.g.
    [Stacks.Runtime]) is a runtime config provider. Its output ports model
    labeled keyword arguments injected into the [connect] call of target
    instances. Runtime instances produce no module alias, no functor
    application, and no lazy binding. *)
let is_runtime_component (comp : Ast.def_component) = comp.name.data = "Runtime"

(** Whether a port on a Runtime component is annotated [@ ocaml.optional]. *)
let is_optional_runtime_port (comp : Ast.def_component) port_name =
  List.exists
    (fun ((pre, node, _) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_port_instance (Ast.General p) ->
          snake_of_camel p.name.data = port_name
          && List.exists (fun s -> String.trim s = "ocaml.optional") pre
      | _ -> false)
    comp.members

(** Return the first explicit constructor port on a component: the first
    [sync input port] or [async input port]. Returns [(name, is_sync)]. *)
let constructor_port (comp : Ast.def_component) =
  List.find_map
    (fun ((_pre, node, _post) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_port_instance (Ast.General p) when p.kind = Sync_input ->
          Some (snake_of_camel p.name.data, true)
      | Ast.Spec_port_instance (Ast.General p) when p.kind = Async_input ->
          Some (snake_of_camel p.name.data, false)
      | _ -> None)
    comp.members

(** Return the name of the first constructor port on a component, if any. *)
let sync_input_port_name (comp : Ast.def_component) =
  constructor_port comp |> Option.map fst

(** Whether the component's constructor method returns a non-Lwt value.
    [sync input port] → plain [let]; [async input port] → [let*]. Default (no
    explicit port) is async. *)
let is_sync_return_method (comp : Ast.def_component) =
  match constructor_port comp with
  | Some (_, is_sync) -> is_sync
  | None -> false

(** Extract [param] declarations from a component, in declaration order. Each
    param has a name, an FPP type, an optional default expression, a flag
    indicating whether it is positional, and a flag indicating whether it is
    optional ([@ ocaml.optional]). [external param] defaults to positional;
    regular [param] defaults to labeled (use [@ ocaml.positional] to override).
*)
let component_params (comp : Ast.def_component) =
  List.filter_map
    (fun ((pre, node, _post) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_param p ->
          let positional =
            List.exists (fun a -> String.trim a = "ocaml.positional") pre
          in
          let optional =
            List.exists (fun a -> String.trim a = "ocaml.optional") pre
          in
          Some (p, positional, optional)
      | _ -> None)
    comp.members

(** Look up init spec overrides on a component instance. Phase [n] overrides
    param [n] (0-indexed). Returns a mapping from param index to the raw OCaml
    code string. *)
let init_spec_overrides (ci : Ast.def_component_instance) =
  let tbl = Hashtbl.create 4 in
  List.iter
    (fun ann ->
      let si : Ast.spec_init = (Ast.unannotate ann).Ast.data in
      match si.phase.data with
      | Ast.Literal (Int s) -> (
          match int_of_string_opt s with
          | Some n -> Hashtbl.replace tbl n si.code.data
          | None -> ())
      | _ -> ())
    ci.init;
  tbl

(** Map an FPP type to its Cmdliner converter name. *)
let cmdliner_conv_of_fpp_type (tn : Ast.type_name) =
  match tn with
  | Bool -> "bool"
  | Int (I8 | I16 | U8 | U16) -> "int"
  | Int (I32 | U32) -> "int"
  | Int (I64 | U64) -> "int64"
  | Float (F32 | F64) -> "float"
  | String _ -> "string"
  | Qual _ -> "string"

(** Collect runtime labelled arguments for a target instance: for each
    connection FROM a runtime instance TO [inst_name], return
    [(port_name, is_optional)]. The order follows the output port declaration
    order. *)
let runtime_labelled_args inst_name sorted connections =
  let raw =
    List.filter_map
      (fun (conn : Ast.connection) ->
        let to_inst = pid_inst_name conn.to_port.data in
        if to_inst = inst_name then
          let from_inst = pid_inst_name conn.from_port.data in
          match List.find_opt (fun (n, _, _) -> n = from_inst) sorted with
          | Some (_, _, comp) when is_runtime_component comp ->
              let port = snake_of_camel conn.from_port.data.port.data in
              let optional = is_optional_runtime_port comp port in
              Some (from_inst, (port, optional))
          | _ -> None
        else None)
      connections
  in
  List.map snd raw

(* ── Topology code generation ────────────────────────────────────── *)

(** Resolve a topology instance name to its component instance definition. *)
let resolve_comp_instance tu inst_qi =
  let inst_name =
    match inst_qi with
    | Ast.Unqualified id -> id.data
    | Ast.Qualified _ -> Ast.string_of_qual_ident inst_qi
  in
  let instances =
    List.filter_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_component_instance ci -> Some ci
        | Ast.Def_module m ->
            List.find_map
              (fun ann2 ->
                match (Ast.unannotate ann2).Ast.data with
                | Ast.Def_component_instance ci -> Some ci
                | _ -> None)
              m.Ast.members
        | _ -> None)
      tu.Ast.tu_members
  in
  List.find_opt
    (fun (ci : Ast.def_component_instance) -> ci.name.data = inst_name)
    instances

(** Resolve a component qualified identifier to its definition. For qualified
    names (e.g. [Cohttp_mirage.Server]), searches within the named module. For
    unqualified names, searches top-level components first, then nested ones. *)
let resolve_component tu comp_qi =
  match comp_qi with
  | Ast.Qualified _ ->
      let parts = Ast.list_of_qual_ident comp_qi in
      let comp_name = (List.nth parts (List.length parts - 1)).data in
      let mod_parts =
        List.filteri (fun i _ -> i < List.length parts - 1) parts
      in
      let mod_names = List.map (fun (n : _ Ast.node) -> n.data) mod_parts in
      let rec search_in members path =
        match path with
        | [] ->
            List.find_map
              (fun ann ->
                match (Ast.unannotate ann).Ast.data with
                | Ast.Def_component c when c.name.data = comp_name -> Some c
                | _ -> None)
              members
        | m :: rest ->
            List.find_map
              (fun ann ->
                match (Ast.unannotate ann).Ast.data with
                | Ast.Def_module md when md.Ast.name.data = m ->
                    search_in md.Ast.members rest
                | _ -> None)
              members
      in
      search_in tu.Ast.tu_members mod_names
  | Ast.Unqualified id ->
      let name = id.data in
      let top_level =
        List.find_map
          (fun ann ->
            match (Ast.unannotate ann).Ast.data with
            | Ast.Def_component c when c.name.data = name -> Some c
            | _ -> None)
          tu.Ast.tu_members
      in
      if Option.is_some top_level then top_level
      else
        List.find_map
          (fun ann ->
            match (Ast.unannotate ann).Ast.data with
            | Ast.Def_module m ->
                List.find_map
                  (fun ann2 ->
                    match (Ast.unannotate ann2).Ast.data with
                    | Ast.Def_component c when c.name.data = name -> Some c
                    | _ -> None)
                  m.Ast.members
            | _ -> None)
          tu.Ast.tu_members

(** Collect general ports from a component. *)
let collect_general_ports (comp : Ast.def_component) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (Ast.General p) -> Some p
      | _ -> None)
    comp.members

(** Collect general ports with their pre-annotations preserved. *)
let collect_general_ports_annotated (comp : Ast.def_component) =
  List.filter_map
    (fun ((pre, node, _) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_port_instance (Ast.General p) -> Some (pre, p)
      | _ -> None)
    comp.members

(* ── Topology resolution ─────────────────────────────────────────── *)

(** Collect topologies from a translation unit. *)
let collect_topologies tu =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_topology t -> Some t
      | Ast.Def_module m ->
          List.find_map
            (fun ann2 ->
              match (Ast.unannotate ann2).Ast.data with
              | Ast.Def_topology t -> Some t
              | _ -> None)
            m.Ast.members
      | _ -> None)
    tu.Ast.tu_members

(** Instance name for a topology member, or [None] for non-instance members. *)
let topo_member_inst_name ann =
  match (Ast.unannotate ann).Ast.data with
  | Ast.Comp_instance ci -> (
      match ci.instance.data with
      | Ast.Unqualified id -> Some id.data
      | Ast.Qualified _ -> Some (Ast.string_of_qual_ident ci.instance.data))
  | _ -> None

(** Flatten a topology by resolving [import] directives recursively. Public
    instances and connections from imported topologies are merged into the
    result. When a parent redeclares an imported instance (e.g. to override
    annotations), the imported entry is dropped. *)
let rec flatten_topology tu (topo : Ast.def_topology) : Ast.def_topology =
  let members =
    List.concat_map
      (fun (ann : Ast.topology_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Top_import qi -> (
            let name =
              match qi.data with
              | Ast.Unqualified id -> id.data
              | Ast.Qualified _ -> Ast.string_of_qual_ident qi.data
            in
            let topos = collect_topologies tu in
            match
              List.find_opt
                (fun (t : Ast.def_topology) -> t.Ast.name.data = name)
                topos
            with
            | Some imported ->
                let flat = flatten_topology tu imported in
                List.filter
                  (fun ann2 ->
                    match (Ast.unannotate ann2).Ast.data with
                    | Ast.Comp_instance ci -> ci.visibility = `Public
                    | _ -> true)
                  flat.Ast.members
            | None -> [])
        | _ -> [ ann ])
      topo.Ast.members
  in
  (* Deduplicate: when an instance appears more than once, keep the last
     occurrence so parent redeclarations override imported entries. *)
  let seen = Hashtbl.create 8 in
  let members = List.rev members in
  let members =
    List.filter
      (fun ann ->
        match topo_member_inst_name ann with
        | None -> true
        | Some n ->
            if Hashtbl.mem seen n then false
            else (
              Hashtbl.add seen n ();
              true))
      members
  in
  let members = List.rev members in
  { topo with Ast.members }

(** Resolve topology instances to (instance_name, component_instance, component)
    triples. *)
let resolve_topology_instances tu (topo : Ast.def_topology) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Comp_instance ci -> (
          let inst_name =
            match ci.instance.data with
            | Ast.Unqualified id -> id.data
            | Ast.Qualified _ -> Ast.string_of_qual_ident ci.instance.data
          in
          match resolve_comp_instance tu ci.instance.data with
          | None -> None
          | Some comp_inst -> (
              match resolve_component tu comp_inst.component.data with
              | None -> None
              | Some comp -> Some (inst_name, comp_inst, comp)))
      | _ -> None)
    topo.members

(** Collect direct construction connections from a topology, grouped by graph
    name. Groups with the same name (e.g. from imported sub-topologies) are
    merged. Dataflow groups (named [Dataflow]) are excluded — they model runtime
    callback wiring, not functor construction dependencies. *)
let collect_direct_connections (topo : Ast.def_topology) =
  let raw =
    List.filter_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Connection_graph (Ast.Direct { graph_name; graph_connections }) ->
            let name = snake_of_camel graph_name.data in
            if name = "dataflow" then None
            else
              let conns =
                List.map
                  (fun conn_ann -> (Ast.unannotate conn_ann).Ast.data)
                  graph_connections
              in
              Some (name, conns)
        | _ -> None)
      topo.members
  in
  (* Merge groups with the same name, preserving first-seen order *)
  let merged = ref [] in
  List.iter
    (fun (name, conns) ->
      match List.assoc_opt name !merged with
      | Some existing ->
          merged :=
            List.map
              (fun (n, c) -> if n = name then (n, existing @ conns) else (n, c))
              !merged
      | None -> merged := !merged @ [ (name, conns) ])
    raw;
  !merged

(** Merge all connection groups into a single list. *)
let all_connections groups = List.concat_map snd groups

(** Collect the names of instances that [inst_name] connects to. *)
let connection_targets inst_name connections =
  List.filter_map
    (fun (conn : Ast.connection) ->
      if pid_inst_name conn.from_port.data = inst_name then
        Some (pid_inst_name conn.to_port.data)
      else None)
    connections

(** Topologically sort instances: instances with no output ports first, then
    those that connect only to already-placed instances. Falls back to input
    order when no strict ordering is possible. *)
let topo_sort_instances resolved connections =
  let instance_outputs =
    List.map
      (fun (inst_name, _ci, _comp) ->
        (inst_name, connection_targets inst_name connections))
      resolved
  in
  let placed = ref [] in
  let remaining = ref resolved in
  let changed = ref true in
  while !changed do
    changed := false;
    let new_remaining = ref [] in
    let targets_of name =
      Option.value ~default:[] (List.assoc_opt name instance_outputs)
    in
    List.iter
      (fun ((inst_name, _, _) as entry) ->
        let all_placed =
          List.for_all
            (fun t -> List.exists (fun (n, _, _) -> n = t) !placed)
            (targets_of inst_name)
        in
        if all_placed then (
          placed := !placed @ [ entry ];
          changed := true)
        else new_remaining := !new_remaining @ [ entry ])
      !remaining;
    remaining := !new_remaining
  done;
  !placed @ !remaining

(** Connections from a specific instance and port. *)
let conns_from inst_name port_name connections =
  List.filter
    (fun (conn : Ast.connection) ->
      let from_port = conn.from_port.data.port.data in
      pid_inst_name conn.from_port.data = inst_name
      && snake_of_camel from_port = port_name)
    connections

(** Compute unique target instances for an instance from its output port
    connections. Returns [(target_inst_name, target_component)] pairs, deduped
    and ordered by first occurrence.

    When [~runtime_only:true], output ports whose name starts with [_] are
    skipped. By convention a leading underscore marks a functor-only dependency
    whose value is not passed as a runtime argument to the constructor. *)
let target_instances ?(runtime_only = false) inst_name
    (comp : Ast.def_component) connections sorted =
  let ports = collect_general_ports comp in
  let is_underscore_port (p : Ast.port_instance_general) =
    let n = p.name.data in
    String.length n > 0 && n.[0] = '_'
  in
  let outputs =
    List.filter
      (fun (p : Ast.port_instance_general) ->
        p.kind = Output && not (runtime_only && is_underscore_port p))
      ports
  in
  let seen = Hashtbl.create 4 in
  let targets = ref [] in
  let add_target (conn : Ast.connection) =
    let to_inst = pid_inst_name conn.to_port.data in
    if not (Hashtbl.mem seen to_inst) then (
      Hashtbl.add seen to_inst ();
      match List.find_opt (fun (n, _, _) -> n = to_inst) sorted with
      | Some (_, _, target_comp) ->
          targets := (to_inst, target_comp) :: !targets
      | None -> ())
  in
  List.iter
    (fun (outp : Ast.port_instance_general) ->
      let port_name = snake_of_camel outp.name.data in
      List.iter add_target (conns_from inst_name port_name connections))
    outputs;
  List.rev !targets

(** Filter a sorted instance list to exclude runtime components. *)
let filter_non_runtime sorted =
  List.filter (fun (_, _, comp) -> not (is_runtime_component comp)) sorted

(** Assign each instance to its earliest connection group, or to a synthetic
    group named after its sync input port if it appears in no group. *)
let assign_instances_to_groups non_rt groups =
  let assigned = Hashtbl.create 16 in
  List.iter
    (fun (inst_name, _, (comp : Ast.def_component)) ->
      let earliest =
        List.find_map
          (fun (gname, conns) ->
            let appears =
              List.exists
                (fun (conn : Ast.connection) ->
                  pid_inst_name conn.from_port.data = inst_name
                  || pid_inst_name conn.to_port.data = inst_name)
                conns
            in
            if appears then Some gname else None)
          groups
      in
      match earliest with
      | Some g -> Hashtbl.replace assigned inst_name g
      | None ->
          let port =
            sync_input_port_name comp |> Option.value ~default:"connect"
          in
          Hashtbl.replace assigned inst_name port)
    non_rt;
  assigned

(** Compute group order: declared groups first, then synthetic ones (deduped).
*)
let compute_group_order non_rt groups assigned =
  let declared = List.map fst groups in
  let synthetic =
    List.filter_map
      (fun (inst_name, _, _) ->
        let g = Hashtbl.find assigned inst_name in
        if List.mem g declared then None else Some g)
      non_rt
  in
  let seen = Hashtbl.create 8 in
  List.filter
    (fun n ->
      if Hashtbl.mem seen n then false
      else (
        Hashtbl.add seen n ();
        true))
    (declared @ synthetic)

(** Pull backward cross-group dependencies into the earlier group. If an
    instance depends on one in a later group, the dependency moves forward. *)
let pull_backward_deps non_rt all_conns assigned group_order =
  let group_index name =
    let rec find i = function
      | [] -> max_int
      | n :: _ when n = name -> i
      | _ :: rest -> find (i + 1) rest
    in
    find 0 group_order
  in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (inst_name, _, _) ->
        let my_group = Hashtbl.find assigned inst_name in
        let my_idx = group_index my_group in
        let deps = connection_targets inst_name all_conns in
        List.iter
          (fun dep_name ->
            match Hashtbl.find_opt assigned dep_name with
            | Some dep_group ->
                let dep_idx = group_index dep_group in
                if dep_idx > my_idx then (
                  Hashtbl.replace assigned dep_name my_group;
                  changed := true)
            | None -> ())
          deps)
      non_rt
  done

let partition_instances_by_group non_rt groups all_conns =
  let assigned = assign_instances_to_groups non_rt groups in
  let group_order = compute_group_order non_rt groups assigned in
  pull_backward_deps non_rt all_conns assigned group_order;
  List.filter_map
    (fun gname ->
      let insts =
        List.filter
          (fun (inst_name, _, _) -> Hashtbl.find assigned inst_name = gname)
          non_rt
      in
      if insts <> [] then Some (gname, insts) else None)
    group_order

(** For each group, compute which values it must return. This includes both
    instances produced by this group and pass-through values received from
    earlier groups that later groups still need. *)
let cross_group_exports partitioned all_conns =
  let n = List.length partitioned in
  let all_up_to =
    Array.init n (fun i ->
        List.concat_map
          (fun (_, insts) -> List.map (fun (name, _, _) -> name) insts)
          (List.filteri (fun j _ -> j <= i) partitioned))
  in
  List.mapi
    (fun i (_gname, _insts) ->
      if i = n - 1 then []
      else
        let later_inst_names =
          List.concat_map
            (fun (_, later_insts) ->
              List.map (fun (nm, _, _) -> nm) later_insts)
            (List.filteri (fun j _ -> j > i) partitioned)
        in
        let later_deps =
          List.concat_map
            (fun later_name -> connection_targets later_name all_conns)
            later_inst_names
        in
        List.filter (fun name -> List.mem name later_deps) all_up_to.(i))
    partitioned

(** Whether a port is a dependency-only marker ([port Dep]). Dep ports model
    functor arguments in the connection graph but should not surface as labeled
    connect parameters. *)
let is_dep_port (p : Ast.port_instance_general) =
  match p.port with
  | Some qi -> (
      match qi.data with Ast.Unqualified id -> id.data = "Dep" | _ -> false)
  | None -> true (* typeless ports are dependency-only *)

(** Resolve an FPP port type reference to its definition. *)
let resolve_port_def tu port_qi =
  let port_name =
    match port_qi with
    | Ast.Unqualified id -> id.data
    | Ast.Qualified _ -> Ast.string_of_qual_ident port_qi
  in
  List.find_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_port p when p.name.data = port_name -> Some p
      | _ -> None)
    tu.Ast.tu_members

(** Build an association list mapping FPP type names to OCaml type strings, from
    [@ ocaml.type X] annotations on abstract type, enum, and struct definitions.
*)
let build_type_env tu =
  let extract_ocaml_type pre =
    List.find_map
      (fun s ->
        let s = String.trim s in
        if starts_with ~prefix:"ocaml.type " s then
          Some (String.trim (String.sub s 11 (String.length s - 11)))
        else None)
      pre
  in
  let from_members members =
    List.filter_map
      (fun ((pre, node, _) : Ast.module_member Ast.node Ast.annotated) ->
        match node.Ast.data with
        | Ast.Def_abs_type t ->
            Option.map (fun ty -> (t.name.data, ty)) (extract_ocaml_type pre)
        | Ast.Def_enum e ->
            Option.map (fun ty -> (e.name.data, ty)) (extract_ocaml_type pre)
        | Ast.Def_struct s ->
            Option.map (fun ty -> (s.name.data, ty)) (extract_ocaml_type pre)
        | _ -> None)
      members
  in
  from_members tu.Ast.tu_members

(** Extract a single [@ ocaml.name] annotation, if present. *)
let port_ocaml_name (pre : string list) =
  List.find_map
    (fun s ->
      let s = String.trim s in
      if starts_with ~prefix:"ocaml.name " s then
        Some (String.trim (String.sub s 11 (String.length s - 11)))
      else None)
    pre

(** Extract a single [@ ocaml.type] annotation, if present. *)
let port_ocaml_type (pre : string list) =
  List.find_map
    (fun s ->
      let s = String.trim s in
      if starts_with ~prefix:"ocaml.type " s then
        Some (String.trim (String.sub s 11 (String.length s - 11)))
      else None)
    pre

(** Resolve an FPP interface reference to its definition. Walks into modules for
    qualified identifiers (e.g. [Mirage_block.S]). *)
let resolve_interface tu intf_qi =
  let find_in_members members name =
    List.find_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_interface i when i.name.data = name -> Some i
        | _ -> None)
      members
  in
  match intf_qi with
  | Ast.Unqualified id -> find_in_members tu.Ast.tu_members id.data
  | Ast.Qualified _ ->
      let ids = Ast.list_of_qual_ident intf_qi in
      let rec walk members = function
        | [] -> None
        | [ id ] -> find_in_members members id.Ast.data
        | id :: rest ->
            let sub_members =
              List.find_map
                (fun ann ->
                  match (Ast.unannotate ann).Ast.data with
                  | Ast.Def_module m when m.name.data = id.Ast.data ->
                      Some m.members
                  | _ -> None)
                members
            in
            Option.bind sub_members (fun m -> walk m rest)
      in
      walk tu.Ast.tu_members ids

(** Extract interface ports from an interface definition, recursively resolving
    [import] directives. Returns the same triple format as [interface_ports]. *)
let rec collect_interface_ports tu method_name (intf : Ast.def_interface) =
  List.concat_map
    (fun ((pre, node, _) : Ast.interface_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Port_instance (Ast.General p) when p.kind = Sync_input ->
          let fpp_name = snake_of_camel p.name.data in
          if fpp_name = method_name || fpp_name = "connect" then []
          else
            let ot = port_ocaml_type pre in
            if p.port <> None || ot <> None then
              let name =
                match port_ocaml_name pre with Some n -> n | None -> fpp_name
              in
              [ (name, p.port, ot) ]
            else []
      | Ast.Import qi -> (
          match resolve_interface tu qi.data with
          | Some imported -> collect_interface_ports tu method_name imported
          | None -> [])
      | _ -> [])
    intf.members

(** Collect interface sync input ports from a component, excluding [connect] and
    [start] (which are structural, not interface ports). A port is an interface
    port if it has a typed port reference OR an [@ ocaml.type] annotation.
    Resolves [import InterfaceName] to include inherited interface ports.
    Returns [(val_name, port_type_qi option, ocaml_type option)] triples. *)
let interface_ports tu (comp : Ast.def_component) =
  let method_name =
    sync_input_port_name comp |> Option.value ~default:"connect"
  in
  let direct =
    List.filter_map
      (fun ((pre, node, _) : Ast.component_member Ast.node Ast.annotated) ->
        match node.Ast.data with
        | Ast.Spec_port_instance (Ast.General p) when p.kind = Sync_input ->
            let fpp_name = snake_of_camel p.name.data in
            if fpp_name = method_name || fpp_name = "connect" then None
            else
              let ot = port_ocaml_type pre in
              if p.port <> None || ot <> None then
                let name =
                  match port_ocaml_name pre with
                  | Some n -> n
                  | None -> fpp_name
                in
                Some (name, p.port, ot)
              else None
        | _ -> None)
      comp.members
  in
  let imported =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Spec_import_interface qi -> (
            match resolve_interface tu qi.data with
            | Some intf -> collect_interface_ports tu method_name intf
            | None -> [])
        | _ -> [])
      comp.members
  in
  imported @ direct

(** Whether a port is an interface declaration (layer 2). Interface ports have a
    port type that defines a return type or parameters, or an [@ ocaml.type]
    annotation — they model module API operations, not connection-graph
    dependencies. *)
let is_interface_port tu (pre : string list) (p : Ast.port_instance_general) =
  port_ocaml_type pre <> None
  ||
  match p.port with
  | None -> false
  | Some qi -> (
      match resolve_port_def tu qi.Ast.data with
      | Some pd -> pd.return <> None || pd.params <> []
      | None -> false)

(** Look up a struct definition by qualified identifier in the translation unit.
*)
let resolve_struct_def tu struct_qi =
  let struct_name =
    match struct_qi with
    | Ast.Unqualified id -> id.data
    | Ast.Qualified _ -> Ast.string_of_qual_ident struct_qi
  in
  List.find_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_struct s when s.name.data = struct_name -> Some s
      | _ -> None)
    tu.Ast.tu_members

type effective_param = {
  name : string;  (** FPP name (raw, before snake_of_camel) *)
  type_ : Ast.type_name Ast.node;  (** FPP type *)
  labeled : bool;  (** From struct expansion → labeled; flat → positional *)
}
(** An effective connect parameter — either a direct port param or an expanded
    struct field. Struct-expanded params are labeled ([~name:value]); direct
    params are positional. This replaces the [_] prefix convention. *)

(** A non-struct port param: labeled unless its name starts with [_]. *)
let flat_param (fp : Ast.formal_param) =
  let name = fp.name.data in
  let positional = String.length name > 0 && name.[0] = '_' in
  { name; type_ = fp.type_; labeled = not positional }

(** Expand port params: struct-typed params expand as individual labeled fields.
    Non-struct params use the [_N] prefix convention: [_]-prefixed names are
    positional, others are labeled. *)
let expand_port_params tu (params : Ast.formal_param_list) =
  List.concat_map
    (fun ann ->
      let (fp : Ast.formal_param) = (Ast.unannotate ann).Ast.data in
      let struct_def =
        match fp.type_.data with
        | Ast.Qual qi -> resolve_struct_def tu qi.data
        | _ -> None
      in
      match struct_def with
      | Some s ->
          List.map
            (fun (m_ann : Ast.struct_type_member Ast.node Ast.annotated) ->
              let m = (Ast.unannotate m_ann).Ast.data in
              { name = m.name.data; type_ = m.type_; labeled = true })
            s.members
      | None -> [ flat_param fp ])
    params

(** Extract formal params from the constructor port's type definition. When a
    component declares [async input port init: SomePort] and [SomePort] has
    formal parameters, those params become labeled arguments on the constructor
    call. Returns the formal param list. *)
let connect_port_params tu (comp : Ast.def_component) =
  let method_name =
    sync_input_port_name comp |> Option.value ~default:"connect"
  in
  List.find_map
    (fun ((_pre, node, _post) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_port_instance (Ast.General p)
        when (p.kind = Sync_input || p.kind = Async_input)
             && snake_of_camel p.name.data = method_name -> (
          match p.port with
          | Some qi -> (
              match resolve_port_def tu qi.Ast.data with
              | Some pd when pd.params <> [] -> Some pd.params
              | _ -> None)
          | None -> None)
      | _ -> None)
    comp.members
  |> Option.value ~default:[]

(** Resolve the value for a port param on an instance from the native FPP
    [instance name(param = expr)] overrides. *)
let resolve_port_param_value inst_annots inst_name param_name =
  let annot_overrides = instance_param_annotations inst_annots inst_name in
  Hashtbl.find_opt annot_overrides param_name

(** Input ports on [comp] that have no incoming connection for [inst_name].
    These surface as labeled parameters of the generated [connect] function.
    Dependency-only ports ([Dep]) and interface ports (layer 2 API declarations)
    are excluded. *)
let unconnected_input_ports tu inst_name (comp : Ast.def_component) connections
    =
  let input_ports =
    List.filter_map
      (fun (pre, (p : Ast.port_instance_general)) ->
        if
          p.kind <> Output
          && (not (is_dep_port p))
          && not (is_interface_port tu pre p)
        then Some p
        else None)
      (collect_general_ports_annotated comp)
  in
  List.filter
    (fun (p : Ast.port_instance_general) ->
      let port_name = snake_of_camel p.name.data in
      not
        (List.exists
           (fun (conn : Ast.connection) ->
             pid_inst_name conn.to_port.data = inst_name
             && snake_of_camel conn.to_port.data.port.data = port_name)
           connections))
    input_ports

(* ── Topology mode (functor-application) ──────────────────────────── *)

(* ── Topology code generation ─────────────────────────────────────── *)

(* Resolve the value for a component param on an instance.  Priority:
   1. Native FPP [instance name(param = expr)] override (per-topology)
   2. Init spec [phase N "code"] where N = param index (per-instance)
   3. [None] — runtime Cmdliner term using the param default *)
let resolve_param_value inst_annots inst_name (ci : Ast.def_component_instance)
    idx (p : Ast.spec_param) =
  let param_name = snake_of_camel p.name.data in
  let annot_overrides = instance_param_annotations inst_annots inst_name in
  match Hashtbl.find_opt annot_overrides param_name with
  | Some v -> Some v
  | None ->
      let init_overrides = init_spec_overrides ci in
      Hashtbl.find_opt init_overrides idx

(** Resolve the source instance variable for a runtime labelled argument
    targeting [inst_name]. Returns the sanitized instance name of the Runtime
    instance providing the argument. *)
let resolve_runtime_arg_source inst_name arg connections =
  List.find_map
    (fun (conn : Ast.connection) ->
      let to_inst = pid_inst_name conn.to_port.data in
      if
        to_inst = inst_name
        && snake_of_camel conn.from_port.data.port.data = arg
      then Some (sanitize_ident (pid_inst_name conn.from_port.data))
      else None)
    connections

(** Wrap a string literal value with the appropriate conversion for an external
    type. For example, if the param type is [Cidr] with
    [@ ocaml.type Ipaddr.V4.Prefix.t], wraps ["10.0.0.2/24"] as
    [(Ipaddr.V4.Prefix.of_string_exn "10.0.0.2/24")]. Returns [code] unchanged
    for primitive types or non-string values. Works for both direct port params
    and struct-expanded effective params. *)
let wrap_typed_value tu (ep : effective_param) code =
  match ep.type_.data with
  | Ast.Qual qi ->
      if String.length code > 0 && code.[0] = '"' then
        let type_env = build_type_env tu in
        let type_name = Ast.string_of_qual_ident qi.data in
        match List.assoc_opt type_name type_env with
        | Some ocaml_type when String.length ocaml_type > 2 ->
            let prefix =
              if
                String.length ocaml_type > 2
                && String.sub ocaml_type (String.length ocaml_type - 2) 2 = ".t"
              then String.sub ocaml_type 0 (String.length ocaml_type - 2)
              else ocaml_type
            in
            Fmt.str "(%s.of_string_exn %s)" prefix code
        | _ -> code
      else code
  | _ -> code

(** Emit runtime labelled arguments on a connect call. Required arguments are
    emitted as [~arg:(inst__arg ())], referencing the Cmdliner-registered term.
    Optional arguments are omitted entirely, letting the callee use its default
    value. *)
let pp_runtime_labelled_args ppf _inst_annots inst_name args connections =
  List.iter
    (fun (arg, optional) ->
      if optional then ()
      else
        match resolve_runtime_arg_source inst_name arg connections with
        | Some inst_var -> pf ppf " ~%s:(%s__%s ())" arg inst_var arg
        | None -> pf ppf " ~%s" arg)
    args

(** Extract the base ID string from a component instance. *)
let instance_base_id (ci : Ast.def_component_instance) =
  ocaml_literal_of_expr ci.base_id.data

(** Binding name for a param: [{name = param_name}_{base_id}]. *)
let param_binding_name ~base_id param_name = param_name ^ "_" ^ base_id

(** Emit component params as labelled or positional arguments. *)
let pp_component_params ppf has_any_arg positional_params ~base_id inst_annots
    inst_name ci params =
  List.iteri
    (fun i ((p : Ast.spec_param), positional, optional) ->
      let param_name = snake_of_camel p.name.data in
      let binding = param_binding_name ~base_id param_name in
      let prefix = if optional then "?" else "~" in
      match resolve_param_value inst_annots inst_name ci i p with
      | Some code ->
          has_any_arg := true;
          if positional then
            positional_params :=
              (fun () -> pf ppf " %s" code) :: !positional_params
          else pf ppf " %s%s:%s" prefix param_name code
      | None ->
          if optional then ()
          else (
            has_any_arg := true;
            if positional then
              positional_params :=
                (fun () -> pf ppf " (%s ())" binding) :: !positional_params
            else pf ppf " ~%s:(%s ())" param_name binding))
    params

(** Emit port params expanded through struct types. *)
let pp_port_params ppf tu has_any_arg inst_annots inst_name port_params =
  let expanded_params = expand_port_params tu port_params in
  List.iter
    (fun (ep : effective_param) ->
      let raw_name = ep.name in
      let base_name =
        if (not ep.labeled) && String.length raw_name > 0 && raw_name.[0] = '_'
        then String.sub raw_name 1 (String.length raw_name - 1)
        else raw_name
      in
      let param_name = snake_of_camel base_name in
      let annot_name = snake_of_camel raw_name in
      match resolve_port_param_value inst_annots inst_name annot_name with
      | Some code ->
          has_any_arg := true;
          let code = wrap_typed_value tu ep code in
          if ep.labeled then pf ppf " ~%s:%s" param_name code
          else pf ppf " %s" code
      | None -> ())
    expanded_params

(** Emit the connect expression for a single instance: [Mod.method args]. Does
    not emit the [let*] prefix or [in] suffix — those are added by the caller.
*)
let pp_instance_expr ppf tu inst_name (ci : Ast.def_component_instance)
    (comp : Ast.def_component) connections sorted inst_annots =
  let mod_name = constructor_name inst_name in
  let method_name =
    sync_input_port_name comp |> Option.value ~default:"connect"
  in
  let targets =
    target_instances ~runtime_only:true inst_name comp connections sorted
  in
  let rt_args = runtime_labelled_args inst_name sorted connections in
  let params = component_params comp in
  let port_params = connect_port_params tu comp in
  let config_ports = unconnected_input_ports tu inst_name comp connections in
  (* Exclude the sync input port from config_ports — it determines the method
     name, not a labeled argument. *)
  let config_ports =
    List.filter
      (fun (p : Ast.port_instance_general) ->
        snake_of_camel p.name.data <> method_name)
      config_ports
  in
  pf ppf "%s.%s" mod_name method_name;
  pp_runtime_labelled_args ppf inst_annots inst_name rt_args connections;
  let has_any_arg = ref (rt_args <> []) in
  let positional_params = ref [] in
  let base_id = instance_base_id ci in
  pp_component_params ppf has_any_arg positional_params ~base_id inst_annots
    inst_name ci params;
  pp_port_params ppf tu has_any_arg inst_annots inst_name port_params;
  List.iter
    (fun (p : Ast.port_instance_general) ->
      has_any_arg := true;
      pf ppf " ~%s" (sanitize_ident p.name.data))
    config_ports;
  List.iter
    (fun (target_inst, _) ->
      has_any_arg := true;
      pf ppf " %s" (sanitize_ident target_inst))
    targets;
  List.iter (fun f -> f ()) (List.rev !positional_params);
  if not !has_any_arg then pf ppf " ()"

(** Compute the set of instance names referenced by later instances or exports.
*)
let group_used_vars exports insts all_conns sorted =
  let tbl = Hashtbl.create 8 in
  List.iter (fun e -> Hashtbl.replace tbl e ()) exports;
  List.iter
    (fun (inst_name, _ci, (comp : Ast.def_component)) ->
      let targets =
        target_instances ~runtime_only:true inst_name comp all_conns sorted
      in
      List.iter (fun (t, _) -> Hashtbl.replace tbl t ()) targets)
    insts;
  tbl

(** Emit the let* chain for instances in a multi-instance group. *)
let pp_group_let_chain ppf tu n need_tuple_return used_vars insts all_conns
    sorted inst_annots exports =
  List.iteri
    (fun i (inst_name, ci, (comp : Ast.def_component)) ->
      let is_last = i = n - 1 in
      let sync = is_sync_return_method comp in
      let var =
        let v = sanitize_ident inst_name in
        if Hashtbl.mem used_vars inst_name then v else "_" ^ v
      in
      if is_last && not need_tuple_return then (
        pf ppf "@,  ";
        if sync then pf ppf "Lwt.return (";
        pp_instance_expr ppf tu inst_name ci comp all_conns sorted inst_annots;
        if sync then pf ppf ")")
      else if sync then (
        pf ppf "@,  let %s = " var;
        pp_instance_expr ppf tu inst_name ci comp all_conns sorted inst_annots;
        pf ppf " in")
      else (
        pf ppf "@,  let* %s = " var;
        pp_instance_expr ppf tu inst_name ci comp all_conns sorted inst_annots;
        pf ppf " in"))
    insts;
  if need_tuple_return then
    pf ppf "@,  Lwt.return (%s)"
      (String.concat ", " (List.map sanitize_ident exports))

(** Emit a lazy group binding. [prev_group] is the name and exports of the
    previous group (if any). [exports] lists instance names this group must
    return for later groups. Each group is a [lazy] value that memoises its
    result, so forcing it multiple times is safe. *)
let pp_group_function ppf tu ~prev_group group_name insts all_conns sorted
    inst_annots exports =
  let n = List.length insts in
  let has_cross_deps = prev_group <> None in
  let needs_lwt_syntax = n > 1 || has_cross_deps in
  let last_inst_name =
    match List.rev insts with (name, _, _) :: _ -> name | [] -> ""
  in
  let need_tuple_return =
    match exports with
    | [] -> false
    | [ single ] -> single <> last_inst_name
    | _ -> true
  in
  if not needs_lwt_syntax then
    match insts with
    | [ (inst_name, ci, comp) ] ->
        let sync = is_sync_return_method comp in
        pf ppf "@,@,let %s = lazy (" group_name;
        if sync then pf ppf "Lwt.return (";
        pp_instance_expr ppf tu inst_name ci comp all_conns sorted inst_annots;
        if sync then pf ppf ")";
        pf ppf ")"
    | _ -> ()
  else (
    pf ppf "@,@,let %s = lazy (" group_name;
    (match prev_group with
    | None -> ()
    | Some (prev_name, prev_exports) -> (
        match prev_exports with
        | [ name ] ->
            pf ppf "@,  let* %s = Lazy.force %s in" (sanitize_ident name)
              prev_name
        | _ ->
            let names = List.map sanitize_ident prev_exports in
            pf ppf "@,  let* (%s) = Lazy.force %s in" (String.concat ", " names)
              prev_name));
    let used_vars = group_used_vars exports insts all_conns sorted in
    pp_group_let_chain ppf tu n need_tuple_return used_vars insts all_conns
      sorted inst_annots exports;
    pf ppf ")")

(** Emit a single Cmdliner term registration for one unresolved param. *)
let pp_one_cmdliner_term ppf ~base_id (p : Ast.spec_param) =
  let param_name = snake_of_camel p.name.data in
  let binding = param_binding_name ~base_id param_name in
  let is_bool_flag =
    p.type_.data = Bool
    &&
    match p.default with
    | Some { data = Literal (Bool false); _ } -> true
    | None -> true
    | _ -> false
  in
  let is_int64 =
    match p.type_.data with Int (I64 | U64) -> true | _ -> false
  in
  pf ppf "@,let %s =" binding;
  let flag_name = String.map (fun c -> if c = '_' then '-' else c) param_name in
  pf ppf "@,  let doc = Cmdliner.Arg.info ~doc:%S [%S] in" param_name flag_name;
  if is_bool_flag then
    pf ppf "@,  Mirage_runtime.register_arg Cmdliner.Arg.(value & flag doc)"
  else
    let conv = cmdliner_conv_of_fpp_type p.type_.data in
    let default =
      match p.default with
      | Some e ->
          let lit = ocaml_literal_of_expr e.data in
          if is_int64 then lit ^ "L" else lit
      | None -> if is_int64 then "0L" else "\"\""
    in
    pf ppf
      "@,  Mirage_runtime.register_arg Cmdliner.Arg.(value & opt %s %s doc)"
      conv default

(** Emit a single registration for an [external param]: reference the module's
    own Cmdliner term via [Mirage_runtime.register_arg @@ Module.param]. *)
let pp_one_external_param ppf ~base_id ~inst_name ~comp_path
    (p : Ast.spec_param) =
  let param_name = snake_of_camel p.name.data in
  let binding = param_binding_name ~base_id param_name in
  let mod_prefix =
    match String.rindex_opt comp_path '.' with
    | Some i -> String.sub comp_path 0 i
    | None -> constructor_name inst_name
  in
  pf ppf "@\nlet %s = Mirage_runtime.register_arg @@@@ %s.%s" binding mod_prefix
    param_name

(** Emit [external param] registrations (must appear before module
    aliases/functor applications to avoid name shadowing). *)
let pp_external_param_terms ppf inst_annots sorted =
  List.iter
    (fun ( inst_name,
           (ci : Ast.def_component_instance),
           (comp : Ast.def_component) ) ->
      if is_runtime_component comp then ()
      else begin
        let params = component_params comp in
        let base_id = instance_base_id ci in
        let comp_path = Ast.string_of_qual_ident ci.Ast.component.data in
        List.iteri
          (fun i ((p : Ast.spec_param), _positional, optional) ->
            if
              p.external_
              && resolve_param_value inst_annots inst_name ci i p = None
              && not optional
            then pp_one_external_param ppf ~base_id ~inst_name ~comp_path p)
          params
      end)
    sorted

(** Emit Cmdliner term registrations for non-external component params that are
    not overridden by annotations or init specs. *)
let pp_param_cmdliner_terms ppf _tu inst_annots sorted =
  List.iter
    (fun (inst_name, ci, (comp : Ast.def_component)) ->
      if is_runtime_component comp then ()
      else begin
        let params = component_params comp in
        let base_id = instance_base_id ci in
        List.iteri
          (fun i ((p : Ast.spec_param), _positional, optional) ->
            if
              (not p.external_)
              && resolve_param_value inst_annots inst_name ci i p = None
              && not optional
            then pp_one_cmdliner_term ppf ~base_id p)
          params
      end)
    sorted

let pp_module_aliases ppf all_conns module_break sorted =
  List.iter
    (fun ( inst_name,
           (ci : Ast.def_component_instance),
           (comp : Ast.def_component) ) ->
      if is_runtime_component comp then ()
      else
        let targets = target_instances inst_name comp all_conns sorted in
        if targets = [] then
          let mod_name = constructor_name inst_name in
          let comp_path = Ast.string_of_qual_ident ci.Ast.component.data in
          if String.contains comp_path '.' && comp_path <> mod_name then (
            module_break ();
            pf ppf "module %s = %s" mod_name comp_path))
    sorted

(** Resolve the functor path for a non-leaf instance. Uses the component's
    qualified FPP path for qualified names, default [Instance_name.Make]. *)
let resolve_functor_path inst_name (ci : Ast.def_component_instance) =
  let comp_path = Ast.string_of_qual_ident ci.Ast.component.data in
  if String.contains comp_path '.' then comp_path
  else constructor_name inst_name ^ ".Make"

let pp_functor_applications ppf all_conns module_break sorted =
  List.iter
    (fun (inst_name, ci, (comp : Ast.def_component)) ->
      if is_runtime_component comp then ()
      else
        let targets = target_instances inst_name comp all_conns sorted in
        if targets <> [] then (
          let mod_name = constructor_name inst_name in
          let path = resolve_functor_path inst_name ci in
          module_break ();
          pf ppf "module %s = %s" mod_name path;
          List.iter
            (fun (target_inst, _) ->
              pf ppf "(%s)" (constructor_name target_inst))
            targets))
    sorted

(** Emit [module type X = Sig.Path] for components with interface ports and an
    [import] declaration. The import path is used directly as the OCaml module
    type path. *)
let pp_derived_module_types ppf tu module_break non_rt =
  List.iter
    (fun ( inst_name,
           (_ci : Ast.def_component_instance),
           (comp : Ast.def_component) ) ->
      if is_runtime_component comp then ()
      else
        let ports = interface_ports tu comp in
        match import_sig_path comp with
        | None -> ()
        | Some sig_path ->
            if ports = [] then ()
            else begin
              let mod_type_name = constructor_name inst_name in
              module_break ();
              pf ppf "module type %s = %s" mod_type_name sig_path
            end)
    non_rt

(** Pretty-print topology body. Module aliases and functor applications are at
    top level, followed by one function per connection group. *)
let pp_topology_body ppf tu topo sorted groups =
  let all_conns = all_connections groups in
  let inst_annots = instance_annotations topo in
  let first_module = ref true in
  let module_break () =
    if !first_module then (
      pf ppf "@,";
      first_module := false);
    pf ppf "@,"
  in
  let non_rt = filter_non_runtime sorted in
  (* External param registrations before module aliases (avoids shadowing) *)
  pp_external_param_terms ppf inst_annots non_rt;
  pp_module_aliases ppf all_conns module_break non_rt;
  pp_functor_applications ppf all_conns module_break non_rt;
  (* Cmdliner registrations for non-external component params *)
  pp_param_cmdliner_terms ppf tu inst_annots non_rt;
  (* Group bindings *)
  let partitioned = partition_instances_by_group non_rt groups all_conns in
  let exports = cross_group_exports partitioned all_conns in
  (* Emit [open Lwt.Syntax] once if any group uses let* *)
  let any_needs_lwt =
    let _, needs =
      List.fold_left2
        (fun (has_prev_exports, acc) (_gname, insts) group_exports ->
          let n = List.length insts in
          let has_cross_deps = has_prev_exports in
          (group_exports <> [], acc || n > 1 || has_cross_deps))
        (false, false) partitioned exports
    in
    needs
  in
  if any_needs_lwt then pf ppf "@,@,open Lwt.Syntax";
  let _prev =
    List.fold_left2
      (fun prev_group (gname, insts) group_exports ->
        pp_group_function ppf tu ~prev_group gname insts all_conns sorted
          inst_annots group_exports;
        if group_exports = [] then None else Some (gname, group_exports))
      None partitioned exports
  in
  ()

(** Whether a topology would produce OCaml code. Any topology with non-runtime
    instances produces output. *)
let topology_has_output tu (topo : Ast.def_topology) =
  let topo = flatten_topology tu topo in
  let resolved = resolve_topology_instances tu topo in
  let connections = all_connections (collect_direct_connections topo) in
  let sorted = topo_sort_instances resolved connections in
  filter_non_runtime sorted <> []

let topology_is_fully_bound tu (topo : Ast.def_topology) =
  let topo = flatten_topology tu topo in
  let resolved = resolve_topology_instances tu topo in
  let connections = all_connections (collect_direct_connections topo) in
  let sorted = topo_sort_instances resolved connections in
  filter_non_runtime sorted <> []

(** Return connect function names for a topology (one per connection group). *)
let topology_connect_names tu (topo : Ast.def_topology) =
  let topo = flatten_topology tu topo in
  let groups = collect_direct_connections topo in
  List.map fst groups

(** Emit [module type] declarations for components with interface ports. *)
let pp_topology_module_types tu ppf (topo : Ast.def_topology) =
  let topo = flatten_topology tu topo in
  let resolved = resolve_topology_instances tu topo in
  let groups = collect_direct_connections topo in
  let connections = all_connections groups in
  let sorted = topo_sort_instances resolved connections in
  let non_rt = filter_non_runtime sorted in
  if non_rt <> [] then begin
    let module_break () = pf ppf "@," in
    pf ppf "@[<v>";
    pp_derived_module_types ppf tu module_break non_rt;
    pf ppf "@]@."
  end

(** Pretty-print a topology as OCaml code. Empty topologies produce no output.
*)
let pp_topology tu ppf (topo : Ast.def_topology) =
  let topo = flatten_topology tu topo in
  let resolved = resolve_topology_instances tu topo in
  let groups = collect_direct_connections topo in
  let connections = all_connections groups in
  let sorted = topo_sort_instances resolved connections in
  let non_rt = filter_non_runtime sorted in
  if non_rt = [] then ()
  else (
    pf ppf "@[<v>(* Generated by ofpp to-ml from topology %s *)" topo.name.data;
    pp_topology_body ppf tu topo sorted groups;
    pf ppf "@]@.")

(* ── .mli generation ─────────────────────────────────────────────── *)

(** The OCaml type of an interface port value of FPP port type [port_qi]:
    [t -> params -> return], or [t -> unit] when the port type is unknown. *)
let port_val_type tu ~type_env port_qi =
  match Option.bind port_qi (fun qi -> resolve_port_def tu qi.Ast.data) with
  | None -> "t -> unit"
  | Some (port_def : Ast.def_port) ->
      let param_types =
        List.map
          (fun ann ->
            let (fp : Ast.formal_param) = (Ast.unannotate ann).Ast.data in
            ocaml_type_of_fpp_type ~type_env fp.type_.data)
          port_def.params
      in
      let ret =
        match port_def.return with
        | Some tn -> ocaml_type_of_fpp_type ~type_env tn.data
        | None -> "unit"
      in
      String.concat " -> " (("t" :: param_types) @ [ ret ])

(** Emit the module type for a component based on its typed ports. When the
    component has typed input ports beyond [connect]/[start], emit
    [sig type t val x : t -> T ... end]; otherwise emit [sig end]. *)
let pp_mli_derived_sig tu ppf (comp : Ast.def_component) =
  let type_env = build_type_env tu in
  let ports = interface_ports tu comp in
  let method_name =
    sync_input_port_name comp |> Option.value ~default:"connect"
  in
  let has_type_t = method_name <> "start" in
  match ports with
  | [] -> pf ppf "sig end"
  | _ ->
      pf ppf "sig";
      if has_type_t then pf ppf "@,  type t";
      List.iter
        (fun (name, port_qi, ocaml_ty) ->
          let ty =
            match ocaml_ty with
            | Some ty -> ty
            | None -> port_val_type tu ~type_env port_qi
          in
          pf ppf "@,  val %s : %s" name ty)
        ports;
      pf ppf "@,end"

(** The return type of a connect/start call. [start] returns [unit]; [connect]
    returns the module's [t]. *)
let mli_return_type inst_name (comp : Ast.def_component) =
  let method_name =
    sync_input_port_name comp |> Option.value ~default:"connect"
  in
  if method_name = "start" then "unit" else constructor_name inst_name ^ ".t"

(** Emit [module type X = Sig.S] for components with [import] and interface
    ports. *)
let pp_mli_module_types ppf tu module_break non_rt =
  List.iter
    (fun ( inst_name,
           (_ci : Ast.def_component_instance),
           (comp : Ast.def_component) ) ->
      if is_runtime_component comp then ()
      else
        match import_sig_path comp with
        | None -> ()
        | Some sig_path ->
            if interface_ports tu comp <> [] then begin
              module_break ();
              pf ppf "module type %s = %s" (constructor_name inst_name) sig_path
            end)
    non_rt

(** Emit module declarations for non-runtime instances. *)
let pp_mli_module_decls ppf tu module_break non_rt all_conns sorted =
  List.iter
    (fun ( inst_name,
           (ci : Ast.def_component_instance),
           (comp : Ast.def_component) ) ->
      let mod_name = constructor_name inst_name in
      let sig_path = import_sig_path comp in
      let has_sig_module_type =
        sig_path <> None && interface_ports tu comp <> []
      in
      let targets = target_instances inst_name comp all_conns sorted in
      let comp_path = Ast.string_of_qual_ident ci.component.data in
      let has_qualified_leaf =
        targets = [] && String.contains comp_path '.' && comp_path <> mod_name
      in
      if not (targets <> [] || has_qualified_leaf) then ()
      else
        match (sig_path, targets) with
        | Some _, _ when has_sig_module_type ->
            module_break ();
            pf ppf "module %s : %s" mod_name (constructor_name inst_name)
        | Some sp, _ ->
            module_break ();
            pf ppf "module %s : %s" mod_name sp
        | None, [] when has_qualified_leaf ->
            module_break ();
            pf ppf "module %s = %s" mod_name comp_path
        | None, [] -> ()
        | None, _ ->
            module_break ();
            pf ppf "module %s : %a" mod_name (pp_mli_derived_sig tu) comp)
    non_rt

(** Look up the return type for an exported instance name. *)
let export_return_type non_rt name =
  match List.find_opt (fun (n, _, _) -> n = name) non_rt with
  | Some (_, _, comp) -> mli_return_type name comp
  | None -> constructor_name name ^ ".t"

(** Compute the return type string for a group binding. *)
let group_return_type non_rt insts group_exports =
  let last_inst_name =
    match List.rev insts with (name, _, _) :: _ -> name | [] -> ""
  in
  match group_exports with
  | ([] | [ _ ])
    when group_exports = [] || List.hd group_exports = last_inst_name -> (
      match List.rev insts with
      | (name, _, comp) :: _ -> mli_return_type name comp
      | [] -> "unit")
  | _ ->
      let types = List.map (export_return_type non_rt) group_exports in
      "(" ^ String.concat " * " types ^ ")"

(** Emit [val] declarations for lazy group bindings. *)
let pp_mli_val_decls ppf non_rt groups all_conns =
  let partitioned = partition_instances_by_group non_rt groups all_conns in
  let exports = cross_group_exports partitioned all_conns in
  List.iter2
    (fun (gname, insts) group_exports ->
      let ret_type = group_return_type non_rt insts group_exports in
      pf ppf
        "@,\
         @,\
         val %s : %s Lwt.t Lazy.t@,\
         (** [%s] starts the instances of its connection group when forced. *)"
        gname ret_type gname)
    partitioned exports

(** Pretty-print the .mli for a topology. Emits module declarations for all
    non-runtime instances, module aliases for leaves, and [val] declarations for
    each connection group lazy binding. *)
let pp_topology_mli tu ppf (topo : Ast.def_topology) =
  let topo = flatten_topology tu topo in
  let resolved = resolve_topology_instances tu topo in
  let groups = collect_direct_connections topo in
  let connections = all_connections groups in
  let sorted = topo_sort_instances resolved connections in
  let non_rt = filter_non_runtime sorted in
  if non_rt = [] then ()
  else begin
    pf ppf "@[<v>(** Generated by ofpp to-ml from topology %s. *)"
      topo.name.data;
    let first_module = ref true in
    let module_break () =
      if !first_module then (
        pf ppf "@,";
        first_module := false);
      pf ppf "@,"
    in
    pp_mli_module_types ppf tu module_break non_rt;
    pp_mli_module_decls ppf tu module_break non_rt connections sorted;
    pp_mli_val_decls ppf non_rt groups connections;
    pf ppf "@]@."
  end

(** Return group function names for the topology. Each element is
    [(func_name, func_name)]. Used by [pp_entry_point] to call the last group
    function. *)
let topology_active_instance_names tu (topo : Ast.def_topology) =
  let topo = flatten_topology tu topo in
  let resolved = resolve_topology_instances tu topo in
  let groups = collect_direct_connections topo in
  let connections = all_connections groups in
  let sorted = topo_sort_instances resolved connections in
  let non_rt = filter_non_runtime sorted in
  let partitioned = partition_instances_by_group non_rt groups connections in
  List.map (fun (gname, _) -> (gname, gname)) partitioned
