open Gen_ml_names

let pf = Fmt.pf

type instance = { name : string; def : Topology.instance_def }
(* An instance of the expanded topology, by full name. *)

(* The OCaml name of the instance [full]: its full name, with [__] between its
   modules. *)
let ocaml_name full = String.concat "__" (String.split_on_char '.' full)
let module_name full = constructor_name (ocaml_name full)
let var_name full = sanitize_ident (ocaml_name full)

(* The value [v] of the first pre-annotation [@ ocaml.key v] of [pre]. *)
let annotation key (pre : string list) =
  let prefix = "ocaml." ^ key ^ " " in
  let n = String.length prefix in
  List.find_map
    (fun s ->
      let s = String.trim s in
      if String.starts_with ~prefix s then
        Some (String.trim (String.sub s n (String.length s - n)))
      else None)
    pre

(* Whether [pre] has the pre-annotation [@ ocaml.key]. *)
let has_annotation key (pre : string list) =
  List.exists (fun s -> String.trim s = "ocaml." ^ key) pre

(* The module type of the interface that the component of [d] imports: the
   [@ ocaml.sig] annotation of the import, or else the full name of the
   interface. The annotation is for an OCaml path that the FPP modules do not
   mirror, such as [Cohttp_lwt.S.Client] for [Cohttp_mirage.Client.S]. *)
let import_sig_path (d : Topology.instance_def) =
  List.find_map
    (fun ann ->
      let pre, node, _post = ann in
      match node.Ast.data with
      | Ast.Spec_import_interface qi -> (
          match annotation "sig" pre with
          | Some _ as sig_path -> sig_path
          | None ->
              let qi = Topology.qualify d.comp_env Interface qi in
              Some (Ast.string_of_qual_ident qi.data))
      | _ -> None)
    d.comp.members

(* The FPP float literal [s] as an OCaml float literal: the shortest decimal
   that reads back as the same float, with a [.] when it has no exponent. A
   binary64 float needs at most 17 significant digits. *)
let ocaml_float s =
  let x = float_of_string s in
  let rec shortest digits =
    let t = Fmt.str "%.*g" digits x in
    if digits >= 17 || float_of_string t = x then t else shortest (digits + 1)
  in
  if not (Float.is_finite x) then "infinity"
  else
    let t = shortest 1 in
    if String.exists (fun c -> c = '.' || c = 'e') t then t else t ^ "."

(* The OCaml literal of [v], a value of the type [tn], if it
   has one in the converter of [tn]. *)
let default_literal (tn : Ast.type_name) (v : Check_tu_env.eval_result) =
  let signed negative s = if negative then "(" ^ s ^ ")" else s in
  let float f = signed (f < 0.) (Fmt.kstr ocaml_float "%.17g" f) in
  match (tn, v) with
  | Int (I64 | U64), Int n -> Some (signed (n < 0) (Fmt.str "%dL" n))
  | Int _, Int n -> Some (signed (n < 0) (string_of_int n))
  | Float _, Int n -> Some (float (Float.of_int n))
  | Float _, Float f -> Some (float f)
  | Bool, Bool b -> Some (string_of_bool b)
  | (String _ | Qual _), String s -> Fmt.kstr Option.some "%S" s
  | _ -> None

(* The OCaml code of the override [instance i(p = e)] of a parameter [p] of
   the type [tn]. {!Topology} gives [e] as the literal of its value when it has
   one, so that [e] has the same value in any scope [env], and leaves a name
   that names no FPP constant: the OCaml value that it stands for, as in
   [p = None].

   @raise Invalid_argument when OCaml cannot write the value in [tn]. *)
let override_code env (tn : Ast.type_name) (e : Ast.expr Ast.node) =
  match e.data with
  | Ident id -> id.data
  | _ -> (
      let v, _ = Check_tu_env.eval_expr ~scope:[] env e in
      match default_literal tn v with
      | Some code -> code
      | None ->
          Fmt.invalid_arg "%a: OCaml cannot write the value %a in the type %a"
            Ast.pp_loc e.loc Print.pp_expr e.data Print.pp_type_name tn)

(* The instances of the expanded topology [members], by full name, each with
   its parameter overrides [instance i(p = v)]. *)
let instance_annotations members =
  List.map
    (fun (name, (ci : Ast.spec_comp_instance)) -> (name, ci.params))
    (Topology.instance_names members)

(* The overrides [instance inst_name(p = v)] of [inst_annots], from the
   snake-case name of [p] to [v]. *)
let instance_param_annotations inst_annots inst_name =
  let tbl = Hashtbl.create 4 in
  List.iter
    (fun (n, ci_params) ->
      if n = inst_name then
        List.iter
          (fun ((name : Ast.ident Ast.node), (value : Ast.expr Ast.node)) ->
            let param_name = snake_of_camel name.data in
            Hashtbl.replace tbl param_name value)
          ci_params)
    inst_annots;
  tbl

(* A component named [Runtime] (possibly nested in a module, e.g.
   [Stacks.Runtime]) is a runtime config provider. Its output ports model
   labeled keyword arguments injected into the [connect] call of target
   instances. Runtime instances produce no module alias, no functor
   application, and no lazy binding. *)
let is_runtime_component (comp : Ast.def_component) = comp.name.data = "Runtime"

(* Whether a port on a Runtime component is annotated [@ ocaml.optional]. *)
let is_optional_runtime_port (comp : Ast.def_component) port_name =
  List.exists
    (fun ((pre, node, _) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_port_instance (Ast.General p) ->
          snake_of_camel p.name.data = port_name
          && has_annotation "optional" pre
      | _ -> false)
    comp.members

(* The first sync or async input port of [comp], with whether it is sync. *)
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

(* The name of the constructor of [comp]: its first sync or async input port,
   or [connect]. *)
let method_name (comp : Ast.def_component) =
  constructor_port comp |> Option.fold ~none:"connect" ~some:fst

(* Whether the constructor of [comp] returns a value that is not a promise: a
   sync input port is bound with [let], an async one, or none, with [let*]. *)
let is_sync_return_method (comp : Ast.def_component) =
  match constructor_port comp with
  | Some (_, is_sync) -> is_sync
  | None -> false

(* The [param] specifiers of [comp], each with whether it is annotated
   [@ ocaml.positional] and whether it is annotated [@ ocaml.optional]. *)
let component_params (comp : Ast.def_component) =
  List.filter_map
    (fun ((pre, node, _post) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_param p ->
          Some
            (p, has_annotation "positional" pre, has_annotation "optional" pre)
      | _ -> None)
    comp.members

(* The init specifiers of the instance [d] by the value of their phase: phase
   [n] is the OCaml code of the parameter at index [n], from 0. *)
let init_spec_overrides (d : Topology.instance_def) =
  let tbl = Hashtbl.create 4 in
  List.iter
    (fun ann ->
      let si : Ast.spec_init = (Ast.unannotate ann).Ast.data in
      match Check_tu_env.eval_int d.inst_env si.phase with
      | Some n -> Hashtbl.replace tbl n si.code.data
      | None -> ())
    d.inst.init;
  tbl

(* Map an FPP type to its Cmdliner converter name. *)
let cmdliner_conv_of_fpp_type (tn : Ast.type_name) =
  match tn with
  | Bool -> "bool"
  | Int (I8 | I16 | I32 | U8 | U16 | U32) -> "int"
  | Int (I64 | U64) -> "int64"
  | Float (F32 | F64) -> "float"
  | String _ | Qual _ -> "string"

(* The labelled arguments that Runtime instances give [inst_name]: the port of
   each connection from a Runtime instance to [inst_name], with whether it is
   optional. *)
let runtime_labelled_args inst_name sorted connections =
  List.filter_map
    (fun (c : Topology.connection) ->
      if c.to_.instance = inst_name then
        match List.find_opt (fun i -> i.name = c.from.instance) sorted with
        | Some i when is_runtime_component i.def.comp ->
            let port = snake_of_camel c.from.port in
            Some (port, is_optional_runtime_port i.def.comp port)
        | _ -> None
      else None)
    connections

let collect_general_ports (comp : Ast.def_component) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Spec_port_instance (Ast.General p) -> Some p
      | _ -> None)
    comp.members

let collect_general_ports_annotated (comp : Ast.def_component) =
  List.filter_map
    (fun ((pre, node, _) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_port_instance (Ast.General p) -> Some (pre, p)
      | _ -> None)
    comp.members

(* Collect the names of instances that [inst_name] connects to. *)
let connection_targets inst_name connections =
  List.filter_map
    (fun (c : Topology.connection) ->
      if c.from.instance = inst_name then Some c.to_.instance else None)
    connections

(* Topologically sort instances: instances with no output ports first, then
   those that connect only to already-placed instances. Falls back to input
   order when no strict ordering is possible. *)
let topo_sort_instances resolved connections =
  let instance_outputs =
    List.map (fun i -> (i.name, connection_targets i.name connections)) resolved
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
      (fun entry ->
        let all_placed =
          List.for_all
            (fun t -> List.exists (fun i -> i.name = t) !placed)
            (targets_of entry.name)
        in
        if all_placed then (
          placed := !placed @ [ entry ];
          changed := true)
        else new_remaining := !new_remaining @ [ entry ])
      !remaining;
    remaining := !new_remaining
  done;
  !placed @ !remaining

let conns_from inst_name port_name connections =
  List.filter
    (fun (c : Topology.connection) ->
      c.from.instance = inst_name && snake_of_camel c.from.port = port_name)
    connections

(* Compute unique target instances for an instance from its output port
   connections, deduped and ordered by first occurrence.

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
  let add_target (c : Topology.connection) =
    let to_inst = c.to_.instance in
    if not (Hashtbl.mem seen to_inst) then (
      Hashtbl.add seen to_inst ();
      if List.exists (fun i -> i.name = to_inst) sorted then
        targets := to_inst :: !targets)
  in
  List.iter
    (fun (outp : Ast.port_instance_general) ->
      let port_name = snake_of_camel outp.name.data in
      List.iter add_target (conns_from inst_name port_name connections))
    outputs;
  List.rev !targets

let filter_non_runtime sorted =
  List.filter (fun i -> not (is_runtime_component i.def.comp)) sorted

(* Assign each instance to its earliest connection group, or to a synthetic
   group named after its sync input port if it appears in no group. *)
let assign_instances_to_groups non_rt groups =
  let assigned = Hashtbl.create 16 in
  List.iter
    (fun i ->
      let earliest =
        List.find_map
          (fun (gname, conns) ->
            let appears =
              List.exists
                (fun (c : Topology.connection) ->
                  c.from.instance = i.name || c.to_.instance = i.name)
                conns
            in
            if appears then Some gname else None)
          groups
      in
      match earliest with
      | Some g -> Hashtbl.replace assigned i.name g
      | None -> Hashtbl.replace assigned i.name (method_name i.def.comp))
    non_rt;
  assigned

(* The groups in order: the declared ones, then the synthetic ones. *)
let compute_group_order non_rt groups assigned =
  let declared = List.map fst groups in
  let synthetic =
    List.filter_map
      (fun i ->
        let g = Hashtbl.find assigned i.name in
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

(* Pull backward cross-group dependencies into the earlier group. If an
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
      (fun i ->
        let my_group = Hashtbl.find assigned i.name in
        let my_idx = group_index my_group in
        let deps = connection_targets i.name all_conns in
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
        List.filter (fun i -> Hashtbl.find assigned i.name = gname) non_rt
      in
      if insts <> [] then Some (gname, insts) else None)
    group_order

(* For each group, compute which values it must return. This includes both
   instances produced by this group and pass-through values received from
   earlier groups that later groups still need. *)
let cross_group_exports partitioned all_conns =
  let n = List.length partitioned in
  let all_up_to =
    Array.init n (fun i ->
        List.concat_map
          (fun (_, insts) -> List.map (fun i -> i.name) insts)
          (List.filteri (fun j _ -> j <= i) partitioned))
  in
  List.mapi
    (fun i (_gname, _insts) ->
      if i = n - 1 then []
      else
        let later_inst_names =
          List.concat_map
            (fun (_, later_insts) -> List.map (fun i -> i.name) later_insts)
            (List.filteri (fun j _ -> j > i) partitioned)
        in
        let later_deps =
          List.concat_map
            (fun later_name -> connection_targets later_name all_conns)
            later_inst_names
        in
        List.filter (fun name -> List.mem name later_deps) all_up_to.(i))
    partitioned

(* Whether a port is a dependency-only marker ([port Dep]). Dep ports model
   functor arguments in the connection graph but should not surface as labeled
   connect parameters. *)
let is_dep_port (p : Ast.port_instance_general) =
  match p.port with
  | Some qi -> (
      match qi.data with Ast.Unqualified id -> id.data = "Dep" | _ -> false)
  | None -> true (* typeless ports are dependency-only *)

(* The port definition [qi] in [env], with its scope. *)
let port_def env (qi : Ast.qual_ident Ast.node) =
  match Check_tu_env.find `Port env qi.data with
  | Some (env, { def = Port_def p; _ }) -> Some (env, p)
  | _ -> None

(* Build an association list mapping FPP type names to OCaml type strings, from
   [@ ocaml.type X] annotations on abstract type, enum, and struct definitions.
*)
let build_type_env tu =
  let from_members members =
    List.filter_map
      (fun ((pre, node, _) : Ast.module_member Ast.node Ast.annotated) ->
        match node.Ast.data with
        | Ast.Def_abs_type t ->
            Option.map (fun ty -> (t.name.data, ty)) (annotation "type" pre)
        | Ast.Def_enum e ->
            Option.map (fun ty -> (e.name.data, ty)) (annotation "type" pre)
        | Ast.Def_struct s ->
            Option.map (fun ty -> (s.name.data, ty)) (annotation "type" pre)
        | _ -> None)
      members
  in
  from_members tu.Ast.tu_members

(* The interface port [(name, port definition, OCaml type)] of the port [p],
   whose type is defined in [env], with the pre-annotations [pre], unless [p] is
   not a sync input or is [connect] or the method [method_name]. *)
let interface_port env method_name pre (p : Ast.spec_port_instance) =
  match p with
  | Ast.General p when p.kind = Sync_input ->
      let fpp_name = snake_of_camel p.name.data in
      if fpp_name = method_name || fpp_name = "connect" then None
      else
        let ot = annotation "type" pre in
        if p.port <> None || ot <> None then
          let name = Option.value ~default:fpp_name (annotation "name" pre) in
          Some (name, Option.bind p.port (port_def env), ot)
        else None
  | _ -> None

(* The interface sync input ports of an instance, excluding [connect] and
   [start] (which are structural, not interface ports): those of the interfaces
   that its component imports, then its own. A port is an interface port if it
   has a typed port reference OR an [@ ocaml.type] annotation. [env] resolves
   the full names of the imported port types. *)
let interface_ports env (d : Topology.instance_def) =
  let method_name = method_name d.comp in
  let direct =
    List.filter_map
      (fun ((pre, node, _post) : Ast.component_member Ast.node Ast.annotated) ->
        match node.Ast.data with
        | Ast.Spec_port_instance p ->
            interface_port d.comp_env method_name pre p
        | _ -> None)
      d.comp.members
  in
  let imported =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Spec_import_interface qi ->
            List.filter_map
              (fun (pre, (n : _ Ast.node), _) ->
                interface_port env method_name pre n.data)
              (Topology.interface_members d.comp_env qi)
        | _ -> [])
      d.comp.members
  in
  imported @ direct

(* Whether [p] is an interface port: its port type has a return type or
   parameters, or it is annotated [@ ocaml.type]. An interface port models an
   operation of the module, not a dependency in the connection graph. *)
let is_interface_port env (pre : string list) (p : Ast.port_instance_general) =
  annotation "type" pre <> None
  ||
  match Option.bind p.port (port_def env) with
  | Some (_, pd) -> pd.return <> None || pd.params <> []
  | None -> false

(* The struct definition [qi] in [env]. *)
let struct_def env (qi : Ast.qual_ident Ast.node) =
  match Check_tu_env.type_definition env qi.data with
  | Some (_, Struct_def s) -> Some s
  | _ -> None

type effective_param = {
  fpp_name : string;
  type_ : Ast.type_name Ast.node;
  labeled : bool;
}
(* A parameter of a connect call: a parameter of the constructor port, or a
   field of a struct parameter. *)

let flat_param (fp : Ast.formal_param) =
  let name = fp.name.data in
  let positional = String.length name > 0 && name.[0] = '_' in
  { fpp_name = name; type_ = fp.type_; labeled = not positional }

(* The connect parameters of the port parameters [params], defined in [env]: a
   struct parameter gives a labeled parameter per field, and another parameter
   is labeled unless its name starts with [_]. *)
let expand_port_params (env, (params : Ast.formal_param_list)) =
  List.concat_map
    (fun ann ->
      let (fp : Ast.formal_param) = (Ast.unannotate ann).Ast.data in
      let struct_def =
        match fp.type_.data with Ast.Qual qi -> struct_def env qi | _ -> None
      in
      match struct_def with
      | Some s ->
          List.map
            (fun (m_ann : Ast.struct_type_member Ast.node Ast.annotated) ->
              let m = (Ast.unannotate m_ann).Ast.data in
              { fpp_name = m.name.data; type_ = m.type_; labeled = true })
            s.members
      | None -> [ flat_param fp ])
    params

(* Extract formal params from the constructor port's type definition. When a
   component declares [async input port init: SomePort] and [SomePort] has
   formal parameters, those params become labeled arguments on the constructor
   call. They come with the scope of their port. *)
let connect_port_params (d : Topology.instance_def) =
  let method_name = method_name d.comp in
  List.find_map
    (fun ((_pre, node, _post) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_port_instance (Ast.General p)
        when (p.kind = Sync_input || p.kind = Async_input)
             && snake_of_camel p.name.data = method_name -> (
          match Option.bind p.port (port_def d.comp_env) with
          | Some (env, pd) when pd.params <> [] -> Some (env, pd.params)
          | _ -> None)
      | _ -> None)
    d.comp.members
  |> Option.value ~default:(d.comp_env, [])

(* Resolve the value for a port param on an instance from the native FPP
   [instance name(param = expr)] overrides. *)
let resolve_port_param_value inst_annots inst_name param_name =
  let annot_overrides = instance_param_annotations inst_annots inst_name in
  Hashtbl.find_opt annot_overrides param_name

(* The input ports of the component of [i] that have no incoming connection to
   [i]. These surface as labeled parameters of the generated [connect] function.
   Dependency-only ports ([Dep]) and interface ports (layer 2 API declarations)
   are excluded. *)
let unconnected_input_ports i connections =
  let input_ports =
    List.filter_map
      (fun (pre, (p : Ast.port_instance_general)) ->
        if
          p.kind <> Output
          && (not (is_dep_port p))
          && not (is_interface_port i.def.comp_env pre p)
        then Some p
        else None)
      (collect_general_ports_annotated i.def.comp)
  in
  List.filter
    (fun (p : Ast.port_instance_general) ->
      let port_name = snake_of_camel p.name.data in
      not
        (List.exists
           (fun (c : Topology.connection) ->
             c.to_.instance = i.name && snake_of_camel c.to_.port = port_name)
           connections))
    input_ports

(* The setting of a parameter of an instance: its override
   [instance i(p = v)], or the code of an init phase. *)
type setting = Override of Ast.expr Ast.node | Code of string

(* The setting of the parameter [p], at index [idx], of the instance
   [inst_name]: its override, or else the code of the init phase [idx], or else
   [None], for a Cmdliner term with the default of [p]. *)
let param_setting inst_annots inst_name (d : Topology.instance_def) idx
    (p : Ast.spec_param) =
  let param_name = snake_of_camel p.name.data in
  let annot_overrides = instance_param_annotations inst_annots inst_name in
  match Hashtbl.find_opt annot_overrides param_name with
  | Some v -> Some (Override v)
  | None ->
      let init_overrides = init_spec_overrides d in
      Option.map (fun c -> Code c) (Hashtbl.find_opt init_overrides idx)

(* The OCaml code of the setting of the parameter [p] of the instance [d]. *)
let setting_code (d : Topology.instance_def) (p : Ast.spec_param) = function
  | Override v -> override_code d.comp_env p.type_.data v
  | Code c -> c

(* Resolve the source instance variable for a runtime labelled argument
   targeting [inst_name]. Returns the sanitized instance name of the Runtime
   instance providing the argument. *)
let resolve_runtime_arg_source inst_name arg connections =
  List.find_map
    (fun (c : Topology.connection) ->
      if c.to_.instance = inst_name && snake_of_camel c.from.port = arg then
        Some (var_name c.from.instance)
      else None)
    connections

(* Wrap a string literal value with the appropriate conversion for an external
   type. For example, if the param type is [Cidr] with
   [@ ocaml.type Ipaddr.V4.Prefix.t], wraps ["10.0.0.2/24"] as
   [(Ipaddr.V4.Prefix.of_string_exn "10.0.0.2/24")]. Returns [code] unchanged
   for primitive types or non-string values. *)
let wrap_typed_value ~type_env (ep : effective_param) code =
  match ep.type_.data with
  | Ast.Qual qi ->
      if String.starts_with ~prefix:"\"" code then
        let type_name = Ast.string_of_qual_ident qi.data in
        match List.assoc_opt type_name type_env with
        | Some ocaml_type when String.length ocaml_type > 2 ->
            let prefix =
              if String.ends_with ~suffix:".t" ocaml_type then
                String.sub ocaml_type 0 (String.length ocaml_type - 2)
              else ocaml_type
            in
            Fmt.str "(%s.of_string_exn %s)" prefix code
        | _ -> code
      else code
  | _ -> code

(* Emit runtime labelled arguments on a connect call. Required arguments are
   emitted as [~arg:(inst__arg ())], referencing the Cmdliner-registered term.
   Optional arguments are omitted entirely, letting the callee use its default
   value. *)
let pp_runtime_labelled_args ppf inst_name args connections =
  List.iter
    (fun (arg, optional) ->
      if optional then ()
      else
        match resolve_runtime_arg_source inst_name arg connections with
        | Some inst_var -> pf ppf " ~%s:(%s__%s ())" arg inst_var arg
        | None -> pf ppf " ~%s" arg)
    args

(* The parameters that the generated code binds, with their instances: those
   of the instances [non_rt] that are not optional and that no override or init
   spec sets. *)
let bound_params inst_annots non_rt =
  List.concat_map
    (fun inst ->
      List.concat
        (List.mapi
           (fun i ((p : Ast.spec_param), _positional, optional) ->
             if
               (not optional)
               && Option.is_none
                    (param_setting inst_annots inst.name inst.def i p)
             then [ (inst, p) ]
             else [])
           (component_params inst.def.comp)))
    non_rt

(* The OCaml name of each parameter of [bound], by the name of its instance,
   as snake-case parts: its own name, or the parts of the name of its instance
   and its own name where another parameter of [bound] has a name that is spelt
   the same in OCaml. *)
let param_names bound =
  let q inst_name (p : Ast.spec_param) = inst_name ^ "." ^ p.name.data in
  let parts = name_parts (List.map (fun (inst, p) -> q inst.name p) bound) in
  fun inst_name p -> List.map snake_of_camel (parts (q inst_name p))

(* The binding of a parameter whose OCaml name is [parts]. *)
let param_binding parts = sanitize_ident (String.concat "_" parts)

(* Emit component params as labelled or positional arguments. *)
let pp_component_params ppf ~names has_any_arg positional_params inst_annots
    inst_name def params =
  List.iteri
    (fun i ((p : Ast.spec_param), positional, optional) ->
      let param_name = snake_of_camel p.name.data in
      let prefix = if optional then "?" else "~" in
      match param_setting inst_annots inst_name def i p with
      | Some s ->
          let code = setting_code def p s in
          has_any_arg := true;
          if positional then
            positional_params :=
              (fun () -> pf ppf " %s" code) :: !positional_params
          else pf ppf " %s%s:%s" prefix param_name code
      | None ->
          if optional then ()
          else (
            has_any_arg := true;
            let binding = param_binding (names inst_name p) in
            if positional then
              positional_params :=
                (fun () -> pf ppf " (%s ())" binding) :: !positional_params
            else pf ppf " ~%s:(%s ())" param_name binding))
    params

(* Emit port params expanded through struct types. *)
let pp_port_params ppf ~type_env has_any_arg inst_annots inst_name port_params =
  let expanded_params = expand_port_params port_params in
  List.iter
    (fun (ep : effective_param) ->
      let raw_name = ep.fpp_name in
      let base_name =
        if (not ep.labeled) && String.length raw_name > 0 && raw_name.[0] = '_'
        then String.sub raw_name 1 (String.length raw_name - 1)
        else raw_name
      in
      let param_name = snake_of_camel base_name in
      let annot_name = snake_of_camel raw_name in
      match resolve_port_param_value inst_annots inst_name annot_name with
      | Some e ->
          has_any_arg := true;
          let code = override_code (fst port_params) ep.type_.data e in
          let code = wrap_typed_value ~type_env ep code in
          if ep.labeled then pf ppf " ~%s:%s" param_name code
          else pf ppf " %s" code
      | None -> ())
    expanded_params

(* Emit the connect expression [Mod.method args] of an instance, without the
   [let*] and the [in] that its caller adds. *)
let pp_instance_expr ppf ~type_env ~names i connections sorted inst_annots =
  let inst_name = i.name and comp = i.def.comp in
  let mod_name = module_name inst_name in
  let method_name = method_name comp in
  let targets =
    target_instances ~runtime_only:true inst_name comp connections sorted
  in
  let rt_args = runtime_labelled_args inst_name sorted connections in
  let params = component_params comp in
  let port_params = connect_port_params i.def in
  let config_ports = unconnected_input_ports i connections in
  (* The constructor port names the method, not a labeled argument. *)
  let config_ports =
    List.filter
      (fun (p : Ast.port_instance_general) ->
        snake_of_camel p.name.data <> method_name)
      config_ports
  in
  pf ppf "%s.%s" mod_name method_name;
  pp_runtime_labelled_args ppf inst_name rt_args connections;
  let has_any_arg = ref (rt_args <> []) in
  let positional_params = ref [] in
  pp_component_params ppf ~names has_any_arg positional_params inst_annots
    inst_name i.def params;
  pp_port_params ppf ~type_env has_any_arg inst_annots inst_name port_params;
  List.iter
    (fun (p : Ast.port_instance_general) ->
      has_any_arg := true;
      pf ppf " ~%s" (sanitize_ident p.name.data))
    config_ports;
  List.iter
    (fun target_inst ->
      has_any_arg := true;
      pf ppf " %s" (var_name target_inst))
    targets;
  List.iter (fun f -> f ()) (List.rev !positional_params);
  if not !has_any_arg then pf ppf " ()"

(* The instance names that later instances or the exports refer to. *)
let group_used_vars exports insts all_conns sorted =
  let tbl = Hashtbl.create 8 in
  List.iter (fun e -> Hashtbl.replace tbl e ()) exports;
  List.iter
    (fun i ->
      let targets =
        target_instances ~runtime_only:true i.name i.def.comp all_conns sorted
      in
      List.iter (fun t -> Hashtbl.replace tbl t ()) targets)
    insts;
  tbl

(* Emit the let* chain for instances in a multi-instance group. *)
let pp_group_let_chain ppf ~type_env ~names n need_tuple_return used_vars insts
    all_conns sorted inst_annots exports =
  List.iteri
    (fun k i ->
      let is_last = k = n - 1 in
      let sync = is_sync_return_method i.def.comp in
      let var =
        let v = var_name i.name in
        if Hashtbl.mem used_vars i.name then v else "_" ^ v
      in
      if is_last && not need_tuple_return then (
        pf ppf "@,  ";
        if sync then pf ppf "Lwt.return (";
        pp_instance_expr ppf ~type_env ~names i all_conns sorted inst_annots;
        if sync then pf ppf ")")
      else if sync then (
        pf ppf "@,  let %s = " var;
        pp_instance_expr ppf ~type_env ~names i all_conns sorted inst_annots;
        pf ppf " in")
      else (
        pf ppf "@,  let* %s = " var;
        pp_instance_expr ppf ~type_env ~names i all_conns sorted inst_annots;
        pf ppf " in"))
    insts;
  if need_tuple_return then
    pf ppf "@,  Lwt.return (%s)"
      (String.concat ", " (List.map var_name exports))

(* Emit a lazy group binding. [prev_group] is the name and exports of the
   previous group (if any). [exports] lists instance names this group must
   return for later groups. Each group is a [lazy] value that memoises its
   result, so forcing it multiple times is safe. *)
let pp_group_function ppf ~type_env ~names ~prev_group group_name insts
    all_conns sorted inst_annots exports =
  let n = List.length insts in
  let has_cross_deps = prev_group <> None in
  let needs_lwt_syntax = n > 1 || has_cross_deps in
  let last_inst_name =
    match List.rev insts with i :: _ -> i.name | [] -> ""
  in
  let need_tuple_return =
    match exports with
    | [] -> false
    | [ single ] -> single <> last_inst_name
    | _ -> true
  in
  if not needs_lwt_syntax then
    match insts with
    | [ i ] ->
        let sync = is_sync_return_method i.def.comp in
        pf ppf "@,@,let %s = lazy (" group_name;
        if sync then pf ppf "Lwt.return (";
        pp_instance_expr ppf ~type_env ~names i all_conns sorted inst_annots;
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
            pf ppf "@,  let* %s = Lazy.force %s in" (var_name name) prev_name
        | _ ->
            let vars = List.map var_name prev_exports in
            pf ppf "@,  let* (%s) = Lazy.force %s in" (String.concat ", " vars)
              prev_name));
    let used_vars = group_used_vars exports insts all_conns sorted in
    pp_group_let_chain ppf ~type_env ~names n need_tuple_return used_vars insts
      all_conns sorted inst_annots exports;
    pf ppf ")")

(* Emit a single Cmdliner term registration for one unresolved param [p] of a
   component defined in [env], with the value of its default. *)
let pp_one_cmdliner_term ppf ~env ~names ~inst (p : Ast.spec_param) =
  let param_name = snake_of_camel p.name.data in
  let binding = param_binding (names inst p) in
  let default =
    Option.map (fun e -> fst (Check_tu_env.eval_expr ~scope:[] env e)) p.default
  in
  pf ppf "@,let %s =" binding;
  let flag_name = String.map (fun c -> if c = '_' then '-' else c) param_name in
  pf ppf "@,  let doc = Cmdliner.Arg.info ~doc:%S [%S] in" param_name flag_name;
  let conv = cmdliner_conv_of_fpp_type p.type_.data in
  match
    (p.type_.data, default, Option.bind default (default_literal p.type_.data))
  with
  | Bool, (None | Some (Bool false)), _ ->
      pf ppf "@,  Mirage_runtime.register_arg Cmdliner.Arg.(value & flag doc)"
  | _, _, Some literal ->
      pf ppf
        "@,  Mirage_runtime.register_arg Cmdliner.Arg.(value & opt %s %s doc)"
        conv literal
  | _ ->
      (* A parameter with no default, or one that OCaml cannot write in its
         converter, is required on the command line. *)
      pf ppf
        "@,\
        \  Mirage_runtime.register_arg Cmdliner.Arg.(required & opt (some %s) \
         None doc)"
        conv

(* Emit a single registration for an [external param]: reference the module's
   own Cmdliner term via [Mirage_runtime.register_arg @@ Module.param]. *)
let pp_one_external_param ppf ~names ~inst_name ~comp_name (p : Ast.spec_param)
    =
  let param_name = snake_of_camel p.name.data in
  let binding = param_binding (names inst_name p) in
  let mod_prefix =
    match Check_env.scope_of comp_name with
    | "" -> module_name inst_name
    | prefix -> prefix
  in
  pf ppf "@\nlet %s = Mirage_runtime.register_arg @@@@ %s.%s" binding mod_prefix
    param_name

(* Emit the registrations of the [external param]s of [bound] (must appear
   before module aliases/functor applications to avoid name shadowing). *)
let pp_external_param_terms ppf ~names bound =
  List.iter
    (fun (inst, (p : Ast.spec_param)) ->
      if p.external_ then
        pp_one_external_param ppf ~names ~inst_name:inst.name
          ~comp_name:inst.def.comp_name p)
    bound

(* Emit the Cmdliner term registrations of the other parameters of [bound]. *)
let pp_param_cmdliner_terms ppf ~names bound =
  List.iter
    (fun (inst, (p : Ast.spec_param)) ->
      if not p.external_ then
        pp_one_cmdliner_term ppf ~env:inst.def.comp_env ~names ~inst:inst.name p)
    bound

let pp_module_aliases ppf all_conns module_break non_rt =
  List.iter
    (fun i ->
      let targets = target_instances i.name i.def.comp all_conns non_rt in
      if targets = [] then
        let mod_name = module_name i.name in
        let comp_name = i.def.comp_name in
        if String.contains comp_name '.' && comp_name <> mod_name then (
          module_break ();
          pf ppf "module %s = %s" mod_name comp_name))
    non_rt

(* The functor path of a non-leaf instance: the full name of its component when
   it is in a module, [Instance_name.Make] otherwise. *)
let functor_path i =
  let comp_name = i.def.comp_name in
  if String.contains comp_name '.' then comp_name
  else module_name i.name ^ ".Make"

let pp_functor_applications ppf all_conns module_break non_rt =
  List.iter
    (fun i ->
      let targets = target_instances i.name i.def.comp all_conns non_rt in
      if targets <> [] then (
        module_break ();
        pf ppf "module %s = %s" (module_name i.name) (functor_path i);
        List.iter (fun t -> pf ppf "(%s)" (module_name t)) targets))
    non_rt

(* Emit [module type X = Sig.Path] for components with interface ports and an
   [import] declaration. The import path is used directly as the OCaml module
   type path. *)
let pp_derived_module_types ppf env module_break non_rt =
  List.iter
    (fun i ->
      let ports = interface_ports env i.def in
      match import_sig_path i.def with
      | None -> ()
      | Some sig_path ->
          if ports = [] then ()
          else begin
            let mod_type_name = module_name i.name in
            module_break ();
            pf ppf "module type %s = %s" mod_type_name sig_path
          end)
    non_rt

type resolved = {
  env : Check_tu_env.tu_env;
  type_env : (string * string) list;
  inst_annots : (string * (Ast.ident Ast.node * Ast.expr Ast.node) list) list;
  groups : (string * Topology.connection list) list;
  connections : Topology.connection list;
  sorted : instance list;
  non_rt : instance list;
}

(* The construction connections of [connections], those of the graphs that are
   not named [Dataflow], by graph, in the order of their first connection. The
   [Dataflow] graphs model runtime callbacks, not functor dependencies. *)
let construction_groups connections =
  let graph (c : Topology.connection) = snake_of_camel c.graph in
  let connections = List.filter (fun c -> graph c <> "dataflow") connections in
  let names =
    List.fold_left
      (fun names c ->
        if List.mem (graph c) names then names else graph c :: names)
      [] connections
  in
  List.rev_map
    (fun name -> (name, List.filter (fun c -> graph c = name) connections))
    names

(* The expansion of [topo]: its construction connections, its instances in
   dependency order, and those whose component is not [Runtime]. *)
let resolve tu topo =
  let env, members, instances, connections =
    match Topology.of_definition tu topo with
    | None -> (Check_tu_env.build_tu_env [], [], [], [])
    | Some t ->
        let ctx = Topology.ctx (Check_tu_env.build_tu_env tu.Ast.tu_members) in
        let instances =
          List.filter_map
            (fun (name, _) ->
              match Topology.instance_def ctx name with
              | Ok def -> Some { name; def }
              | Error _ -> None)
            (Topology.instance_names t.members)
        in
        (t.env, t.members, instances, Topology.connections t)
  in
  let groups = construction_groups connections in
  let connections = List.concat_map snd groups in
  let sorted = topo_sort_instances instances connections in
  {
    env;
    type_env = build_type_env tu;
    inst_annots = instance_annotations members;
    groups;
    connections;
    sorted;
    non_rt = filter_non_runtime sorted;
  }

(* The parameters of [r] whose bindings are spelt as one before them, or as an
   instance or a group binding of [r], in [topo]. *)
let param_clashes (topo : Ast.def_topology) r =
  let bound = bound_params r.inst_annots r.non_rt in
  let names = param_names bound in
  let taken =
    List.map fst (partition_instances_by_group r.non_rt r.groups r.connections)
    @ List.map (fun i -> var_name i.name) r.non_rt
  in
  clashes
    ~scope:[ (`Topology, topo.name.data) ]
    ~taken "name"
    (List.map
       (fun (inst, (p : Ast.spec_param)) ->
         ( Fmt.str "parameter '%s.%s'" inst.name p.name.data,
           p.name,
           param_binding (names inst.name p) ))
       bound)

let errors tu topo = param_clashes topo (resolve tu topo)

(* A function that starts the next module declaration, after an empty line
   before the first one. *)
let module_breaker ppf =
  let first = ref true in
  fun () ->
    if !first then (
      pf ppf "@,";
      first := false);
    pf ppf "@,"

(* Pretty-print topology body. Module aliases and functor applications are at
   top level, followed by one function per connection group. *)
let pp_topology_body ppf r =
  let {
    type_env;
    inst_annots;
    groups;
    connections = all_conns;
    sorted;
    non_rt;
    _;
  } =
    r
  in
  let module_break = module_breaker ppf in
  let bound = bound_params inst_annots non_rt in
  let names = param_names bound in
  pp_external_param_terms ppf ~names bound;
  pp_module_aliases ppf all_conns module_break non_rt;
  pp_functor_applications ppf all_conns module_break non_rt;
  pp_param_cmdliner_terms ppf ~names bound;
  let partitioned = partition_instances_by_group non_rt groups all_conns in
  let exports = cross_group_exports partitioned all_conns in
  let _, any_needs_lwt =
    List.fold_left2
      (fun (has_prev_exports, acc) (_, insts) group_exports ->
        (group_exports <> [], acc || List.length insts > 1 || has_prev_exports))
      (false, false) partitioned exports
  in
  if any_needs_lwt then pf ppf "@,@,open Lwt.Syntax";
  List.fold_left2
    (fun prev_group (gname, insts) group_exports ->
      pp_group_function ppf ~type_env ~names ~prev_group gname insts all_conns
        sorted inst_annots group_exports;
      if group_exports = [] then None else Some (gname, group_exports))
    None partitioned exports
  |> ignore

let topology_has_output tu topo = (resolve tu topo).non_rt <> []

let pp_topology_module_types tu ppf topo =
  let { env; non_rt; _ } = resolve tu topo in
  if non_rt <> [] then begin
    let module_break () = pf ppf "@," in
    pf ppf "@[<v>";
    pp_derived_module_types ppf env module_break non_rt;
    pf ppf "@]@."
  end

let pp_topology tu ppf (topo : Ast.def_topology) =
  let r = resolve tu topo in
  match param_clashes topo r with
  | d :: _ -> Fmt.invalid_arg "%a" Check.pp_diagnostic d
  | [] when r.non_rt = [] -> ()
  | [] ->
      pf ppf "@[<v>(* Generated by ofpp to-ml from topology %s *)"
        topo.name.data;
      pp_topology_body ppf r;
      pf ppf "@]@."

(* The OCaml type of an interface port value of FPP port type [port_def]:
   [t -> params -> return], or [t -> unit] when the port type is unknown. *)
let port_val_type ~type_env = function
  | None -> "t -> unit"
  | Some (_, (port_def : Ast.def_port)) ->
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

(* Emit the module type for a component based on its typed ports. When the
   component has typed input ports beyond [connect]/[start], emit
   [sig type t val x : t -> T ... end]; otherwise emit [sig end]. *)
let pp_mli_derived_sig r ppf (d : Topology.instance_def) =
  let ports = interface_ports r.env d in
  let method_name = method_name d.comp in
  let has_type_t = method_name <> "start" in
  match ports with
  | [] -> pf ppf "sig end"
  | _ ->
      pf ppf "sig";
      if has_type_t then pf ppf "@,  type t";
      List.iter
        (fun (name, port_def, ocaml_ty) ->
          let ty =
            match ocaml_ty with
            | Some ty -> ty
            | None -> port_val_type ~type_env:r.type_env port_def
          in
          pf ppf "@,  val %s : %s" name ty)
        ports;
      pf ppf "@,end"

(* The return type of a connect/start call. [start] returns [unit]; [connect]
   returns the module's [t]. *)
let mli_return_type inst_name (comp : Ast.def_component) =
  let method_name = method_name comp in
  if method_name = "start" then "unit" else module_name inst_name ^ ".t"

(* Emit module declarations for non-runtime instances. *)
let pp_mli_module_decls ppf r module_break =
  List.iter
    (fun i ->
      let mod_name = module_name i.name in
      let sig_path = import_sig_path i.def in
      let has_sig_module_type =
        sig_path <> None && interface_ports r.env i.def <> []
      in
      let targets = target_instances i.name i.def.comp r.connections r.sorted in
      let comp_path = i.def.comp_name in
      let has_qualified_leaf =
        targets = [] && String.contains comp_path '.' && comp_path <> mod_name
      in
      if not (targets <> [] || has_qualified_leaf) then ()
      else
        match (sig_path, targets) with
        | Some _, _ when has_sig_module_type ->
            module_break ();
            pf ppf "module %s : %s" mod_name mod_name
        | Some sp, _ ->
            module_break ();
            pf ppf "module %s : %s" mod_name sp
        | None, [] ->
            module_break ();
            pf ppf "module %s = %s" mod_name comp_path
        | None, _ ->
            module_break ();
            pf ppf "module %s : %a" mod_name (pp_mli_derived_sig r) i.def)
    r.non_rt

let export_return_type non_rt name =
  match List.find_opt (fun i -> i.name = name) non_rt with
  | Some i -> mli_return_type name i.def.comp
  | None -> module_name name ^ ".t"

(* The return type of a group binding. *)
let group_return_type non_rt insts group_exports =
  let last_inst_name =
    match List.rev insts with i :: _ -> i.name | [] -> ""
  in
  match group_exports with
  | ([] | [ _ ])
    when group_exports = [] || List.hd group_exports = last_inst_name -> (
      match List.rev insts with
      | i :: _ -> mli_return_type i.name i.def.comp
      | [] -> "unit")
  | _ ->
      let types = List.map (export_return_type non_rt) group_exports in
      "(" ^ String.concat " * " types ^ ")"

(* Emit [val] declarations for lazy group bindings. *)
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

let pp_topology_mli tu ppf (topo : Ast.def_topology) =
  let r = resolve tu topo in
  if r.non_rt = [] then ()
  else begin
    pf ppf "@[<v>(** Generated by ofpp to-ml from topology %s. *)"
      topo.name.data;
    let module_break = module_breaker ppf in
    pp_derived_module_types ppf r.env module_break r.non_rt;
    pp_mli_module_decls ppf r module_break;
    pp_mli_val_decls ppf r.non_rt r.groups r.connections;
    pf ppf "@]@."
  end

let topology_active_instance_names tu topo =
  let { groups; connections; non_rt; _ } = resolve tu topo in
  let partitioned = partition_instances_by_group non_rt groups connections in
  List.map (fun (gname, _) -> (gname, gname)) partitioned
