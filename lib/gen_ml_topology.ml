open Gen_ml_names

let pf = Fmt.pf

type instance = {
  name : string;
      (** Its OCaml name: its own name, or its full name with [_] between its
          parts where another instance has an own name spelt the same. *)
  full : string;  (** Its full name. *)
  def : Topology.instance_def;
}
(* An instance of the expanded topology. *)

(* The module and the variable of the instance of OCaml name [name]. *)
let module_name name = constructor_name name
let var_name name = sanitize_ident name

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

(* The OCaml code of the override [instance i(p = e)] of a parameter [p] of
   the type [tn]. {!Topology} gives [e] as the literal of its value when it has
   one, so that [e] has the same value in any scope [env], and leaves a name
   that names no FPP constant: the OCaml value that it stands for, as in
   [p = None]. A string of a named type that [type_env] maps to an OCaml [M.t]
   is the argument of [M.of_string_exn].

   @raise Invalid_argument when OCaml cannot write the value in [tn]. *)
let override_code ~type_env env (tn : Ast.type_name) (e : Ast.expr Ast.node) =
  match e.data with
  | Ident id -> id.data
  | _ -> (
      let v, _ = Check_tu_env.eval_expr ~scope:[] env e in
      match (literal tn v, tn, v) with
      | None, _, _ ->
          Fmt.invalid_arg "%a: OCaml cannot write the value %a in the type %a"
            Ast.pp_loc e.loc Print.pp_expr e.data Print.pp_type_name tn
      | Some code, Qual qi, String _ -> (
          match List.assoc_opt (Ast.string_of_qual_ident qi.data) type_env with
          | Some t when String.ends_with ~suffix:".t" t ->
              let m = String.sub t 0 (String.length t - 2) in
              Fmt.str "(%s.of_string_exn %s)" m code
          | _ -> code)
      | Some code, _, _ -> code)

(* The instances of the expanded topology [members], by the OCaml name that
   [ocaml] gives their full name, each with its parameter overrides
   [instance i(p = v)]. *)
let instance_annotations ~ocaml members =
  List.map
    (fun (full, (ci : Ast.spec_comp_instance)) -> (ocaml full, ci.params))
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

(* The ports of [comp], each with its pre-annotations, as the general ports
   that they stand for: a special port is a port like the others. *)
let ports (comp : Ast.def_component) =
  List.filter_map
    (fun ((pre, node, _) : Ast.component_member Ast.node Ast.annotated) ->
      match node.Ast.data with
      | Ast.Spec_port_instance p -> Some (pre, Topology.general p)
      | _ -> None)
    comp.members

(* The constructor port of [comp]: its first sync or async input port. *)
let constructor_port (comp : Ast.def_component) =
  List.find_map
    (fun (_, (p : Ast.port_instance_general)) ->
      if p.kind = Sync_input || p.kind = Async_input then Some p else None)
    (ports comp)

(* The name of the constructor of [comp]: its constructor port, or
   [connect]. *)
let method_name (comp : Ast.def_component) =
  match constructor_port comp with
  | Some p -> sanitize_ident p.name.data
  | None -> "connect"

(* Whether the constructor of [comp] returns a value that is not a promise: a
   sync input port is bound with [let], an async one, or none, with [let*]. *)
let is_sync_return_method (comp : Ast.def_component) =
  match constructor_port comp with
  | Some p -> p.kind = Sync_input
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

(* The labelled arguments that Runtime instances give [inst_name]: for each
   connection from a Runtime instance to [inst_name], the instance and its port,
   with whether the port is annotated [@ ocaml.optional]. *)
let runtime_labelled_args inst_name sorted connections =
  List.filter_map
    (fun (c : Topology.connection) ->
      if c.to_.instance <> inst_name then None
      else
        match List.find_opt (fun i -> i.name = c.from.instance) sorted with
        | Some i when is_runtime_component i.def.comp ->
            List.find_map
              (fun (pre, (p : Ast.port_instance_general)) ->
                if p.name.data = c.from.port then
                  Some (i, p.name, has_annotation "optional" pre)
                else None)
              (ports i.def.comp)
        | _ -> None)
    connections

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
  let ports = List.map snd (ports comp) in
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
let interface_port env method_name pre (p : Ast.port_instance_general) =
  if p.kind <> Sync_input then None
  else
    let fpp_name = sanitize_ident p.name.data in
    if fpp_name = method_name || fpp_name = "connect" then None
    else
      let ot = annotation "type" pre in
      if p.port <> None || ot <> None then
        let name = Option.value ~default:fpp_name (annotation "name" pre) in
        Some (name, Option.bind p.port (port_def env), ot)
      else None

(* The interface sync input ports of an instance, excluding [connect] and
   [start] (which are structural, not interface ports): those of the interfaces
   that its component imports, then its own. A port is an interface port if it
   has a typed port reference OR an [@ ocaml.type] annotation. [env] resolves
   the full names of the imported port types. *)
let interface_ports env (d : Topology.instance_def) =
  let method_name = method_name d.comp in
  let direct =
    List.filter_map
      (fun (pre, p) -> interface_port d.comp_env method_name pre p)
      (ports d.comp)
  in
  let imported =
    List.concat_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Spec_import_interface qi ->
            List.filter_map
              (fun (pre, (n : _ Ast.node), _) ->
                interface_port env method_name pre (Topology.general n.data))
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
  let port (p : Ast.port_instance_general) =
    Option.bind p.port (port_def d.comp_env)
  in
  match Option.bind (constructor_port d.comp) port with
  | Some (env, pd) when pd.params <> [] -> (env, pd.params)
  | _ -> (d.comp_env, [])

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
      (ports i.def.comp)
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
let setting_code ~type_env (d : Topology.instance_def) (p : Ast.spec_param) =
  function
  | Override v -> override_code ~type_env d.comp_env p.type_.data v
  | Code c -> c

(* The binding of a value whose OCaml name is [parts]. *)
let param_binding parts = sanitize_ident (String.concat "_" parts)

(* Emit the labelled arguments [args] that Runtime instances give a connect
   call: those that are not optional, each the value of the binding of its
   port, by [names]. The callee gives the optional ones their defaults. *)
let pp_runtime_labelled_args ppf ~names args =
  List.iter
    (fun (src, (id : Ast.ident Ast.node), optional) ->
      if not optional then
        pf ppf " ~%s:(%s ())" (sanitize_ident id.data)
          (param_binding (names src.name id.data)))
    args

(* The argument that a parameter of an instance gives its constructor: the
   code of its setting, none for an optional parameter with no setting, or else
   the value of the term that the generated code binds to it. *)
type arg = Set of setting | Omitted | Term

(* The parameters of the instance [inst], each with whether it is positional,
   whether it is optional and its argument. *)
let args inst_annots inst =
  List.mapi
    (fun i ((p : Ast.spec_param), positional, optional) ->
      let arg =
        match param_setting inst_annots inst.name inst.def i p with
        | Some s -> Set s
        | None when optional -> Omitted
        | None -> Term
      in
      (p, positional, optional, arg))
    (component_params inst.def.comp)

(* A value that the generated code binds at its top level: the term of the
   parameter [id] of the instance [inst], or the argument that the Runtime
   instance [inst] gives on its port [id]. *)
type binding = {
  inst : instance;
  id : Ast.ident Ast.node;
  param : Ast.spec_param option;  (** The parameter, for a term. *)
}

(* The values that the generated code binds for the instances [non_rt] of the
   topology of [sorted] and [connections]: the terms of their parameters, then
   the arguments that Runtime instances give them. *)
let bindings inst_annots sorted connections non_rt =
  List.concat_map
    (fun inst ->
      List.filter_map
        (fun ((p : Ast.spec_param), _, _, arg) ->
          match arg with
          | Term -> Some { inst; id = p.name; param = Some p }
          | Set _ | Omitted -> None)
        (args inst_annots inst))
    non_rt
  @ List.concat_map
      (fun inst ->
        List.filter_map
          (fun (src, id, optional) ->
            if optional then None else Some { inst = src; id; param = None })
          (runtime_labelled_args inst.name sorted connections))
      non_rt

(* The OCaml name of each value of [bound], by the OCaml name of its instance
   and its own name, as snake-case parts: its own name, or the name of its
   instance and its own name where another value of [bound] has a name that is
   spelt the same in OCaml. *)
let binding_names bound =
  let q inst_name name = inst_name ^ "." ^ name in
  let parts = name_parts (List.map (fun b -> q b.inst.name b.id.data) bound) in
  fun inst_name name -> List.map snake_of_camel (parts (q inst_name name))

(* The command-line flag of a parameter whose OCaml name is [parts]: its parts
   in kebab case, as a Mirage key is after its group. *)
let param_flag parts =
  String.map (fun c -> if c = '_' then '-' else c) (String.concat "_" parts)

(* Emit the arguments of the parameters of the instance [inst], labelled or
   positional. *)
let pp_component_params ppf ~type_env ~names has_any_arg positional_params
    inst_annots inst =
  List.iter
    (fun ((p : Ast.spec_param), positional, optional, arg) ->
      let code =
        match arg with
        | Set s -> Some (setting_code ~type_env inst.def p s)
        | Omitted -> None
        | Term ->
            Fmt.kstr Option.some "(%s ())"
              (param_binding (names inst.name p.name.data))
      in
      Option.iter
        (fun code ->
          has_any_arg := true;
          if positional then
            positional_params :=
              (fun () -> pf ppf " %s" code) :: !positional_params
          else
            pf ppf " %s%s:%s"
              (if optional then "?" else "~")
              (sanitize_ident p.name.data)
              code)
        code)
    (args inst_annots inst)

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
      let param_name = sanitize_ident base_name in
      let annot_name = snake_of_camel raw_name in
      match resolve_port_param_value inst_annots inst_name annot_name with
      | Some e ->
          has_any_arg := true;
          let code =
            override_code ~type_env (fst port_params) ep.type_.data e
          in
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
  let port_params = connect_port_params i.def in
  let config_ports = unconnected_input_ports i connections in
  (* The constructor port names the method, not a labeled argument. *)
  let config_ports =
    List.filter
      (fun (p : Ast.port_instance_general) ->
        sanitize_ident p.name.data <> method_name)
      config_ports
  in
  pf ppf "%s.%s" mod_name method_name;
  pp_runtime_labelled_args ppf ~names rt_args;
  let has_any_arg = ref (rt_args <> []) in
  let positional_params = ref [] in
  pp_component_params ppf ~type_env ~names has_any_arg positional_params
    inst_annots i;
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

(* Emit the registration of the term that the generated code binds to the
   parameter [p] of the instance [inst]: the Cmdliner term of the module of
   [inst] for an [external param], or else one that reads the flag of the OCaml
   name of [p], with the value of its default. *)
let pp_term ppf ~names inst (p : Ast.spec_param) =
  let param_name = sanitize_ident p.name.data in
  let parts = names inst.name p.name.data in
  pf ppf "let %s =" (param_binding parts);
  if p.external_ then
    let m =
      match Check_env.scope_of inst.def.comp_name with
      | "" -> module_name inst.name
      | prefix -> prefix
    in
    pf ppf " Mirage_runtime.register_arg @@@@ %s.%s" m param_name
  else
    let default =
      Option.map
        (fun e -> fst (Check_tu_env.eval_expr ~scope:[] inst.def.comp_env e))
        p.default
    in
    pf ppf "@,  let doc = Cmdliner.Arg.info ~doc:%S [%S] in" param_name
      (param_flag parts);
    let conv = cmdliner_conv p.type_.data in
    match
      (p.type_.data, default, Option.bind default (literal p.type_.data))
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
          \  Mirage_runtime.register_arg Cmdliner.Arg.(required & opt (some \
           %s) None doc)"
          conv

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

type topology = {
  topo : Ast.def_topology;
  env : Check_tu_env.tu_env;
  type_env : (string * string) list;
  inst_annots : (string * (Ast.ident Ast.node * Ast.expr Ast.node) list) list;
  groups : (string * Topology.connection list) list;
  connections : Topology.connection list;
  sorted : instance list;
  non_rt : instance list;
  names : string -> string -> string list;
      (** The OCaml name of each value that the generated code binds, by the
          OCaml name of its instance and its own name, across the topologies
          generated together. *)
}

(* The construction connections of [connections], those of the graphs that are
   not named [Dataflow], by graph, in the order of their first connection. The
   [Dataflow] graphs model runtime callbacks, not functor dependencies. *)
let construction_groups connections =
  let graph (c : Topology.connection) = sanitize_ident c.graph in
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

(* The full names of the instances of the expansion [t] and of the endpoints of
   its connections [conns]. *)
let full_names (t : Topology.t) conns =
  List.map fst (Topology.instance_names t.members)
  @ List.concat_map
      (fun (c : Topology.connection) -> [ c.from.instance; c.to_.instance ])
      conns

(* The topology [t], whose connections are [conns], to generate with the OCaml
   types [type_env] and the OCaml name [ocaml] of the full name of each
   instance, if it generates code: the values that it binds, and the topology
   with the OCaml names [names] of these values: its construction connections,
   its instances in dependency order, and those whose component is not
   [Runtime]. *)
let topology ~type_env ~ocaml ((t : Topology.t), conns) =
  let ctx = Topology.ctx t.env in
  let instances =
    List.filter_map
      (fun (full, _) ->
        match Topology.instance_def ctx full with
        | Ok def -> Some { name = ocaml full; full; def }
        | Error _ -> None)
      (Topology.instance_names t.members)
  in
  let endpoint (e : Topology.endpoint) =
    { e with instance = ocaml e.instance }
  in
  let groups =
    construction_groups
      (List.map
         (fun (c : Topology.connection) ->
           { c with from = endpoint c.from; to_ = endpoint c.to_ })
         conns)
  in
  let connections = List.concat_map snd groups in
  let sorted = topo_sort_instances instances connections in
  let inst_annots = instance_annotations ~ocaml t.members in
  match filter_non_runtime sorted with
  | [] -> None
  | non_rt ->
      Some
        ( bindings inst_annots sorted connections non_rt,
          fun ~names ->
            {
              topo = t.topo;
              env = t.env;
              type_env;
              inst_annots;
              groups;
              connections;
              sorted;
              non_rt;
              names;
            } )

type t = {
  topologies : topology list;
  bound : binding list;  (** The values that they bind, once each. *)
  names : string -> string -> string list;  (** Their OCaml names. *)
}

(* The members of [xs] whose [key] is not that of one before them. *)
let first_of ~key xs =
  let seen = Hashtbl.create 16 in
  List.filter
    (fun x ->
      let k = key x in
      if Hashtbl.mem seen k then false
      else (
        Hashtbl.add seen k ();
        true))
    xs

let v tu defs =
  let type_env = build_type_env tu in
  let expanded =
    List.filter_map
      (fun d ->
        Option.map
          (fun t -> (t, Topology.connections t))
          (Topology.of_definition tu d))
      defs
  in
  let parts =
    name_parts
      (first_of ~key:Fun.id
         (List.concat_map (fun (t, conns) -> full_names t conns) expanded))
  in
  let ocaml full = String.concat "_" (parts full) in
  let topologies = List.filter_map (topology ~type_env ~ocaml) expanded in
  let bound =
    first_of
      ~key:(fun b -> (b.inst.full, b.id.data))
      (List.concat_map fst topologies)
  in
  let names = binding_names bound in
  {
    topologies = List.map (fun (_, make) -> make ~names) topologies;
    bound;
    names;
  }

let topologies t = t.topologies
let name r = r.topo.name.data

(* The instances of the topologies of [t] whose variables are spelt as one
   before them, then the values that they bind whose bindings are spelt as one
   before them, or as an instance or a group binding of a topology of [t]. The
   bindings are at the top level of the generated module. *)
let errors t =
  let instances =
    first_of
      ~key:(fun i -> i.full)
      (List.concat_map (fun r -> r.non_rt) t.topologies)
  in
  let groups r =
    List.map fst (partition_instances_by_group r.non_rt r.groups r.connections)
  in
  let what b =
    match b.param with
    | Some _ -> Fmt.str "parameter '%s.%s'" b.inst.full b.id.data
    | None -> Fmt.str "runtime argument '%s.%s'" b.inst.full b.id.data
  in
  clashes ~scope:[] "name"
    (List.map
       (fun i ->
         (Fmt.str "instance '%s'" i.full, i.def.inst.name, var_name i.name))
       instances)
  @ clashes ~scope:[]
      ~taken:
        (List.concat_map groups t.topologies
        @ List.map (fun i -> var_name i.name) instances)
      "name"
      (List.map
         (fun b ->
           (what b, b.id, param_binding (t.names b.inst.name b.id.data)))
         t.bound)

let pp_parameters ppf t =
  match errors t with
  | d :: _ -> Fmt.invalid_arg "%a" Check.pp_diagnostic d
  | [] ->
      let terms =
        List.filter_map
          (fun b -> Option.map (fun p -> (b.inst, p)) b.param)
          t.bound
      in
      let pp_term ppf (inst, p) = pp_term ppf ~names:t.names inst p in
      if terms <> [] then pf ppf "@[<v>%a@]@." Fmt.(list ~sep:cut pp_term) terms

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
    names;
    _;
  } =
    r
  in
  let module_break = module_breaker ppf in
  pp_module_aliases ppf all_conns module_break non_rt;
  pp_functor_applications ppf all_conns module_break non_rt;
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

let pp_topology_module_types ppf r =
  let module_break () = pf ppf "@," in
  pf ppf "@[<v>";
  pp_derived_module_types ppf r.env module_break r.non_rt;
  pf ppf "@]@."

let pp_topology ppf r =
  pf ppf "@[<v>(* Generated by ofpp to-ml from topology %s *)" (name r);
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

let pp_topology_mli ppf r =
  pf ppf "@[<v>(** Generated by ofpp to-ml from topology %s. *)" (name r);
  let module_break = module_breaker ppf in
  pp_derived_module_types ppf r.env module_break r.non_rt;
  pp_mli_module_decls ppf r module_break;
  pp_mli_val_decls ppf r.non_rt r.groups r.connections;
  pf ppf "@]@."

let topology_active_instance_names r =
  let partitioned =
    partition_instances_by_group r.non_rt r.groups r.connections
  in
  List.map (fun (gname, _) -> (gname, gname)) partitioned
