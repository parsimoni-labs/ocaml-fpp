open Gen_ml_names

let pf = Fmt.pf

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

(* A component named [Runtime] (possibly nested in a module, e.g.
   [Stacks.Runtime]) is a runtime config provider. Its output ports model
   labeled keyword arguments injected into the [connect] call of target
   instances. Runtime instances produce no module alias, no functor
   application, and no lazy binding. *)
let is_runtime_component (comp : Ast.def_component) = comp.name.data = "Runtime"

(* The port definition [qi] in [env], with its scope. *)
let port_def env (qi : Ast.qual_ident Ast.node) =
  match Check_tu_env.find `Port env qi.data with
  | Some (env, { def = Port_def p; _ }) -> Some (env, p)
  | _ -> None

(* The struct definition [qi] in [env]. *)
let struct_def env (qi : Ast.qual_ident Ast.node) =
  match Check_tu_env.type_definition env qi.data with
  | Some (_, Struct_def s) -> Some s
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

(* The OCaml type of an operation of FPP port type [port_def]:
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

type formal = {
  fpp_name : string;
  type_ : Ast.type_name Ast.node;
  labeled : bool;
}
(* A parameter of a constructor port: a parameter of its port type, or a field
   of a struct parameter. *)

(* The formals of the port parameters [params], defined in [env]: a struct
   parameter gives a labeled formal per field, and another parameter is
   labeled unless its name starts with [_]. *)
let formals env (params : Ast.formal_param_list) =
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
      | None ->
          let name = fp.name.data in
          let positional = String.length name > 0 && name.[0] = '_' in
          [ { fpp_name = name; type_ = fp.type_; labeled = not positional } ])
    params

(* The role of a port of a component:

   - the constructor port, its first sync or async input port of its own, with
     the formals of its port type, defined in [env];
   - an output port of a component that is not [Runtime], a dependency, only
     of the functor when its name starts with [_];
   - an output port of a [Runtime] component, an argument that its
     connections give, left out when it is annotated [@ ocaml.optional];
   - a sync input port of a port type, or annotated [@ ocaml.type], that is
     not named after the constructor or [connect], an operation of the
     module: its value [val_], annotated [@ ocaml.name] or named after the
     port, and its type [type_], annotated [@ ocaml.type] or that of its port
     type;
   - another port, a marker. *)
type role =
  | Constructor of { env : Check_tu_env.tu_env; formals : formal list }
  | Dependency of { functor_only : bool }
  | Runtime_arg of { optional : bool }
  | Operation of { val_ : string; type_ : string }
  | Marker

(* The ports of the component of [d], each with its role and the general port
   that it stands for, and the name of the constructor of [d]: its
   constructor port, or [connect], and whether the constructor returns a
   value that is not a promise: a sync input port is bound with [let], an
   async one, or none, with [let*]. *)
let roles ~type_env (d : Topology.instance_def) =
  let ports =
    List.map
      (fun (p : Topology.port) -> (p, Topology.general p.spec))
      (Topology.ports d.comp_env d.comp)
  in
  let runtime = is_runtime_component d.comp in
  let constructor =
    if runtime then None
    else
      List.find_opt
        (fun ((p : Topology.port), (g : Ast.port_instance_general)) ->
          p.import = None && (g.kind = Sync_input || g.kind = Async_input))
        ports
  in
  let method_, sync =
    match constructor with
    | Some (_, g) -> (value [ g.name.data ], g.kind = Sync_input)
    | None -> ("connect", false)
  in
  let role ((p : Topology.port), (g : Ast.port_instance_general)) =
    let name = value [ g.name.data ] in
    let ocaml_type = annotation "type" p.pre in
    match (constructor, g.kind) with
    | Some (c, _), _ when c == p -> (
        match Option.bind g.port (port_def p.env) with
        | Some (env, pd) -> Constructor { env; formals = formals env pd.params }
        | None -> Constructor { env = p.env; formals = [] })
    | _ when p.import <> None && g.kind = Output -> Marker
    | _, Output when runtime ->
        Runtime_arg { optional = has_annotation "optional" p.pre }
    | _, Output ->
        let n = g.name.data in
        Dependency { functor_only = String.length n > 0 && n.[0] = '_' }
    | _, Sync_input
      when name <> method_ && name <> "connect"
           && (g.port <> None || ocaml_type <> None) ->
        let val_ = Option.value ~default:name (annotation "name" p.pre) in
        let type_ =
          match ocaml_type with
          | Some ty -> ty
          | None ->
              port_val_type ~type_env (Option.bind g.port (port_def p.env))
        in
        Operation { val_; type_ }
    | _ -> Marker
  in
  (List.map (fun ((p, g) as port) -> (p, g, role port)) ports, method_, sync)

type dep = { target : string; functor_only : bool }
(* A dependency of an instance on the instance of full name [target]. *)

type instance = {
  name : string;
      (** Its OCaml name: its own name, or its full name with [_] between its
          parts where another instance has an own name spelt the same. *)
  full : string;  (** Its full name. *)
  module_ : string;  (** Its OCaml module. *)
  var : string;  (** Its OCaml variable. *)
  def : Topology.instance_def;
  runtime : bool;  (** Whether its component is [Runtime]. *)
  constructor : string;  (** The name of its constructor. *)
  sync : bool;  (** Whether its constructor returns no promise. *)
  formals : Check_tu_env.tu_env * formal list;
      (** The formals of its constructor port, with their scope. *)
  operations : (string * string) list;
      (** Its operations: those of the interfaces that its component imports,
          then its own. *)
  dependency_ports : (string * bool) list;
      (** Its dependency ports, with whether they are only of the functor. *)
  runtime_ports : (Ast.ident Ast.node * bool) list;
      (** For a [Runtime] instance, the ports that give arguments, with whether
          they are optional. *)
  overrides : (Ast.ident Ast.node * Ast.expr Ast.node) list;
      (** Its overrides [instance i(p = v)], by the FPP name of [p]. *)
  deps : dep list;
      (** The instances that it depends on, none of them [Runtime]: the targets
          of the connections of its dependency ports, in the order of its ports
          and of the connections, once each, only of the functor when each
          connection to the target is. *)
  runtime_args : (instance * Ast.ident Ast.node * bool) list;
      (** The arguments that [Runtime] instances give it: the instance and its
          port of each connection to it, with whether it is optional. *)
}
(* An instance of the expanded topology. *)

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

(* The instance of full name [full], defined by [def], with the OCaml name
   [parts] of [full] and the overrides [overrides], before its dependencies and
   arguments are known: {!connect} gives them. *)
let instance ~type_env ~parts ~overrides full def =
  let roles, constructor, sync = roles ~type_env def in
  let parts = parts full in
  let operations which =
    List.filter_map
      (fun ((p : Topology.port), _, role) ->
        match role with
        | Operation { val_; type_ } when which p -> Some (val_, type_)
        | _ -> None)
      roles
  in
  {
    name = String.concat "_" parts;
    full;
    module_ = module_ parts;
    var = value parts;
    def;
    runtime = is_runtime_component def.comp;
    constructor;
    sync;
    formals =
      Option.value ~default:(def.comp_env, [])
        (List.find_map
           (fun (_, _, role) ->
             match role with
             | Constructor { env; formals } -> Some (env, formals)
             | _ -> None)
           roles);
    operations =
      operations (fun p -> p.import <> None)
      @ operations (fun p -> p.import = None);
    runtime_ports =
      List.filter_map
        (fun (_, (g : Ast.port_instance_general), role) ->
          match role with
          | Runtime_arg { optional } -> Some (g.name, optional)
          | _ -> None)
        roles;
    overrides;
    dependency_ports =
      List.filter_map
        (fun (_, (g : Ast.port_instance_general), role) ->
          match role with
          | Dependency { functor_only } -> Some (g.name.data, functor_only)
          | _ -> None)
        roles;
    deps = [];
    runtime_args = [];
  }

(* [i] with its dependencies and the arguments that [Runtime] instances give
   it, from the construction connections [connections] between [instances]. *)
let connect instances connections i =
  let find full = List.find_opt (fun j -> j.full = full) instances in
  let targets =
    List.concat_map
      (fun (port, functor_only) ->
        List.filter_map
          (fun (c : Topology.connection) ->
            if c.from.instance = i.full && c.from.port = port then
              match find c.to_.instance with
              | Some t when not t.runtime ->
                  Some { target = t.full; functor_only }
              | _ -> None
            else None)
          connections)
      i.dependency_ports
  in
  let deps =
    List.map
      (fun d ->
        {
          d with
          functor_only =
            List.for_all
              (fun e -> e.target <> d.target || e.functor_only)
              targets;
        })
      (first_of ~key:(fun d -> d.target) targets)
  in
  let runtime_args =
    List.filter_map
      (fun (c : Topology.connection) ->
        if c.to_.instance <> i.full then None
        else
          match find c.from.instance with
          | Some r when r.runtime ->
              List.find_map
                (fun ((id : Ast.ident Ast.node), optional) ->
                  if id.data = c.from.port then Some (r, id, optional) else None)
                r.runtime_ports
          | _ -> None)
      connections
  in
  { i with deps; runtime_args }

(* The instances that [i] depends on, among [instances], only those whose
   value it takes with [~values]. *)
let targets ?(values = false) instances i =
  List.filter_map
    (fun d ->
      if values && d.functor_only then None
      else List.find_opt (fun j -> j.full = d.target) instances)
    i.deps

(* Topologically sort instances: instances with no dependencies first, then
   those that depend only on already-placed instances. Falls back to input
   order when no strict ordering is possible. *)
let topo_sort_instances instances =
  let placed = ref [] in
  let remaining = ref instances in
  let changed = ref true in
  while !changed do
    changed := false;
    let new_remaining = ref [] in
    List.iter
      (fun entry ->
        let all_placed =
          List.for_all
            (fun d -> List.exists (fun i -> i.full = d.target) !placed)
            entry.deps
        in
        if all_placed then (
          placed := !placed @ [ entry ];
          changed := true)
        else new_remaining := !new_remaining @ [ entry ])
      !remaining;
    remaining := !new_remaining
  done;
  !placed @ !remaining

(* Assign each instance to its earliest connection group, or to a synthetic
   group named after its constructor if it appears in no group. *)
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
                  c.from.instance = i.full || c.to_.instance = i.full)
                conns
            in
            if appears then Some gname else None)
          groups
      in
      match earliest with
      | Some g -> Hashtbl.replace assigned i.full g
      | None -> Hashtbl.replace assigned i.full i.constructor)
    non_rt;
  assigned

(* The groups in order: the declared ones, then the synthetic ones. *)
let compute_group_order non_rt groups assigned =
  let declared = List.map fst groups in
  let synthetic =
    List.filter_map
      (fun i ->
        let g = Hashtbl.find assigned i.full in
        if List.mem g declared then None else Some g)
      non_rt
  in
  first_of ~key:Fun.id (declared @ synthetic)

(* Pull backward cross-group dependencies into the earlier group. If an
   instance depends on one in a later group, the dependency moves forward. *)
let pull_backward_deps non_rt assigned group_order =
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
        let my_group = Hashtbl.find assigned i.full in
        let my_idx = group_index my_group in
        List.iter
          (fun d ->
            match Hashtbl.find_opt assigned d.target with
            | Some dep_group ->
                let dep_idx = group_index dep_group in
                if dep_idx > my_idx then (
                  Hashtbl.replace assigned d.target my_group;
                  changed := true)
            | None -> ())
          i.deps)
      non_rt
  done

let partition_instances_by_group non_rt groups =
  let assigned = assign_instances_to_groups non_rt groups in
  let group_order = compute_group_order non_rt groups assigned in
  pull_backward_deps non_rt assigned group_order;
  List.filter_map
    (fun gname ->
      let insts =
        List.filter (fun i -> Hashtbl.find assigned i.full = gname) non_rt
      in
      if insts <> [] then Some (gname, insts) else None)
    group_order

(* For each group, compute which values it must return: those that later
   groups take as arguments. This includes both instances produced by this
   group and pass-through values received from earlier groups that later
   groups still need. *)
let cross_group_exports partitioned =
  let n = List.length partitioned in
  let all_up_to =
    Array.init n (fun i ->
        List.concat_map
          (fun (_, insts) -> insts)
          (List.filteri (fun j _ -> j <= i) partitioned))
  in
  List.mapi
    (fun i (_gname, _insts) ->
      if i = n - 1 then []
      else
        let later_deps =
          List.concat_map
            (fun (_, later_insts) ->
              List.concat_map (fun i -> i.deps) later_insts)
            (List.filteri (fun j _ -> j > i) partitioned)
        in
        List.filter
          (fun i ->
            List.exists
              (fun d -> d.target = i.full && not d.functor_only)
              later_deps)
          all_up_to.(i))
    partitioned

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

(* The override of the parameter or formal named [name] of [i]. *)
let override i name =
  List.find_map
    (fun ((id : Ast.ident Ast.node), e) ->
      if id.data = name then Some e else None)
    (List.rev i.overrides)

(* The setting of a parameter of an instance: its override
   [instance i(p = v)], or the code of an init phase. *)
type setting = Override of Ast.expr Ast.node | Code of string

(* The setting of the parameter [p], at index [idx], of the instance [i]: its
   override, or else the code of the init phase [idx], or else [None], for a
   Cmdliner term with the default of [p]. *)
let param_setting i idx (p : Ast.spec_param) =
  match override i p.name.data with
  | Some v -> Some (Override v)
  | None ->
      let init_overrides = init_spec_overrides i.def in
      Option.map (fun c -> Code c) (Hashtbl.find_opt init_overrides idx)

(* The OCaml code of the setting of the parameter [p] of the instance [d]. *)
let setting_code ~type_env (d : Topology.instance_def) (p : Ast.spec_param) =
  function
  | Override v -> override_code ~type_env d.comp_env p.type_.data v
  | Code c -> c

(* Emit the labelled arguments [args] that Runtime instances give a connect
   call: those that are not optional, each the value of the binding of its
   port, by [names]. The callee gives the optional ones their defaults. *)
let pp_runtime_labelled_args ppf ~names args =
  List.iter
    (fun (src, (id : Ast.ident Ast.node), optional) ->
      if not optional then
        pf ppf " ~%s:(%s ())" (value [ id.data ])
          (value (names src.name id.data)))
    args

(* The argument that a parameter of an instance gives its constructor: the
   code of its setting, none for an optional parameter with no setting, or else
   the value of the term that the generated code binds to it. *)
type arg = Set of setting | Omitted | Term

(* The parameters of the instance [inst], each with whether it is positional,
   whether it is optional and its argument. *)
let args inst =
  List.mapi
    (fun i ((p : Ast.spec_param), positional, optional) ->
      let arg =
        match param_setting inst i p with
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

(* The values that the generated code binds for the instances [non_rt]: the
   terms of their parameters, then the arguments that Runtime instances give
   them. *)
let bindings non_rt =
  List.concat_map
    (fun inst ->
      List.filter_map
        (fun ((p : Ast.spec_param), _, _, arg) ->
          match arg with
          | Term -> Some { inst; id = p.name; param = Some p }
          | Set _ | Omitted -> None)
        (args inst))
    non_rt
  @ List.concat_map
      (fun inst ->
        List.filter_map
          (fun (src, id, optional) ->
            if optional then None else Some { inst = src; id; param = None })
          inst.runtime_args)
      non_rt

(* The OCaml name of each value of [bound], by the OCaml name of its instance
   and its own name, as parts: its own name, or the name of its instance and
   its own name where another value of [bound] has a name that is spelt the
   same in OCaml. *)
let binding_names bound =
  let q inst_name name = inst_name ^ "." ^ name in
  let parts = name_parts (List.map (fun b -> q b.inst.name b.id.data) bound) in
  fun inst_name name -> parts (q inst_name name)

(* Emit the arguments of the parameters of the instance [inst], labelled or
   positional. *)
let pp_component_params ppf ~type_env ~names has_any_arg positional_params inst
    =
  List.iter
    (fun ((p : Ast.spec_param), positional, optional, arg) ->
      let code =
        match arg with
        | Set s -> Some (setting_code ~type_env inst.def p s)
        | Omitted -> None
        | Term ->
            Fmt.kstr Option.some "(%s ())" (value (names inst.name p.name.data))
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
              (value [ p.name.data ]) code)
        code)
    (args inst)

(* Emit the overridden formals of the constructor port of [inst]. *)
let pp_port_params ppf ~type_env has_any_arg inst =
  let env, formals = inst.formals in
  List.iter
    (fun (ep : formal) ->
      let raw_name = ep.fpp_name in
      let base_name =
        if (not ep.labeled) && String.length raw_name > 0 && raw_name.[0] = '_'
        then String.sub raw_name 1 (String.length raw_name - 1)
        else raw_name
      in
      let param_name = value [ base_name ] in
      match override inst raw_name with
      | Some e ->
          has_any_arg := true;
          let code = override_code ~type_env env ep.type_.data e in
          if ep.labeled then pf ppf " ~%s:%s" param_name code
          else pf ppf " %s" code
      | None -> ())
    formals

(* Emit the connect expression [Mod.method args] of an instance, without the
   [let*] and the [in] that its caller adds. *)
let pp_instance_expr ppf ~type_env ~names ~instances i =
  pf ppf "%s.%s" i.module_ i.constructor;
  pp_runtime_labelled_args ppf ~names i.runtime_args;
  let has_any_arg = ref (i.runtime_args <> []) in
  let positional_params = ref [] in
  pp_component_params ppf ~type_env ~names has_any_arg positional_params i;
  pp_port_params ppf ~type_env has_any_arg i;
  List.iter
    (fun target_inst ->
      has_any_arg := true;
      pf ppf " %s" target_inst.var)
    (targets ~values:true instances i);
  List.iter (fun f -> f ()) (List.rev !positional_params);
  if not !has_any_arg then pf ppf " ()"

(* The instance names that later instances or the exports refer to. *)
let group_used_vars exports insts =
  let tbl = Hashtbl.create 8 in
  List.iter (fun e -> Hashtbl.replace tbl e.full ()) exports;
  List.iter
    (fun i ->
      List.iter
        (fun d -> if not d.functor_only then Hashtbl.replace tbl d.target ())
        i.deps)
    insts;
  tbl

(* Emit the let* chain for instances in a multi-instance group. *)
let pp_group_let_chain ppf ~type_env ~names ~instances n need_tuple_return
    used_vars insts exports =
  List.iteri
    (fun k i ->
      let is_last = k = n - 1 in
      let var = if Hashtbl.mem used_vars i.full then i.var else unused i.var in
      if is_last && not need_tuple_return then (
        pf ppf "@,  ";
        if i.sync then pf ppf "Lwt.return (";
        pp_instance_expr ppf ~type_env ~names ~instances i;
        if i.sync then pf ppf ")")
      else if i.sync then (
        pf ppf "@,  let %s = " var;
        pp_instance_expr ppf ~type_env ~names ~instances i;
        pf ppf " in")
      else (
        pf ppf "@,  let* %s = " var;
        pp_instance_expr ppf ~type_env ~names ~instances i;
        pf ppf " in"))
    insts;
  if need_tuple_return then
    pf ppf "@,  Lwt.return (%s)"
      (String.concat ", " (List.map (fun i -> i.var) exports))

(* Emit a lazy group binding. [prev_group] is the name and exports of the
   previous group (if any). [exports] lists instance names this group must
   return for later groups. Each group is a [lazy] value that memoises its
   result, so forcing it multiple times is safe. *)
let pp_group_function ppf ~type_env ~names ~instances ~prev_group group_name
    insts exports =
  let n = List.length insts in
  let has_cross_deps = prev_group <> None in
  let needs_lwt_syntax = n > 1 || has_cross_deps in
  let last_inst_name =
    match List.rev insts with i :: _ -> i.full | [] -> ""
  in
  let need_tuple_return =
    match exports with
    | [] -> false
    | [ single ] -> single.full <> last_inst_name
    | _ -> true
  in
  if not needs_lwt_syntax then
    match insts with
    | [ i ] ->
        pf ppf "@,@,let %s = lazy (" group_name;
        if i.sync then pf ppf "Lwt.return (";
        pp_instance_expr ppf ~type_env ~names ~instances i;
        if i.sync then pf ppf ")";
        pf ppf ")"
    | _ -> ()
  else (
    pf ppf "@,@,let %s = lazy (" group_name;
    (match prev_group with
    | None -> ()
    | Some (prev_name, prev_exports) -> (
        match prev_exports with
        | [ name ] -> pf ppf "@,  let* %s = Lazy.force %s in" name.var prev_name
        | _ ->
            let vars = List.map (fun i -> i.var) prev_exports in
            pf ppf "@,  let* (%s) = Lazy.force %s in" (String.concat ", " vars)
              prev_name));
    let used_vars = group_used_vars exports insts in
    pp_group_let_chain ppf ~type_env ~names ~instances n need_tuple_return
      used_vars insts exports;
    pf ppf ")")

(* Emit the registration of the term that the generated code binds to the
   parameter [p] of the instance [inst]: the Cmdliner term of the module of
   [inst] for an [external param], or else one that reads the flag of the OCaml
   name of [p], with the value of its default. *)
let pp_term ppf ~names inst (p : Ast.spec_param) =
  let param_name = value [ p.name.data ] in
  let parts = names inst.name p.name.data in
  pf ppf "let %s =" (value parts);
  if p.external_ then
    let m =
      match Check_env.scope_of inst.def.comp_name with
      | "" -> inst.module_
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
      (flag parts);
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

let pp_module_aliases ppf module_break non_rt =
  List.iter
    (fun i ->
      if i.deps = [] then
        let mod_name = i.module_ in
        let comp_name = i.def.comp_name in
        if String.contains comp_name '.' && comp_name <> mod_name then (
          module_break ();
          pf ppf "module %s = %s" mod_name comp_name))
    non_rt

(* The functor path of a non-leaf instance: the full name of its component when
   it is in a module, [Instance_name.Make] otherwise. *)
let functor_path i =
  let comp_name = i.def.comp_name in
  if String.contains comp_name '.' then comp_name else i.module_ ^ ".Make"

let pp_functor_applications ppf module_break non_rt =
  List.iter
    (fun i ->
      if i.deps <> [] then (
        module_break ();
        pf ppf "module %s = %s" i.module_ (functor_path i);
        List.iter (fun t -> pf ppf "(%s)" t.module_) (targets non_rt i)))
    non_rt

(* Emit [module type X = Sig.Path] for components with interface ports and an
   [import] declaration. The import path is used directly as the OCaml module
   type path. *)
let pp_derived_module_types ppf module_break non_rt =
  List.iter
    (fun i ->
      match import_sig_path i.def with
      | None -> ()
      | Some sig_path ->
          if i.operations = [] then ()
          else begin
            module_break ();
            pf ppf "module type %s = %s" i.module_ sig_path
          end)
    non_rt

type topology = {
  topo : Ast.def_topology;
  type_env : (string * string) list;
  groups : (string * Topology.connection list) list;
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
  let graph (c : Topology.connection) = value [ c.graph ] in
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
   types [type_env] and the OCaml name [parts] of the full name of each
   instance, if it generates code: the values that it binds, and the topology
   with the OCaml names [names] of these values: its construction connections
   and the instances whose component is not [Runtime], in dependency order. *)
let topology ~ctx ~type_env ~parts ((t : Topology.t), conns) =
  let instances =
    List.filter_map
      (fun (full, (ci : Ast.spec_comp_instance)) ->
        match Topology.instance_def ctx full with
        | Ok def ->
            Some (instance ~type_env ~parts ~overrides:ci.params full def)
        | Error _ -> None)
      (Topology.instance_names t.members)
  in
  let groups = construction_groups conns in
  let connections = List.concat_map snd groups in
  let instances = List.map (connect instances connections) instances in
  match
    topo_sort_instances (List.filter (fun i -> not i.runtime) instances)
  with
  | [] -> None
  | non_rt ->
      Some
        ( bindings non_rt,
          fun ~names -> { topo = t.topo; type_env; groups; non_rt; names } )

type t = {
  topologies : topology list;
  bound : binding list;  (** The values that they bind, once each. *)
  names : string -> string -> string list;  (** Their OCaml names. *)
}

let v tu defs =
  let type_env = build_type_env tu in
  let ctx = Topology.of_translation_unit tu in
  let all = Topology.expand_all tu in
  let expanded =
    List.filter_map
      (fun d ->
        Option.map (fun t -> (t, Topology.connections t)) (Topology.find all d))
      defs
  in
  let parts =
    name_parts
      (first_of ~key:Fun.id
         (List.concat_map (fun (t, conns) -> full_names t conns) expanded))
  in
  let topologies = List.filter_map (topology ~ctx ~type_env ~parts) expanded in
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
    List.map fst (partition_instances_by_group r.non_rt r.groups)
  in
  let what b =
    match b.param with
    | Some _ -> Fmt.str "parameter '%s.%s'" b.inst.full b.id.data
    | None -> Fmt.str "runtime argument '%s.%s'" b.inst.full b.id.data
  in
  clashes ~scope:[] "name"
    (List.map
       (fun i -> (Fmt.str "instance '%s'" i.full, i.def.inst.name, i.var))
       instances)
  @ clashes ~scope:[]
      ~taken:
        (List.concat_map groups t.topologies
        @ List.map (fun i -> i.var) instances)
      "name"
      (List.map
         (fun b -> (what b, b.id, value (t.names b.inst.name b.id.data)))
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
  let { type_env; groups; non_rt; names; _ } = r in
  let instances = non_rt in
  let module_break = module_breaker ppf in
  pp_module_aliases ppf module_break non_rt;
  pp_functor_applications ppf module_break non_rt;
  let partitioned = partition_instances_by_group non_rt groups in
  let exports = cross_group_exports partitioned in
  let _, any_needs_lwt =
    List.fold_left2
      (fun (has_prev_exports, acc) (_, insts) group_exports ->
        (group_exports <> [], acc || List.length insts > 1 || has_prev_exports))
      (false, false) partitioned exports
  in
  if any_needs_lwt then pf ppf "@,@,open Lwt.Syntax";
  List.fold_left2
    (fun prev_group (gname, insts) group_exports ->
      pp_group_function ppf ~type_env ~names ~instances ~prev_group gname insts
        group_exports;
      if group_exports = [] then None else Some (gname, group_exports))
    None partitioned exports
  |> ignore

let pp_topology_module_types ppf r =
  let module_break () = pf ppf "@," in
  pf ppf "@[<v>";
  pp_derived_module_types ppf module_break r.non_rt;
  pf ppf "@]@."

let pp_topology ppf r =
  pf ppf "@[<v>(* Generated by ofpp to-ml from topology %s *)" (name r);
  pp_topology_body ppf r;
  pf ppf "@]@."

(* Emit the module type for a component based on its typed ports. When the
   component has typed input ports beyond [connect]/[start], emit
   [sig type t val x : t -> T ... end]; otherwise emit [sig end]. *)
let pp_mli_derived_sig ppf i =
  let has_type_t = i.constructor <> "start" in
  match i.operations with
  | [] -> pf ppf "sig end"
  | ports ->
      pf ppf "sig";
      if has_type_t then pf ppf "@,  type t";
      List.iter (fun (name, ty) -> pf ppf "@,  val %s : %s" name ty) ports;
      pf ppf "@,end"

(* The return type of a connect/start call. [start] returns [unit]; [connect]
   returns the module's [t]. *)
let mli_return_type i =
  if i.constructor = "start" then "unit" else i.module_ ^ ".t"

(* Emit module declarations for non-runtime instances. *)
let pp_mli_module_decls ppf r module_break =
  List.iter
    (fun i ->
      let mod_name = i.module_ in
      let sig_path = import_sig_path i.def in
      let has_sig_module_type = sig_path <> None && i.operations <> [] in
      let comp_path = i.def.comp_name in
      let has_qualified_leaf =
        i.deps = [] && String.contains comp_path '.' && comp_path <> mod_name
      in
      if not (i.deps <> [] || has_qualified_leaf) then ()
      else
        match (sig_path, i.deps) with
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
            pf ppf "module %s : %a" mod_name pp_mli_derived_sig i)
    r.non_rt

(* The return type of a group binding. *)
let group_return_type insts group_exports =
  let last_inst_name =
    match List.rev insts with i :: _ -> i.full | [] -> ""
  in
  match group_exports with
  | ([] | [ _ ])
    when group_exports = [] || (List.hd group_exports).full = last_inst_name
    -> (
      match List.rev insts with i :: _ -> mli_return_type i | [] -> "unit")
  | _ ->
      let types = List.map mli_return_type group_exports in
      "(" ^ String.concat " * " types ^ ")"

(* Emit [val] declarations for lazy group bindings. *)
let pp_mli_val_decls ppf non_rt groups =
  let partitioned = partition_instances_by_group non_rt groups in
  let exports = cross_group_exports partitioned in
  List.iter2
    (fun (gname, insts) group_exports ->
      let ret_type = group_return_type insts group_exports in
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
  pp_derived_module_types ppf module_break r.non_rt;
  pp_mli_module_decls ppf r module_break;
  pp_mli_val_decls ppf r.non_rt r.groups;
  pf ppf "@]@."

let topology_active_instance_names r =
  let partitioned = partition_instances_by_group r.non_rt r.groups in
  List.map (fun (gname, _) -> (gname, gname)) partitioned
