open Gen_ml_names

(* The error at [loc] whose message [fmt] formats. *)
let err loc fmt = error ~scope:[] loc fmt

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

(* The OCaml types of the FPP types of [tu] annotated [@ ocaml.type T], abstract
   types, enums and structs in modules at any depth, by full name. *)
let build_type_env (tu : Ast.translation_unit) =
  let rec walk scope members =
    List.concat_map
      (fun ((pre, node, _) : Ast.module_member Ast.node Ast.annotated) ->
        let named (id : Ast.ident Ast.node) =
          Option.to_list
            (Option.map
               (fun ty -> (Check_tu_env.qualified scope id.data, ty))
               (annotation "type" pre))
        in
        match node.Ast.data with
        | Ast.Def_abs_type t -> named t.name
        | Ast.Def_enum e -> named e.name
        | Ast.Def_struct s -> named s.name
        | Ast.Def_module m ->
            walk (scope @ [ (`Module, m.name.data) ]) m.members
        | _ -> [])
      members
  in
  walk [] tu.tu_members

(* The OCaml type [type_env] gives to the FPP type that [qi] names in [env]. *)
let named_type ~type_env env qi =
  Option.bind (Check_tu_env.full_name_of Type env qi) (fun full ->
      List.assoc_opt full type_env)

(* The OCaml module [M] of the type [M.t] that [type_env] gives to the named
   type [tn] of [env], whose values OCaml reads from their strings. *)
let named_module ~type_env env (tn : Ast.type_name) =
  match tn with
  | Qual qi -> (
      match named_type ~type_env env qi.data with
      | Some t when String.ends_with ~suffix:".t" t ->
          Some (String.sub t 0 (String.length t - 2))
      | _ -> None)
  | _ -> None

(* The OCaml code of the value [v] of the type [tn] of [env], if OCaml can
   write it: a string of a named type of OCaml type [M.t] is the argument of
   [M.of_string_exn]. *)
let value_code ~type_env env tn (v : Check_tu_env.eval_result) =
  match (literal tn v, named_module ~type_env env tn, v) with
  | None, _, _ -> None
  | Some code, Some m, String _ ->
      Fmt.kstr Option.some "(%s.of_string_exn %s)" m code
  | Some code, _, _ -> Some code

(* The OCaml code of the override [instance i(p = e)] of a parameter [p] of
   the type [tn]. {!Topology} gives [e] as the literal of its value when it has
   one, so that [e] has the same value in any scope [env], and leaves a name
   that names no FPP constant: the OCaml value that it stands for, as in
   [p = None]. A string of a named type that [type_env] maps to an OCaml [M.t]
   is the argument of [M.of_string_exn]. It is [None] when OCaml cannot write
   the value in [tn]. *)
let override_code ~type_env env (tn : Ast.type_name) (e : Ast.expr Ast.node) =
  match e.data with
  | Ident id -> Some id.data
  | _ ->
      value_code ~type_env env tn (fst (Check_tu_env.eval_expr ~scope:[] env e))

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

(* The OCaml type of an operation of FPP port type [port_def]:
   [t -> params -> return], or [t -> unit] when the port type is unknown. *)
let port_val_type ~type_env = function
  | None -> "t -> unit"
  | Some (env, (port_def : Ast.def_port)) ->
      let ocaml_type_of_fpp_type =
        ocaml_type_of_fpp_type ~named:(named_type ~type_env env)
      in
      let param_types =
        List.map
          (fun ann ->
            let (fp : Ast.formal_param) = (Ast.unannotate ann).Ast.data in
            ocaml_type_of_fpp_type fp.type_.data)
          port_def.params
      in
      let ret =
        match port_def.return with
        | Some tn -> ocaml_type_of_fpp_type tn.data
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

(* The role of a port of a component, its own or one that it imports from an
   interface:

   - the constructor port, its first sync or async input port of its own, with
     the formals of its port type, defined in [env]: the input ports of an
     interface are those of its module type;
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

(* The constructor of a component with no constructor port, which is never an
   operation. *)
let default_constructor = "connect"

(* The ports of the component of [d], each with its role and the general port
   that it stands for, and the name of the constructor of [d]: its
   constructor port, or [connect], and whether the constructor returns a
   value that is not a promise: a sync input port is bound with [let], an
   async one, or none, with [let*]. *)
let roles ~type_env ~runtime (d : Topology.instance_def) =
  let ports =
    List.map
      (fun (p : Topology.port) -> (p, Topology.general p.spec))
      (Topology.ports d.comp_env d.comp)
  in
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
    | None -> (default_constructor, false)
  in
  let role ((p : Topology.port), (g : Ast.port_instance_general)) =
    let name = value [ g.name.data ] in
    let ocaml_type = annotation "type" p.pre in
    match (constructor, g.kind) with
    | Some (c, _), _ when c == p -> (
        match Option.bind g.port (port_def p.env) with
        | Some (env, pd) -> Constructor { env; formals = formals env pd.params }
        | None -> Constructor { env = p.env; formals = [] })
    | _, Output when runtime ->
        Runtime_arg { optional = has_annotation "optional" p.pre }
    | _, Output ->
        let n = g.name.data in
        Dependency { functor_only = String.length n > 0 && n.[0] = '_' }
    | _, Sync_input
      when name <> method_
           && name <> default_constructor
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
      match
        fst (Check_tu_env.eval_int32 ~scope:[] d.inst_env si.phase "init phase")
      with
      | Some n -> Hashtbl.replace tbl n si.code.data
      | None -> ())
    d.inst.init;
  tbl

(* The override of the parameter or formal named [name] among [overrides]: the
   last one. *)
let override overrides name =
  List.find_map
    (fun ((id : Ast.ident Ast.node), e) ->
      if id.data = name then Some e else None)
    (List.rev overrides)

(* The setting of a parameter of an instance: its override
   [instance i(p = v)], or the code of an init phase. *)
type setting = Override of Ast.expr Ast.node | Code of string

(* The setting of the parameter [p], at index [idx], of an instance with the
   overrides [overrides] and the init phases [phases]: its override, or else
   the code of the init phase [idx], or else [None], for a Cmdliner term with
   the default of [p]. *)
let param_setting ~overrides ~phases idx (p : Ast.spec_param) =
  match override overrides p.name.data with
  | Some v -> Some (Override v)
  | None -> Option.map (fun c -> Code c) (Hashtbl.find_opt phases idx)

(* The argument that a parameter of an instance gives its constructor: the
   code of its setting, none for an optional parameter with no setting, or else
   the value of the term that the generated code binds to it. *)
type given = Set of setting | Omitted | Term

(* The parameters of the instance [d] with the overrides [overrides], each
   with whether it is positional, whether it is optional and its argument. *)
let param_args (d : Topology.instance_def) overrides =
  let phases = init_spec_overrides d in
  List.mapi
    (fun i ((p : Ast.spec_param), positional, optional) ->
      let arg =
        match param_setting ~overrides ~phases i p with
        | Some s -> Set s
        | None when optional -> Omitted
        | None -> Term
      in
      (p, positional, optional, arg))
    (component_params d.comp)

(* The module type of an instance whose component imports the interface
   [P]: its own, [X = P], when it has operations, or else [P]. *)
type import = Own of string | Interface of string
type dep = { target : string; functor_only : bool }
(* A dependency of an instance on the instance of full name [target]. *)

type inst = {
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
  import : import option;
  dependency_ports : (string * bool) list;
      (** Its dependency ports, with whether they are only of the functor. *)
  runtime_ports : (Ast.ident Ast.node * bool) list;
      (** For a [Runtime] instance, the ports that give arguments, with whether
          they are optional. *)
  overrides : (Ast.ident Ast.node * Ast.expr Ast.node) list;
      (** Its overrides [instance i(p = v)], by the FPP name of [p]. *)
  params : (Ast.spec_param * bool * bool * given) list;
      (** Its parameters, each with whether it is positional, whether it is
          optional and its argument. *)
  deps : dep list;
      (** The instances that it depends on, none of them [Runtime]: the targets
          of the connections of its dependency ports, in the order of its ports
          and of the connections, once each, only of the functor when each
          connection to the target is. *)
  runtime_args : (inst * Ast.ident Ast.node * bool) list;
      (** The arguments that [Runtime] instances give it: the instance and its
          port of each connection to it, with whether it is optional. *)
}
(* An instance of the expanded topology, as the builder sees it. *)

(* The instance of full name [full], defined by [def], with the OCaml name
   [parts] of [full] and the overrides [overrides], before its dependencies and
   arguments are known: {!connect} gives them. *)
let instance ~type_env ~parts ~overrides full (def : Topology.instance_def) =
  let runtime = is_runtime_component def.comp in
  let roles, constructor, sync = roles ~type_env ~runtime def in
  let parts = parts full in
  let operations which =
    List.filter_map
      (fun ((p : Topology.port), _, role) ->
        match role with
        | Operation { val_; type_ } when which p -> Some (val_, type_)
        | _ -> None)
      roles
  in
  let operations =
    operations (fun p -> p.import <> None)
    @ operations (fun p -> p.import = None)
  in
  {
    name = String.concat "_" parts;
    full;
    module_ = module_ parts;
    var = value parts;
    def;
    runtime;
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
    operations;
    import =
      Option.map
        (fun p -> if operations <> [] then Own p else Interface p)
        (import_sig_path def);
    runtime_ports =
      List.filter_map
        (fun (_, (g : Ast.port_instance_general), role) ->
          match role with
          | Runtime_arg { optional } -> Some (g.name, optional)
          | _ -> None)
        roles;
    overrides;
    params = param_args def overrides;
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

(* The errors of the instance [i] that depends on the Runtime instances
   [targets], once each. *)
let runtime_errors (i : inst) targets =
  List.map
    (fun target ->
      err i.def.inst.name.loc
        "instance '%s' depends on the Runtime instance '%s'" i.full target)
    (first_of ~key:Fun.id targets)

(* [i] with its dependencies and the arguments that [Runtime] instances give
   it, from the construction connections [connections] between [instances],
   and the Runtime instances that it depends on, which generate no code. *)
let connect instances connections i =
  let find full = List.find_opt (fun j -> j.full = full) instances in
  let targets, runtime_targets =
    List.partition_map Fun.id
      (List.concat_map
         (fun (port, functor_only) ->
           List.filter_map
             (fun (c : Topology.connection) ->
               if c.from.instance = i.full && c.from.port = port then
                 match find c.to_.instance with
                 | Some t when t.runtime -> Some (Either.Right t.full)
                 | Some t -> Some (Left { target = t.full; functor_only })
                 | None -> None
               else None)
             connections)
         i.dependency_ports)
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
  ({ i with deps; runtime_args }, runtime_errors i runtime_targets)

(* The instances that [i] depends on, among [instances], only those whose
   value it takes with [~values]. *)
let targets ?(values = false) instances i =
  List.filter_map
    (fun d ->
      if values && d.functor_only then None
      else List.find_opt (fun j -> j.full = d.target) instances)
    i.deps

(* Topologically sort instances: instances with no dependencies first, then
   those that depend only on already-placed instances; and those that cannot
   be placed, which depend on a cycle. *)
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
  (!placed, !remaining)

(* The errors of the instances of [unplaced] that depend on themselves, each
   through the first instance that it depends on in its cycle. *)
let cycle_errors unplaced =
  let deps i =
    List.filter_map
      (fun d -> List.find_opt (fun j -> j.full = d.target) unplaced)
      i.deps
  in
  let rec reaches seen target j =
    j.full = target
    || (not (List.mem j.full seen))
       && List.exists (reaches (j.full :: seen) target) (deps j)
  in
  List.filter_map
    (fun i ->
      Option.map
        (fun j ->
          err i.def.inst.name.loc
            "instance '%s' depends on itself through instance '%s'" i.full
            j.full)
        (List.find_opt (reaches [] i.full) (deps i)))
    unplaced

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

(* Whether one of the dependencies [deps] takes the value of the instance
   [i]: one that the functor does not only take as a module. *)
let takes_value deps (i : inst) =
  List.exists (fun d -> d.target = i.full && not d.functor_only) deps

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
        List.filter (takes_value later_deps) all_up_to.(i))
    partitioned

(* A value that the generated code binds at its top level: the term of the
   parameter [id] of the instance [inst], or the argument that the Runtime
   instance [inst] gives on its port [id]. *)
type binding = {
  inst : inst;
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
        inst.params)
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

(* {1:plan Plan} *)

type value = Unit | T
type definition = Given | Alias of string | Apply of string * string list

type signature =
  | Undeclared
  | Alias_of of string
  | Named
  | Path of string
  | Sig of { abstract_t : bool; vals : (string * string) list }

type arg =
  | Labelled of string * string
  | Optional of string * string
  | Positional of string

type instance = {
  full : string;
  module_ : string;
  var : string;
  definition : definition;
  signature : signature;
  constructor : string;
  sync : bool;
  value : value;
  args : arg list;
}

type step = { binder : string; instance : instance }
type result = Last of instance | Tuple of instance list

type body =
  | Call
  | Chain of { import : (string * string list) option; steps : step list }

type group = { name : string; body : body; result : result }

type topology = {
  name : string;
  module_ : string;
  instances : instance list;
  groups : group list;
  let_syntax : bool;
}

type arg_spec =
  | Switch
  | Default of { conv : string; default : string }
  | Required of { conv : string }

type source =
  | External of { home : string; key : string }
  | Flag of { doc : string; flag : string; spec : arg_spec }

type term = { binding : string; source : source }

type t = {
  module_types : (string * string) list;
  terms : term list;
  topologies : topology list;
}

(* {1:builder Builder} *)

(* A connection group: its name, its instances, in order, those of it and
   of the groups before it that later groups take, which it returns unless it
   returns the value of its last instance. *)
type layout = {
  group : string;
  insts : inst list;
  exports : inst list;
  last : inst option;  (** Its last instance, if it returns its value. *)
}

(* The connection groups of the instances [non_rt] with the construction
   connections [construction], in order. *)
let layout non_rt construction =
  let partitioned = partition_instances_by_group non_rt construction in
  List.map2
    (fun (group, (insts : inst list)) exports ->
      let last = List.nth insts (List.length insts - 1) in
      let last =
        match exports with
        | [] -> Some last
        | [ (e : inst) ] when e.full = last.full -> Some last
        | _ -> None
      in
      { group; insts; exports; last })
    partitioned
    (cross_group_exports partitioned)

(* The instances whose values the group [l] returns. *)
let returned (l : layout) =
  match l.last with Some i -> [ i ] | None -> l.exports

(* The group bindings of the groups [layout], with [plan] the plan of each
   instance: each chains with the previous one when it takes its values. *)
let groups ~plan layout =
  let group (import, groups) { group = name; insts; exports; last } =
    let result =
      match last with
      | Some i -> Last (plan i)
      | None -> Tuple (List.map plan exports)
    in
    let body =
      match (import, insts) with
      | None, [ _ ] -> Call
      | _ ->
          let used (i : inst) =
            List.exists (fun (e : inst) -> e.full = i.full) exports
            || takes_value (List.concat_map (fun j -> j.deps) insts) i
          in
          let steps =
            List.filter_map
              (fun (i : inst) ->
                match result with
                | Last l when l.full = i.full -> None
                | _ ->
                    let binder = if used i then i.var else unused i.var in
                    Some { binder; instance = plan i })
              insts
          in
          Chain { import; steps }
    in
    let import =
      if exports = [] then None
      else Some (name, List.map (fun (e : inst) -> e.var) exports)
    in
    (import, { name; body; result } :: groups)
  in
  List.rev (snd (List.fold_left group (None, []) layout))

(* The module that implements [i] and the name of the component of [i] in
   it: the module of the full name of the component, or the module of [i]
   itself, whose functor is [Make], for a component that no module holds. *)
let implementation (i : inst) =
  match Check_env.scope_of i.def.comp_name with
  | "" -> (i.module_, "Make")
  | scope -> (scope, i.def.comp.name.data)

let value_of (i : inst) = if i.constructor = "start" then Unit else T

(* The definition and the signature of the module of [i], among [instances],
   whose component imports the interface [P] annotated as the module type of
   [P] when it has operations. *)
let definition instances (i : inst) =
  match targets instances i with
  | [] when String.contains i.def.comp_name '.' && i.def.comp_name <> i.module_
    ->
      Alias i.def.comp_name
  | [] -> Given
  | ts ->
      let home, name = implementation i in
      Apply (home ^ "." ^ name, List.map (fun (t : inst) -> t.module_) ts)

(* The signature of the module of [i], defined by [definition], whose value
   a group binding returns when [returned]: its type is abstract when the
   interface reads it, in a value or in an operation. *)
let signature (i : inst) ~value ~returned definition =
  match (definition, i.import) with
  | Given, _ -> Undeclared
  | _, Some (Own _) -> Named
  | _, Some (Interface p) -> Path p
  | Alias p, None -> Alias_of p
  | _, None ->
      Sig
        {
          abstract_t = value = T && (returned || i.operations <> []);
          vals = i.operations;
        }

(* The argument [a] of the call of [i] that takes the binding of the value
   [id] of [inst]. *)
let binding_arg ~names (inst : inst) id =
  "(" ^ value (names inst.name id) ^ " ())"

(* The code of the override [e] of a value of the type [tn], defined in [env],
   or the error that OCaml cannot write it in [tn]. *)
let override_arg ~type_env env tn (e : Ast.expr Ast.node) =
  match override_code ~type_env env tn e with
  | Some code -> Ok code
  | None ->
      Error
        (err e.loc "OCaml cannot write the value %a in the type %a"
           Print.pp_expr e.data Print.pp_type_name tn)

(* The arguments of the parameters of [i] that have one, each with whether it
   is positional. *)
let param_call_args ~type_env ~names (i : inst) =
  List.filter_map
    (fun ((p : Ast.spec_param), positional, optional, given) ->
      let code =
        match given with
        | Set (Override v) ->
            Some (override_arg ~type_env i.def.comp_env p.type_.data v)
        | Set (Code c) -> Some (Ok c)
        | Omitted -> None
        | Term -> Some (Ok (binding_arg ~names i p.name.data))
      in
      let label = value [ p.name.data ] in
      Option.map
        (fun code ->
          ( positional,
            Result.map
              (fun c ->
                if positional then Positional c
                else if optional then Optional (label, c)
                else Labelled (label, c))
              code ))
        code)
    i.params

(* The arguments of the overridden formals of the constructor port of [i]. *)
let formal_call_args ~type_env (i : inst) =
  let env, formals = i.formals in
  List.filter_map
    (fun (f : formal) ->
      Option.map
        (fun e ->
          Result.map
            (fun c ->
              if f.labeled then Labelled (value [ f.fpp_name ], c)
              else Positional c)
            (override_arg ~type_env env f.type_.data e))
        (override i.overrides f.fpp_name))
    formals

(* The arguments of the call of the constructor of [i], among [instances], in
   call order: the arguments that Runtime instances give, the labelled
   parameters, the overridden formals of its constructor port, the values of
   its dependencies, then the positional parameters; [()] for none. The code
   of an override that OCaml cannot write in its type is an error. *)
let call_args ~type_env ~names instances (i : inst) =
  let runtime =
    List.filter_map
      (fun ((src : inst), (id : Ast.ident Ast.node), optional) ->
        if optional then None
        else
          Some
            (Ok (Labelled (value [ id.data ], binding_arg ~names src id.data))))
      i.runtime_args
  in
  let positional, labelled =
    List.partition fst (param_call_args ~type_env ~names i)
  in
  let values =
    List.map
      (fun (t : inst) -> Ok (Positional t.var))
      (targets ~values:true instances i)
  in
  let args, errors =
    List.partition_map
      (function Ok a -> Left a | Error e -> Right e)
      (runtime @ List.map snd labelled
      @ formal_call_args ~type_env i
      @ values @ List.map snd positional)
  in
  ((if args = [] then [ Positional "()" ] else args), errors)

(* The plan of [i], among [instances], and the overrides that OCaml cannot
   write. *)
(* The overrides of [i] that name no parameter of its component and no formal
   of its constructor port. *)
let unknown_overrides (i : inst) =
  let known =
    List.map (fun ((p : Ast.spec_param), _, _, _) -> p.name.data) i.params
    @ List.map (fun (f : formal) -> f.fpp_name) (snd i.formals)
  in
  List.filter_map
    (fun ((id : Ast.ident Ast.node), _) ->
      if List.mem id.data known then None
      else Some (err id.loc "instance '%s' has no parameter %s" i.full id.data))
    i.overrides

let plan ~type_env ~names ~returned instances (i : inst) =
  let args, errors = call_args ~type_env ~names instances i in
  let errors = unknown_overrides i @ errors in
  let definition = definition instances i in
  let value = value_of i in
  ( {
      full = i.full;
      module_ = i.module_;
      var = i.var;
      definition;
      signature = signature i ~value ~returned definition;
      constructor = i.constructor;
      sync = i.sync;
      value;
      args;
    },
    errors )

(* The term that the generated code binds to the value [b]: the Cmdliner
   term of the module that implements the instance of [b] for an argument
   that a Runtime instance gives or an [external param], or else one that
   reads the flag of the OCaml name of the parameter, with the value of its
   default. *)
let term ~type_env ~names b =
  let inst = b.inst in
  let key = value [ b.id.data ] in
  let parts = names inst.name b.id.data in
  let source =
    match b.param with
    | None | Some { Ast.external_ = true; _ } ->
        External { home = fst (implementation inst); key }
    | Some p ->
        let default =
          Option.map
            (fun e ->
              fst (Check_tu_env.eval_expr ~scope:[] inst.def.comp_env e))
            p.default
        in
        let conv =
          match named_module ~type_env inst.def.comp_env p.type_.data with
          | Some m -> Fmt.str "(conv (%s.of_string, %s.pp))" m m
          | None -> cmdliner_conv p.type_.data
        in
        let spec =
          match
            ( p.type_.data,
              default,
              Option.bind default
                (value_code ~type_env inst.def.comp_env p.type_.data) )
          with
          | Bool, (None | Some (Bool false)), _ -> Switch
          | _, _, Some default -> Default { conv; default }
          | _ ->
              (* A parameter with no default, or one that OCaml cannot write in
               its converter, is required on the command line. *)
              Required { conv }
        in
        Flag { doc = key; flag = flag parts; spec }
  in
  { binding = value parts; source }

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

(* The instances of the topology [t], whose connections are [conns], with the
   OCaml types [type_env], the OCaml name [parts] of the full name of each
   instance and the definition [def] of each instance whose component is
   defined, if it generates code: those whose component is not [Runtime], in
   dependency order, with its construction connections by graph; and the
   instances of [t] that depend on a Runtime instance. *)
let instances ~def ~type_env ~parts ((t : Topology.t), conns) =
  let instances =
    List.filter_map
      (fun (full, (ci : Ast.spec_comp_instance)) ->
        Option.map
          (instance ~type_env ~parts ~overrides:ci.params full)
          (def full))
      (Topology.instance_names t.members)
  in
  let construction = construction_groups conns in
  let connections = List.concat_map snd construction in
  let instances, runtime_errors =
    List.split (List.map (connect instances connections) instances)
  in
  let placed, unplaced =
    topo_sort_instances (List.filter (fun i -> not i.runtime) instances)
  in
  ( (match placed @ unplaced with
    | [] -> None
    | non_rt -> Some (t, non_rt, construction)),
    List.concat runtime_errors @ cycle_errors unplaced )

(* The root module of the OCaml path [p]. *)
let root p =
  match String.index_opt p '.' with Some i -> String.sub p 0 i | None -> p

(* The instances of [instances], with their plans, in the order of the code
   that defines their modules, whose path [path] names a module in one that
   an instance before them defines. *)
let hidden path instances =
  let rec go before = function
    | [] -> []
    | ((i : inst), (pi : instance)) :: rest ->
        let hider =
          Option.bind (path pi) (fun p ->
              List.find_opt
                (fun (_, (pj : instance)) -> pj.module_ = root p)
                before)
        in
        let error =
          Option.map
            (fun ((j : inst), _) ->
              err i.def.inst.name.loc
                "instance '%s' has the component %s, in the module %s that the \
                 module of instance '%s' hides"
                i.full i.def.comp_name (root i.def.comp_name) j.full)
            hider
        in
        Option.to_list error @ go ((i, pi) :: before) rest
  in
  go [] instances

(* The instances of [plans] whose component is in a module that the module of
   an instance before them hides, in the code or in the interface. *)
let hidden_modules plans =
  let defined p = match p.definition with Given -> false | _ -> true in
  let alias p = match p.definition with Alias _ -> true | _ -> false in
  let code_path p =
    match p.definition with Alias p | Apply (p, _) -> Some p | Given -> None
  in
  let sig_path p = match p.signature with Alias_of p -> Some p | _ -> None in
  let code =
    List.filter (fun (_, p) -> alias p) plans
    @ List.filter (fun (_, p) -> defined p && not (alias p)) plans
  in
  let declared = List.filter (fun (_, p) -> p.signature <> Undeclared) plans in
  hidden code_path code @ hidden sig_path declared

(* The plan of the topology [t] of instances [non_rt], with the OCaml names
   [names] of the values that the generated code binds, and the overrides that
   OCaml cannot write. *)
let topology ~type_env ~names ~module_ ((t : Topology.t), non_rt, construction)
    =
  let layout = layout non_rt construction in
  let returned = List.concat_map returned layout in
  let plans =
    List.map
      (fun (i : inst) ->
        let returned =
          List.exists (fun (r : inst) -> r.full = i.full) returned
        in
        (i.full, plan ~type_env ~names ~returned non_rt i))
      non_rt
  in
  let plan (i : inst) = fst (List.assoc i.full plans) in
  let groups = groups ~plan layout in
  ( {
      name = t.topo.name.data;
      module_;
      instances = List.map (fun (_, (i, _)) -> i) plans;
      groups;
      let_syntax =
        List.exists
          (fun g -> match g.body with Chain _ -> true | Call -> false)
          groups;
    },
    List.concat_map (fun (_, (_, errors)) -> errors) plans
    @ hidden_modules
        (List.map (fun (i : inst) -> (i, fst (List.assoc i.full plans))) non_rt)
  )

(* The module type [X = P] of each instance [X] of [instances] whose component
   has operations and imports the interface [P], once each. *)
let module_types instances =
  first_of ~key:fst
    (List.filter_map
       (fun (i : inst) ->
         match i.import with
         | Some (Own p) -> Some (i.module_, p)
         | Some (Interface _) | None -> None)
       instances)

(* The instances of [topologies] whose variables are spelt as one before
   them, then the values [bound] whose bindings, by [names], are spelt as one
   before them, or as an instance or a group binding of [topologies]. The
   bindings are at the top level of the generated module. *)
let clashes_of ~names instances bound (topologies : topology list) =
  let instances = first_of ~key:(fun (i : inst) -> i.full) instances in
  let what b =
    match b.param with
    | Some _ -> Fmt.str "parameter '%s.%s'" b.inst.full b.id.data
    | None -> Fmt.str "runtime argument '%s.%s'" b.inst.full b.id.data
  in
  clashes ~scope:[] "name"
    (List.map
       (fun (i : inst) ->
         (Fmt.str "instance '%s'" i.full, i.def.inst.name, i.var))
       instances)
  @ clashes ~scope:[]
      ~taken:
        (List.concat_map
           (fun (r : topology) -> List.map (fun (g : group) -> g.name) r.groups)
           topologies
        @ List.map (fun (i : inst) -> i.var) instances)
      "name"
      (List.map
         (fun b -> (what b, b.id, value (names b.inst.name b.id.data)))
         bound)

(* The definition of each instance of the expansions [expanded], once each,
   and the error of each whose component is not defined, at its first
   occurrence. *)
let definitions ctx expanded =
  List.partition_map
    (fun (full, (ci : Ast.spec_comp_instance)) ->
      match Topology.instance_def ctx full with
      | Ok def -> Left (full, def)
      | Error e -> Right (err ci.instance.loc "instance '%s': %s" full e))
    (first_of ~key:fst
       (List.concat_map
          (fun ((t : Topology.t), _) -> Topology.instance_names t.members)
          expanded))

let v tu defs =
  let type_env = build_type_env tu in
  let ctx = Topology.of_translation_unit tu in
  let all = Topology.expand_all tu in
  let found =
    List.filter_map
      (fun (d, m) -> Option.map (fun t -> (t, m)) (Topology.find all d))
      defs
  in
  let expanded = List.map (fun (t, _) -> (t, Topology.connections t)) found in
  let parts =
    name_parts
      (first_of ~key:Fun.id
         (List.concat_map (fun (t, conns) -> full_names t conns) expanded))
  in
  let defs, undefined = definitions ctx expanded in
  let def full = List.assoc_opt full defs in
  let built, wiring =
    List.split (List.map (instances ~def ~type_env ~parts) expanded)
  in
  let built = List.filter_map Fun.id built in
  let bound =
    first_of
      ~key:(fun b -> (b.inst.full, b.id.data))
      (List.concat_map (fun (_, non_rt, _) -> bindings non_rt) built)
  in
  let names = binding_names bound in
  let topologies =
    List.map
      (fun ((t, _, _) as b) ->
        topology ~type_env ~names ~module_:(List.assq t found) b)
      built
  in
  let plans = List.map fst topologies in
  let instances = List.concat_map (fun (_, non_rt, _) -> non_rt) built in
  (* An instance of several topologies, or a module that hides one in the code
     and in the interface, has the same error each time. *)
  match
    first_of
      ~key:(fun (d : Check.diagnostic) -> (d.loc, d.msg))
      (undefined @ List.concat wiring
      @ clashes_of ~names instances bound plans
      @ List.concat_map snd topologies)
  with
  | _ :: _ as errors -> Error errors
  | [] ->
      let terms = List.map (term ~type_env ~names) bound in
      Ok { module_types = module_types instances; terms; topologies = plans }

(* {1:fmt Formatting} *)

let pp_value ppf = function
  | Unit -> Fmt.string ppf "Unit"
  | T -> Fmt.string ppf "T"

let pp_definition ppf = function
  | Given -> Fmt.string ppf "Given"
  | Alias path -> Fmt.pf ppf "@[<2>Alias@ %a@]" Fmt.Dump.string path
  | Apply (functor_, args) ->
      Fmt.pf ppf "@[<2>Apply@ %a@]"
        Fmt.Dump.(pair string (list string))
        (functor_, args)

let pp_signature ppf = function
  | Undeclared -> Fmt.string ppf "Undeclared"
  | Alias_of path -> Fmt.pf ppf "@[<2>Alias_of@ %a@]" Fmt.Dump.string path
  | Named -> Fmt.string ppf "Named"
  | Path path -> Fmt.pf ppf "@[<2>Path@ %a@]" Fmt.Dump.string path
  | Sig { abstract_t; vals } ->
      Fmt.pf ppf "@[<2>Sig@ %a@]"
        Fmt.Dump.(
          record
            [
              field "abstract_t" (Fun.const abstract_t) Fmt.bool;
              field "vals" (Fun.const vals) (list (pair string string));
            ])
        ()

let pp_arg ppf = function
  | Labelled (label, code) ->
      Fmt.pf ppf "@[<2>Labelled@ %a@]"
        Fmt.Dump.(pair string string)
        (label, code)
  | Optional (label, code) ->
      Fmt.pf ppf "@[<2>Optional@ %a@]"
        Fmt.Dump.(pair string string)
        (label, code)
  | Positional code -> Fmt.pf ppf "@[<2>Positional@ %a@]" Fmt.Dump.string code

let pp_instance ppf
    {
      full;
      module_;
      var;
      definition;
      signature;
      constructor;
      sync;
      value;
      args;
    } =
  Fmt.Dump.(
    record
      [
        field "full" (Fun.const full) string;
        field "module_" (Fun.const module_) string;
        field "var" (Fun.const var) string;
        field "definition" (Fun.const definition) pp_definition;
        field "signature" (Fun.const signature) pp_signature;
        field "constructor" (Fun.const constructor) string;
        field "sync" (Fun.const sync) Fmt.bool;
        field "value" (Fun.const value) pp_value;
        field "args" (Fun.const args) (list pp_arg);
      ])
    ppf ()

let pp_step ppf { binder; instance } =
  Fmt.Dump.(
    record
      [
        field "binder" (Fun.const binder) string;
        field "instance" (Fun.const instance) pp_instance;
      ])
    ppf ()

let pp_result ppf = function
  | Last instance -> Fmt.pf ppf "@[<2>Last@ %a@]" pp_instance instance
  | Tuple instances ->
      Fmt.pf ppf "@[<2>Tuple@ %a@]" (Fmt.Dump.list pp_instance) instances

let pp_body ppf = function
  | Call -> Fmt.string ppf "Call"
  | Chain { import; steps } ->
      Fmt.pf ppf "@[<2>Chain@ %a@]"
        Fmt.Dump.(
          record
            [
              field "import" (Fun.const import)
                (option (pair string (list string)));
              field "steps" (Fun.const steps) (list pp_step);
            ])
        ()

let pp_group ppf { name; body; result = returns } =
  Fmt.Dump.(
    record
      [
        field "name" (Fun.const name) string;
        field "body" (Fun.const body) pp_body;
        field "result" (Fun.const returns) pp_result;
      ])
    ppf ()

let pp_topology ppf { name; module_; instances; groups; let_syntax } =
  Fmt.Dump.(
    record
      [
        field "name" (Fun.const name) string;
        field "module_" (Fun.const module_) string;
        field "instances" (Fun.const instances) (list pp_instance);
        field "groups" (Fun.const groups) (list pp_group);
        field "let_syntax" (Fun.const let_syntax) Fmt.bool;
      ])
    ppf ()

let pp_arg_spec ppf = function
  | Switch -> Fmt.string ppf "Switch"
  | Default { conv; default } ->
      Fmt.pf ppf "@[<2>Default@ %a@]"
        Fmt.Dump.(
          record
            [
              field "conv" (Fun.const conv) string;
              field "default" (Fun.const default) string;
            ])
        ()
  | Required { conv } ->
      Fmt.pf ppf "@[<2>Required@ %a@]"
        Fmt.Dump.(record [ field "conv" (Fun.const conv) string ])
        ()

let pp_source ppf = function
  | External { home; key } ->
      Fmt.pf ppf "@[<2>External@ %a@]"
        Fmt.Dump.(
          record
            [
              field "home" (Fun.const home) string;
              field "key" (Fun.const key) string;
            ])
        ()
  | Flag { doc; flag; spec } ->
      Fmt.pf ppf "@[<2>Flag@ %a@]"
        Fmt.Dump.(
          record
            [
              field "doc" (Fun.const doc) string;
              field "flag" (Fun.const flag) string;
              field "spec" (Fun.const spec) pp_arg_spec;
            ])
        ()

let pp_term ppf { binding; source } =
  Fmt.Dump.(
    record
      [
        field "binding" (Fun.const binding) string;
        field "source" (Fun.const source) pp_source;
      ])
    ppf ()

let pp ppf { module_types; terms; topologies } =
  Fmt.Dump.(
    record
      [
        field "module_types" (Fun.const module_types)
          (list (pair string string));
        field "terms" (Fun.const terms) (list pp_term);
        field "topologies" (Fun.const topologies) (list pp_topology);
      ])
    ppf ()
