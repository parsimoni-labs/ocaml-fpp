open Check_env

type symbol_kind =
  | Type
  | Constant
  | Port
  | Component
  | Instance
  | Topology
  | State_machine
  | Module
  | Interface

let string_of_symbol_kind = function
  | Type -> "type"
  | Constant -> "constant"
  | Port -> "port"
  | Component -> "component"
  | Instance -> "component instance"
  | Topology -> "topology"
  | State_machine -> "state machine"
  | Module -> "module"
  | Interface -> "interface"

type symbol = { kind : symbol_kind; loc : Ast.loc; full_name : string }

type type_def =
  | Abstract_def
  | Alias_def of Ast.type_name Ast.node
  | Array_def of Ast.def_array
  | Enum_def of Ast.def_enum
  | Struct_def of Ast.def_struct

type tu_env = {
  symbols : symbol list SMap.t;
  modules : tu_env SMap.t;
  components : Ast.def_component SMap.t;
  port_defs : Ast.def_port SMap.t;
  interfaces : Ast.def_interface SMap.t;
  topologies : Ast.def_topology SMap.t;
  instances : Ast.def_component_instance SMap.t;
  state_machines : Ast.def_state_machine SMap.t;
  constants : Ast.def_constant SMap.t;
  types : type_def SMap.t;
  enums : Ast.def_enum SMap.t;
  root : tu_env option;
}

let empty_tu_env =
  {
    symbols = SMap.empty;
    modules = SMap.empty;
    components = SMap.empty;
    port_defs = SMap.empty;
    interfaces = SMap.empty;
    topologies = SMap.empty;
    instances = SMap.empty;
    state_machines = SMap.empty;
    constants = SMap.empty;
    types = SMap.empty;
    enums = SMap.empty;
    root = None;
  }

(* Merge the parts of each module, which can be opened several times. *)
let rec merge_modules members =
  let parts = Hashtbl.create 16 in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_module m -> Hashtbl.add parts m.name.data m.members
      | _ -> ())
    members;
  List.filter_map
    (fun ((pre, n, post) as member) ->
      match n.Ast.data with
      | Ast.Def_module m -> (
          let name = m.name.data in
          match List.rev (Hashtbl.find_all parts name) with
          | [] -> None (* merged into an earlier part *)
          | all ->
              while Hashtbl.mem parts name do
                Hashtbl.remove parts name
              done;
              let module_members = merge_modules (List.concat all) in
              let data = Ast.Def_module { m with members = module_members } in
              Some (pre, { n with data }, post))
      | _ -> Some member)
    members

(* [add_symbol ~path kind id env] is [env] where [id], defined in the module
   [path], is also a symbol of kind [kind]. *)
let add_symbol ~path kind (id : Ast.ident Ast.node) env =
  let s = { kind; loc = id.loc; full_name = path ^ id.data } in
  let prev = Option.value ~default:[] (SMap.find_opt id.data env.symbols) in
  { env with symbols = SMap.add id.data (s :: prev) env.symbols }

let type_def : Ast.module_member -> _ = function
  | Ast.Def_abs_type t -> Some (t.name, Abstract_def)
  | Ast.Def_alias_type t -> Some (t.name, Alias_def t.type_)
  | Ast.Def_array a -> Some (a.name, Array_def a)
  | Ast.Def_enum e -> Some (e.name, Enum_def e)
  | Ast.Def_struct s -> Some (s.name, Struct_def s)
  | _ -> None

(* The state enum of [sm]: [__FPRIME_UNINITIALIZED], then the leaf states in
   the order of their names, each named by its path with [_], in the smallest
   unsigned type that counts them. *)
let state_enum (sm : Ast.def_state_machine) : Ast.def_enum =
  let node data = { sm.name with data } in
  let rec leaves prefix acc (st : Ast.def_state) =
    let name = prefix ^ st.name.data in
    let substates =
      List.filter_map
        (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
          match (Ast.unannotate ann).Ast.data with
          | Def_state st -> Some st
          | _ -> None)
        st.members
    in
    if substates = [] then name :: acc
    else List.fold_left (leaves (name ^ "_")) acc substates
  in
  let states =
    List.filter_map
      (fun ann ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state st -> Some st
        | _ -> None)
      (Option.value sm.members ~default:[])
  in
  let names =
    "__FPRIME_UNINITIALIZED"
    :: List.sort String.compare (List.fold_left (leaves "") [] states)
  in
  let n = List.length names in
  let rep : Ast.type_int =
    if n < 256 then U8 else if n < 65536 then U16 else U32
  in
  let constant name : Ast.def_enum_constant Ast.node Ast.annotated =
    ([], node { Ast.name = node name; value = None }, [])
  in
  {
    name = node "State";
    type_ = Some (node (Ast.Int rep));
    constants = List.map constant names;
    default = None;
    dictionary = false;
  }

(* [defs def members] is the definitions that [def] finds in [members]. *)
let defs def members =
  List.filter_map
    (fun (pre, (n : _ Ast.node), post) ->
      Option.map (fun data -> (pre, { n with data }, post)) (def n.data))
    members

let component_def : Ast.component_member -> Ast.module_member option = function
  | Def_abs_type t -> Some (Def_abs_type t)
  | Def_alias_type t -> Some (Def_alias_type t)
  | Def_array a -> Some (Def_array a)
  | Def_constant c -> Some (Def_constant c)
  | Def_enum e -> Some (Def_enum e)
  | Def_state_machine sm -> Some (Def_state_machine sm)
  | Def_struct s -> Some (Def_struct s)
  | _ -> None

let state_machine_def : Ast.state_machine_member -> Ast.module_member option =
  function
  | Def_abs_type t -> Some (Def_abs_type t)
  | Def_alias_type t -> Some (Def_alias_type t)
  | Def_array a -> Some (Def_array a)
  | Def_constant c -> Some (Def_constant c)
  | Def_enum e -> Some (Def_enum e)
  | Def_struct s -> Some (Def_struct s)
  | _ -> None

let root env = Option.value env.root ~default:env
let opt f = Option.fold ~none:[] ~some:f
let each f l = List.concat_map (fun ann -> f (Ast.unannotate ann).Ast.data) l

let overlay_env ~parent ~child =
  let u _ _ c = Some c in
  {
    (* the same name can be a type here and a port in the enclosing module *)
    symbols =
      SMap.union (fun _ p c -> Some (c @ p)) parent.symbols child.symbols;
    modules = SMap.union u parent.modules child.modules;
    components = SMap.union u parent.components child.components;
    port_defs = SMap.union u parent.port_defs child.port_defs;
    interfaces = SMap.union u parent.interfaces child.interfaces;
    topologies = SMap.union u parent.topologies child.topologies;
    instances = SMap.union u parent.instances child.instances;
    state_machines = SMap.union u parent.state_machines child.state_machines;
    constants = SMap.union u parent.constants child.constants;
    types = SMap.union u parent.types child.types;
    enums = SMap.union u parent.enums child.enums;
    root = Some (root parent);
  }

(* [add_scope name sub env] is [env] where [sub] is the scope [name]. A
   component and a state machine can share a name, and then their scope. *)
let add_scope name sub env =
  let scope = function
    | None -> Some sub
    | Some prev -> Some (overlay_env ~parent:prev ~child:sub)
  in
  { env with modules = SMap.update name scope env.modules }

let rec build_env ~path members =
  (* The scope [id] of the definitions [members], in [env]. *)
  let scope (id : Ast.ident Ast.node) members env =
    add_scope id.data (build_env ~path:(path ^ id.data ^ ".") members) env
  in
  List.fold_left
    (fun env ann ->
      let add = add_symbol ~path in
      let member = (Ast.unannotate ann).Ast.data in
      let env =
        match type_def member with
        | Some (id, def) ->
            let env = add Type id env in
            { env with types = SMap.add id.data def env.types }
        | None -> env
      in
      match member with
      | Ast.Def_abs_type _ | Ast.Def_alias_type _ | Ast.Def_array _
      | Ast.Def_struct _ ->
          env
      | Ast.Def_enum e -> { env with enums = SMap.add e.name.data e env.enums }
      | Ast.Def_constant c ->
          let env = add Constant c.name env in
          { env with constants = SMap.add c.name.data c env.constants }
      | Ast.Def_port p ->
          let env = add Port p.name env in
          { env with port_defs = SMap.add p.name.data p env.port_defs }
      | Ast.Def_component c ->
          let env = add Component c.name env in
          let env = scope c.name (defs component_def c.members) env in
          { env with components = SMap.add c.name.data c env.components }
      | Ast.Def_component_instance i ->
          let env = add Instance i.name env in
          { env with instances = SMap.add i.name.data i env.instances }
      | Ast.Def_topology t ->
          let env = add Topology t.name env in
          { env with topologies = SMap.add t.name.data t env.topologies }
      | Ast.Def_state_machine sm ->
          let env = add State_machine sm.name env in
          let env = add_scope sm.name.data (sm_scope ~path sm) env in
          let state_machines = SMap.add sm.name.data sm env.state_machines in
          { env with state_machines }
      | Ast.Def_module m -> scope m.name m.members (add Module m.name env)
      | Ast.Def_interface i ->
          let env = add Interface i.name env in
          { env with interfaces = SMap.add i.name.data i env.interfaces }
      | Ast.Def_module_template _ | Ast.Def_system _ | Ast.Spec_loc _
      | Ast.Spec_include _ | Ast.Spec_template_expand _ ->
          env)
    empty_tu_env members

(* A state machine with a body also defines the enum of its states. *)
and sm_scope ~path (sm : Ast.def_state_machine) =
  match sm.members with
  | None -> empty_tu_env
  | Some members ->
      let path = path ^ sm.name.data ^ "." in
      let state_enum =
        ([], { sm.name with data = Ast.Def_enum (state_enum sm) }, [])
      in
      build_env ~path (defs state_machine_def members @ [ state_enum ])

let build_tu_env members = build_env ~path:"" (merge_modules members)

let enter_module env name =
  match SMap.find_opt name env.modules with
  | Some child -> overlay_env ~parent:env ~child
  | None -> env

(* The scope that [member] opens, its kind, its name and its definitions: a
   module, a component or a state machine. *)
let sub_scope : Ast.module_member -> _ = function
  | Ast.Def_module m -> Some (Module, m.name, m.members)
  | Ast.Def_component c -> Some (Component, c.name, defs component_def c.members)
  | Ast.Def_state_machine { name; members = Some ms; _ } ->
      Some (State_machine, name, defs state_machine_def ms)
  | _ -> None

let in_scopes f ~scope env members =
  let rec go ~scope ~path env members =
    List.concat_map
      (fun ann ->
        let n = Ast.unannotate ann in
        f ~scope ~path env n
        @
        match sub_scope n.Ast.data with
        | Some (kind, (id : Ast.ident Ast.node), members) ->
            go
              ~scope:(scope ^ "." ^ id.data)
              ~path:(path @ [ (kind, id.data) ])
              (enter_module env id.data) members
        | None -> [])
      members
  in
  go ~scope ~path:[] env members

let qualified path name = String.concat "." (List.map snd path @ [ name ])

(* [find env field qi] is the definition of [qi] in the maps that [field]
   selects, with the environment that resolves the names it uses. The first
   identifier is searched in all the enclosing modules, or only at the top
   level if [qi] is absolute, and each other one only in the module before
   it. *)
let find env field (qi : Ast.qual_ident) =
  let rec walk ~scope env = function
    | [] -> None
    | [ (id : Ast.ident Ast.node) ] ->
        Option.map (fun x -> (scope, x)) (SMap.find_opt id.data (field env))
    | id :: rest -> (
        match SMap.find_opt id.Ast.data env.modules with
        | Some sub ->
            walk ~scope:(overlay_env ~parent:scope ~child:sub) sub rest
        | None -> None)
  in
  let env = if Ast.is_absolute qi then root env else env in
  walk ~scope:env env (Ast.list_of_qual_ident qi)

(* Whether a definition of one kind hides those of another kind in the
   enclosing modules, because they share a name space. *)
let hides kind other =
  match (kind, other) with
  | Module, _ -> true
  | (Component | State_machine), (Type | Constant) -> true
  | Topology, Instance | Instance, Topology -> true
  | _ -> false

(* Whether [s] is in the name group of the kinds [want]. *)
let visible ~want s = List.mem s.kind want || List.exists (hides s.kind) want

(* [non_qualifier ~want env qi] is the innermost definition, in the name group
   of [want], of the qualifier that starts [qi], if it has no members. [qi]
   then names nothing. *)
let non_qualifier ~want env qi =
  match Ast.list_of_qual_ident qi with
  | (id : Ast.ident Ast.node) :: _ :: _ -> (
      let env = if Ast.is_absolute qi then root env else env in
      let symbols =
        Option.value ~default:[] (SMap.find_opt id.data env.symbols)
      in
      match List.find_opt (visible ~want) symbols with
      | Some { kind = Module | Component | State_machine; _ } | None -> None
      | Some _ as s -> s)
  | _ -> None

let symbol ?(want = []) env qi =
  if Option.is_some (non_qualifier ~want env qi) then None
  else
    match find env (fun env -> env.symbols) qi with
    | None | Some (_, []) -> None
    | Some (_, (first :: _ as symbols)) -> (
        match List.find_opt (visible ~want) symbols with
        | Some _ as s -> s
        | None -> Some first)

let resolve_symbol ?want env qi =
  Option.map (fun s -> (s.kind, s.loc)) (symbol ?want env qi)

let article kind =
  match (string_of_symbol_kind kind).[0] with
  | 'a' | 'e' | 'i' | 'o' | 'u' -> "an"
  | _ -> "a"

(* The error that [qi], resolved for [want], names no [what]. *)
let undefined ~want ~scope tu_env (qi : Ast.qual_ident Ast.node) what =
  let msg =
    match non_qualifier ~want tu_env qi.data with
    | Some s ->
        Fmt.str "invalid use of %s '%s': not a qualifier"
          (string_of_symbol_kind s.kind)
          s.full_name
    | None ->
        Fmt.str "undefined %s '%s'" what (Ast.string_of_qual_ident qi.data)
  in
  [ error ~sm_name:scope qi.loc msg ]

let check_symbol_as_type ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Type ] tu_env qi.data with
  | Some (Type, _) -> []
  | None -> undefined ~want:[ Type ] ~scope tu_env qi "type"
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a type"
             (Ast.string_of_qual_ident qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]

let check_symbol_as_topology ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Topology ] tu_env qi.data with
  | Some (Topology, _) -> []
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a topology"
             (Ast.string_of_qual_ident qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None -> undefined ~want:[ Topology ] ~scope tu_env qi "topology"

let is_builtin_port (qi : Ast.qual_ident) =
  match qi with Ast.Unqualified id -> id.data = "serial" | _ -> false

let check_symbol_as_port ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  if is_builtin_port qi.data then []
  else
    match resolve_symbol ~want:[ Port ] tu_env qi.data with
    | Some (Port, _) -> []
    | Some (Module, _) ->
        [
          error ~sm_name:scope qi.loc
            (Fmt.str "'%s' is a module, not a port"
               (Ast.string_of_qual_ident qi.data));
        ]
    | Some (kind, _) ->
        [
          error ~sm_name:scope qi.loc
            (Fmt.str "'%s' is %s %s, not a port"
               (Ast.string_of_qual_ident qi.data)
               (article kind)
               (string_of_symbol_kind kind));
        ]
    | None -> undefined ~want:[ Port ] ~scope tu_env qi "port"

let check_symbol_as_state_machine ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ State_machine ] tu_env qi.data with
  | Some (State_machine, _) -> []
  | Some (Module, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is a module, not a state machine"
             (Ast.string_of_qual_ident qi.data));
      ]
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a state machine"
             (Ast.string_of_qual_ident qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None -> undefined ~want:[ State_machine ] ~scope tu_env qi "state machine"

let check_symbol_as_interface ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Interface ] tu_env qi.data with
  | Some (Interface, _) -> []
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not an interface"
             (Ast.string_of_qual_ident qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None -> undefined ~want:[ Interface ] ~scope tu_env qi "interface"

let check_symbol_as_instance ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Instance; Topology ] tu_env qi.data with
  | Some ((Instance | Topology), _) -> []
  | Some (Module, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is a module, not a component instance"
             (Ast.string_of_qual_ident qi.data));
      ]
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a component instance"
             (Ast.string_of_qual_ident qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None ->
      undefined ~want:[ Instance; Topology ] ~scope tu_env qi
        "component instance"

let check_type_name ~scope tu_env (tn : Ast.type_name Ast.node) =
  match tn.data with
  | Ast.Qual qi -> check_symbol_as_type ~scope tu_env qi
  | _ -> []

let enum_has_constant (e : Ast.def_enum) name =
  List.exists
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      c.name.data = name)
    e.constants

(* Whether [qi] names a symbol or the constant of an enum, or a prefix of it a
   constant whose value has the members that the rest selects. *)
let any_prefix_resolves env qi =
  let enum_constant q (id : Ast.ident Ast.node) =
    match find env (fun env -> env.types) q with
    | Some (_, Enum_def e) -> Some (enum_has_constant e id.data)
    | _ -> None
  in
  let rec prefix = function
    | Ast.Unqualified _ | Ast.Absolute _ -> false
    | Ast.Qualified (q, id) -> (
        match enum_constant q.data id with
        | Some found -> found
        | None -> (
            match resolve_symbol ~want:[ Constant ] env q.data with
            | Some (Constant, _) -> true
            | _ -> prefix q.data))
  in
  Option.is_some (resolve_symbol env qi) || prefix qi

(* The first name of [qi] that is not defined, as fpp-check reports it. *)
let rec undefined_at env = function
  | Ast.Qualified (q, id) ->
      if Option.is_some (resolve_symbol env q.data) then id.loc
      else undefined_at env q.data
  | Ast.Unqualified (id : Ast.ident Ast.node) | Ast.Absolute id -> id.loc

let rec check_names ~scope env (e : Ast.expr Ast.node) =
  let names = check_names ~scope env in
  match (Ast.qual_ident_of_expr e, e.data) with
  | Some qi, _ ->
      if any_prefix_resolves env qi then []
      else
        let dot = if Ast.is_absolute qi then "." else "" in
        [
          errorf ~sm_name:scope (undefined_at env qi) "undefined symbol '%s%s'"
            dot
            (Ast.string_of_qual_ident qi);
        ]
  | None, Ast.Sizeof tn -> check_type_names ~scope env tn
  | None, (Ast.Paren inner | Ast.Unop (_, inner) | Ast.Dot (inner, _)) ->
      names inner
  | None, (Ast.Binop (l, _, r) | Ast.Subscript (l, r)) -> names l @ names r
  | None, Ast.Array es -> List.concat_map names es
  | None, Ast.Struct ms ->
      List.concat_map
        (fun (m : Ast.struct_member Ast.node) -> names m.data.value)
        ms
  | None, (Ast.Literal _ | Ast.Ident _ | Ast.Absolute_ident _) -> []

and check_type_names ~scope env (tn : Ast.type_name Ast.node) =
  check_type_name ~scope env tn @ check_size_names ~scope env tn

and check_size_names ~scope env (tn : Ast.type_name Ast.node) =
  match tn.data with Ast.String (Some e) -> check_names ~scope env e | _ -> []

type eval_result =
  | Int of int
  | Float of float
  | String of string
  | Bool of bool
  | Enum of { name : string; at : Ast.loc; value : int }
  | Array of eval_result list
  | Struct of (string * eval_result) list
  | Unknown

let rec untyped = function
  | Enum { value; _ } -> Int value
  | Array vs -> Array (List.map untyped vs)
  | Struct ms -> Struct (List.map (fun (name, v) -> (name, untyped v)) ms)
  | (Int _ | Float _ | String _ | Bool _ | Unknown) as v -> v

let eval_dot_access ~scope v field diags =
  match v with
  | Struct members -> (
      match List.assoc_opt field.Ast.data members with
      | Some v -> (v, diags)
      | None ->
          ( Unknown,
            diags
            @ [
                error ~sm_name:scope field.loc
                  (Fmt.str "struct has no member '%s'" field.data);
              ] ))
  | Int _ | Float _ | String _ | Bool _ | Enum _ ->
      ( Unknown,
        diags
        @ [
            error ~sm_name:scope field.loc
              "cannot access member of non-struct expression";
          ] )
  | _ -> (Unknown, diags)

(* The type of a value, as far as the value tells it: [Any] when it cannot. *)
type value_type =
  | Integer
  | F64
  | Bool_type
  | String_type
  | Enum_type of { name : string; at : Ast.loc }
  | Array_type of int * value_type
  | Struct_type of (string * value_type) list
  | Any

let rec pp_value_type ppf = function
  | Integer -> Fmt.string ppf "Integer"
  | F64 -> Fmt.string ppf "F64"
  | Bool_type -> Fmt.string ppf "bool"
  | String_type -> Fmt.string ppf "string"
  | Enum_type { name; _ } -> Fmt.pf ppf "enum %s" name
  | Array_type (n, t) -> Fmt.pf ppf "[%d] %a" n pp_value_type t
  | Struct_type ms ->
      let pp_member ppf (name, t) = Fmt.pf ppf "%s: %a" name pp_value_type t in
      Fmt.pf ppf "{ %a }" Fmt.(list ~sep:(any ", ") pp_member) ms
  | Any -> Fmt.string ppf "?"

let is_scalar = function
  | Array_type _ | Struct_type _ -> false
  | Integer | F64 | Bool_type | String_type | Enum_type _ | Any -> true

(* The common type of [a] and [b], by the rules of the FPP specification. *)
let rec common a b =
  let ( let* ) = Option.bind in
  match (a, b) with
  | Any, t | t, Any -> Some t
  | Enum_type { at; _ }, Enum_type { at = at'; _ } when at = at' -> Some a
  | Enum_type _, t | t, Enum_type _ -> common Integer t
  | (Integer | F64), (Integer | F64) ->
      Some (if a = F64 || b = F64 then F64 else Integer)
  | Bool_type, Bool_type -> Some Bool_type
  | String_type, String_type -> Some String_type
  | Array_type (n, t1), Array_type (m, t2) ->
      if n <> m then None
      else
        let* t = common t1 t2 in
        Some (Array_type (n, t))
  | Array_type (n, t), s | s, Array_type (n, t) ->
      if not (is_scalar s) then None
      else
        let* t = common s t in
        Some (Array_type (n, t))
  | Struct_type m1, Struct_type m2 ->
      let member (name, t1) =
        match List.assoc_opt name m2 with
        | Some t2 -> Option.map (fun t -> (name, t)) (common t1 t2)
        | None -> Some (name, t1)
      in
      let only2 =
        List.filter (fun (name, _) -> not (List.mem_assoc name m1)) m2
      in
      let ms = List.map member m1 in
      if List.mem None ms then None
      else Some (Struct_type (List.filter_map Fun.id ms @ only2))
  | Struct_type ms, s | s, Struct_type ms ->
      let member (name, t) = Option.map (fun t -> (name, t)) (common s t) in
      let ms = List.map member ms in
      if (not (is_scalar s)) || List.mem None ms then None
      else Some (Struct_type (List.filter_map Fun.id ms))
  | _ -> None

(* The common type of [ts], or the first pair of types that has none, with the
   index of the first one. *)
let common_list ts =
  let rec go acc i = function
    | [] -> Ok acc
    | t :: rest -> (
        match common acc t with
        | Some acc -> go acc (i + 1) rest
        | None -> Error (acc, t, i - 1))
  in
  match ts with [] -> Ok Any | t :: rest -> go t 1 rest

let rec value_type = function
  | Int _ -> Integer
  | Float _ -> F64
  | Bool _ -> Bool_type
  | String _ -> String_type
  | Enum { name; at; _ } -> Enum_type { name; at }
  | Array vs -> (
      match common_list (List.map value_type vs) with
      | Ok t -> Array_type (List.length vs, t)
      | Error _ -> Any)
  | Struct ms ->
      Struct_type (List.map (fun (name, v) -> (name, value_type v)) ms)
  | Unknown -> Any

(* [a[i]]: the type of the stem is checked before the index. *)
let eval_subscript_access ~scope arr_val idx_val arr_loc idx_loc diags =
  match (arr_val, idx_val) with
  | (Int _ | Float _ | String _ | Bool _ | Enum _ | Struct _), _ ->
      ( Unknown,
        diags
        @ [
            errorf ~sm_name:scope arr_loc "%a is not an array type"
              pp_value_type (value_type arr_val);
          ] )
  | _, (Bool _ | String _) ->
      ( Unknown,
        diags
        @ [
            error ~sm_name:scope idx_loc
              "array index must be a numeric expression";
          ] )
  | Array elts, (Int n | Enum { value = n; _ }) ->
      if n < 0 then
        ( Unknown,
          diags
          @ [
              error ~sm_name:scope idx_loc
                (Fmt.str "array index %d is negative" n);
            ] )
      else if n >= List.length elts then
        ( Unknown,
          diags
          @ [
              error ~sm_name:scope idx_loc
                (Fmt.str "array index %d is out of bounds (length %d)" n
                   (List.length elts));
            ] )
      else (List.nth elts n, diags)
  | _ -> (Unknown, diags)

(* Whether the type [tn] names in [env] is displayable, so that it has a
   known size: an abstract type, and a type that contains one, is not. A
   type that names nothing is reported elsewhere. *)
let rec displayable ~visited env (tn : Ast.type_name) =
  match tn with
  | Ast.Bool | Ast.Int _ | Ast.Float _ | Ast.String _ -> true
  | Ast.Qual qi -> (
      match find env (fun env -> env.types) qi.data with
      | None -> true
      | Some (env, def) -> (
          match def with
          | Abstract_def -> false
          | Alias_def t ->
              List.memq t visited
              || displayable ~visited:(t :: visited) env t.data
          | Array_def a -> displayable ~visited env a.elt_type.data
          | Struct_def s ->
              List.for_all
                (fun ann ->
                  let m : Ast.struct_type_member =
                    (Ast.unannotate ann).Ast.data
                  in
                  displayable ~visited env m.type_.data)
                s.members
          | Enum_def _ -> true))

(* [v] promoted to the shape of the array value [shape], as an element of an
   array expression is promoted to the common type of the elements: a scalar
   becomes an array of copies of itself. *)
let rec promote shape v =
  match (shape, v) with
  | Array shape, (Int _ | Float _ | Bool _ | String _ | Enum _) ->
      Array (List.map (fun s -> promote s v) shape)
  | Array shape, Array vs when List.compare_lengths shape vs = 0 ->
      Array (List.map2 promote shape vs)
  | _ -> v

let eval_visiting = Hashtbl.create 16

(* Spec: in the body of an enum, the name of one of its constants refers to
   it. *)
let rec in_enum (e : Ast.def_enum) (x : Ast.expr Ast.node) =
  let sub = in_enum e in
  let data : Ast.expr =
    match x.data with
    | Ident id when enum_has_constant e id.data ->
        Dot ({ x with data = Ident { e.name with loc = id.loc } }, id)
    | (Ident _ | Absolute_ident _ | Literal _ | Sizeof _) as d -> d
    | Paren i -> Paren (sub i)
    | Unop (op, i) -> Unop (op, sub i)
    | Binop (l, op, r) -> Binop (sub l, op, sub r)
    | Array es -> Array (List.map sub es)
    | Struct ms ->
        Struct
          (List.map
             (fun (m : Ast.struct_member Ast.node) ->
               { m with data = { m.data with value = sub m.data.value } })
             ms)
    | Subscript (a, i) -> Subscript (sub a, sub i)
    | Dot (i, f) -> Dot (sub i, f)
  in
  { x with data }

(* [n << s] or [n >> s]: integer or enum operands and an amount in [0, 255].
   A result past the range of [int] is unknown. *)
let eval_shift ~scope op ((l : Ast.expr Ast.node), lv)
    ((r : Ast.expr Ast.node), rv) diags =
  let operand (e : Ast.expr Ast.node) = function
    | Int _ | Enum _ | Unknown -> []
    | v ->
        [
          error ~sm_name:scope e.loc
            (Fmt.str "%a is not an integer or enum type" pp_value_type
               (value_type v));
        ]
  in
  match (lv, rv, operand l lv @ operand r rv) with
  | _, _, (_ :: _ as errs) -> (Unknown, diags @ errs)
  | _, (Int s | Enum { value = s; _ }), [] when s < 0 || s > 255 ->
      ( Unknown,
        diags
        @ [
            error ~sm_name:scope r.loc
              (Fmt.str "invalid shift amount %d: it must be in [0, 255]" s);
          ] )
  | (Int n | Enum { value = n; _ }), (Int s | Enum { value = s; _ }), [] -> (
      match op with
      | Ast.Rshift -> (Int (n asr min s (Sys.int_size - 1)), diags)
      | _ when s < Sys.int_size && (n lsl s) asr s = n -> (Int (n lsl s), diags)
      | _ -> (Unknown, diags))
  | _ -> (Unknown, diags)

(* An enum operand of an arithmetic operation converts to its value. *)
let eval_binop ~scope loc op ((_, lv) as l)
    (((re : Ast.expr Ast.node), rv) as r) diags =
  let arith int_op float_op =
    match (lv, rv) with
    | (Int a | Enum { value = a; _ }), (Int b | Enum { value = b; _ }) ->
        (Int (int_op a b), diags)
    | Float a, Float b -> (Float (float_op a b), diags)
    | (Int a | Enum { value = a; _ }), Float b ->
        (Float (float_op (Float.of_int a) b), diags)
    | Float a, (Int b | Enum { value = b; _ }) ->
        (Float (float_op a (Float.of_int b)), diags)
    | String _, _ | _, String _ ->
        ( Unknown,
          diags
          @ [
              error ~sm_name:scope loc
                "invalid arithmetic operation on string type";
            ] )
    | ((Bool _ | Array _ | Struct _) as v), _
    | _, ((Bool _ | Array _ | Struct _) as v) ->
        let what =
          match v with
          | Bool _ -> "bool"
          | Array _ -> "an array"
          | _ -> "a struct"
        in
        ( Unknown,
          diags
          @ [
              errorf ~sm_name:scope loc
                "cannot convert %s to a numeric or string type" what;
            ] )
    | Unknown, _ | _, Unknown -> (Unknown, diags)
  in
  match (op, lv, rv) with
  | Ast.Div, (Int _ | Float _ | Enum _), (Int 0 | Enum { value = 0; _ }) ->
      ( Unknown,
        diags @ [ error ~sm_name:scope re.loc "division by zero in constant" ]
      )
  | Ast.Add, String a, String b -> (String (a ^ b), diags)
  | Ast.Add, _, _ -> arith ( + ) ( +. )
  | Ast.Sub, _, _ -> arith ( - ) ( -. )
  | Ast.Mul, _, _ -> arith ( * ) ( *. )
  | Ast.Div, _, _ -> arith ( / ) ( /. )
  | (Ast.Lshift | Ast.Rshift), _, _ -> eval_shift ~scope op l r diags

let rec eval_typed ~scope tu_env (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Literal (Ast.Int s) -> (
      match int_of_string_opt s with
      | Some n -> (Int n, [])
      | None ->
          ( Unknown,
            [
              error ~sm_name:scope e.loc
                (Fmt.str "integer literal '%s' out of range" s);
            ] ))
  | Ast.Literal (Ast.Float s) -> (
      match float_of_string_opt s with
      | Some f -> (Float f, [])
      | None -> (Unknown, []))
  | Ast.Literal (Ast.String s) -> (String s, [])
  | Ast.Literal (Ast.Bool b) -> (Bool b, [])
  | Ast.Paren inner -> eval_typed ~scope tu_env inner
  | Ast.Sizeof t -> (
      match t.data with
      | Bool | Int (I8 | U8) -> (Int 1, [])
      | Int (I16 | U16) -> (Int 2, [])
      | Int (I32 | U32) | Float F32 -> (Int 4, [])
      | Int (I64 | U64) | Float F64 -> (Int 8, [])
      | String _ -> (Unknown, [])
      | Qual qi when not (displayable ~visited:[] tu_env t.data) ->
          ( Unknown,
            [
              errorf ~sm_name:scope t.loc
                "size of type '%s' is not known: it is not displayable"
                (Ast.string_of_qual_ident qi.data);
            ] )
      | Qual _ -> (Unknown, []))
  | Ast.Unop (Ast.Minus, inner) -> (
      let v, diags = eval_typed ~scope tu_env inner in
      match v with
      | Int n | Enum { value = n; _ } -> (Int (-n), diags)
      | Float f -> (Float (-.f), diags)
      | Struct _ | Array _ ->
          ( Unknown,
            diags
            @ [
                error ~sm_name:scope e.loc
                  "cannot negate a struct or array expression";
              ] )
      | _ -> (Unknown, diags))
  | Ast.Binop (l, op, r) ->
      let lv, ld = eval_typed ~scope tu_env l in
      let rv, rd = eval_typed ~scope tu_env r in
      let diags = ld @ rd in
      eval_binop ~scope e.loc op (l, lv) (r, rv) diags
  | Ast.Ident _ | Ast.Absolute_ident _ -> (
      let qi = Ast.qual_ident_of_expr e in
      match Option.bind qi (find tu_env (fun env -> env.constants)) with
      | Some (env, c) -> (fst (eval_constant ~scope env c), [])
      | None -> (Unknown, []))
  | Ast.Array es -> (
      let vals, diags = List.split (List.map (eval_typed ~scope tu_env) es) in
      let diags =
        List.concat diags
        @
        match common_list (List.map value_type vals) with
        | Ok _ -> []
        | Error (a, b, i) ->
            [
              errorf ~sm_name:scope (List.nth es i).loc
                "cannot compute common type of %a and %a" pp_value_type a
                pp_value_type b;
            ]
      in
      match List.find_opt (function Array _ -> true | _ -> false) vals with
      | Some shape -> (Array (List.map (promote shape) vals), diags)
      | None -> (Array vals, diags))
  | Ast.Struct ms ->
      let vals, diags =
        List.split
          (List.map
             (fun (m : Ast.struct_member Ast.node) ->
               let v, diags = eval_typed ~scope tu_env m.data.value in
               ((m.data.name.data, v), diags))
             ms)
      in
      (Struct vals, List.concat diags)
  | Ast.Dot (inner, field) -> eval_qual_or_dot ~scope tu_env inner field
  | Ast.Subscript (arr, idx) ->
      let av, ad = eval_typed ~scope tu_env arr in
      let iv, id = eval_typed ~scope tu_env idx in
      eval_subscript_access ~scope av iv arr.loc idx.loc (ad @ id)

and eval_constant ~scope tu_env (c : Ast.def_constant) =
  let key = c.name.loc in
  if Hashtbl.mem eval_visiting key then (Unknown, [])
  else (
    Hashtbl.replace eval_visiting key ();
    let r = eval_typed ~scope tu_env c.value in
    Hashtbl.remove eval_visiting key;
    r)

and eval_qual_or_dot ~scope tu_env inner field =
  (* [x.a] names the constant [a] of [x] first, then the constant [a] of the
     enum [x], then the member [a] of the value [x]. *)
  let prefix = Ast.qual_ident_of_expr inner in
  let qual_result =
    Option.bind prefix (fun q ->
        let qi = Ast.Qualified ({ inner with data = q }, field) in
        Option.map
          (fun (env, c) -> eval_constant ~scope env c)
          (find tu_env (fun env -> env.constants) qi))
  in
  (* [E.c], a constant of the enum [E]: its value, or the one before plus one *)
  let enum_result () =
    Option.bind prefix (fun q ->
        Option.bind
          (find tu_env (fun env -> env.enums) q)
          (fun (env, (e : Ast.def_enum)) ->
            let rec go prev = function
              | [] -> None
              | ann :: rest -> (
                  let c : Ast.def_enum_constant =
                    (Ast.unannotate ann).Ast.data
                  in
                  let v =
                    match c.Ast.value with
                    | Some _ when Hashtbl.mem eval_visiting c.name.loc -> None
                    | Some x -> (
                        Hashtbl.replace eval_visiting c.name.loc ();
                        let v = eval_typed ~scope env (in_enum e x) in
                        Hashtbl.remove eval_visiting c.name.loc;
                        match v with
                        | (Int n | Enum { value = n; _ }), _ -> Some n
                        | _ -> None)
                    | None -> Option.map succ prev
                  in
                  if c.name.data = field.Ast.data then
                    Option.map
                      (fun value ->
                        (Enum { name = e.name.data; at = e.name.loc; value }, []))
                      v
                  else match v with None -> None | v -> go v rest)
            in
            go (Some (-1)) e.constants))
  in
  match qual_result with
  | Some r -> r
  | None -> (
      match enum_result () with
      | Some r -> r
      | None ->
          let v, diags = eval_typed ~scope tu_env inner in
          eval_dot_access ~scope v field diags)

let eval_expr ~scope tu_env e =
  let v, diags = eval_typed ~scope tu_env e in
  (untyped v, diags)

let check_expr ~scope tu_env (e : Ast.expr Ast.node) =
  let _, diags = eval_expr ~scope tu_env e in
  diags

let check_numeric_expr ~scope tu_env (e : Ast.expr Ast.node) what =
  let v, diags = eval_expr ~scope tu_env e in
  match v with
  | String _ ->
      diags
      @ [
          error ~sm_name:scope e.loc
            (Fmt.str "%s must be a numeric expression" what);
        ]
  | Bool _ ->
      diags
      @ [
          error ~sm_name:scope e.loc
            (Fmt.str "%s must be a numeric expression" what);
        ]
  | _ -> diags

let check_nonneg_id ~scope tu_env (e : Ast.expr Ast.node) what =
  let v, diags = eval_expr ~scope tu_env e in
  match v with
  | Int n when n < 0 ->
      diags
      @ [ error ~sm_name:scope e.loc (Fmt.str "%s must be non-negative" what) ]
  | String _ ->
      diags
      @ [
          error ~sm_name:scope e.loc
            (Fmt.str "%s must be a numeric expression" what);
        ]
  | _ -> diags

(* Whether a value of type [t] converts to the type [tn] in [env]. A value
   or a type that does not tell, such as an abstract type, converts. An enum
   value converts to a numeric type, and only its own enum accepts it. *)
let rec converts ~visited env t (tn : Ast.type_name) =
  match (t, tn) with
  | Any, _ -> true
  | (Integer | F64 | Enum_type _), (Ast.Int _ | Ast.Float _) -> true
  | Bool_type, Ast.Bool -> true
  | String_type, Ast.String _ -> true
  | _, Ast.Qual qi -> (
      match find env (fun env -> env.types) qi.data with
      | Some (env, def) -> converts_def ~visited env t def
      | None -> true)
  | _ -> false

(* Whether a value of type [t] converts to the type that [def] defines in
   [env]. A member of a struct converts to its type, whatever its size. *)
and converts_def ~visited env t = function
  | Alias_def target ->
      List.memq target visited
      || converts ~visited:(target :: visited) env t target.data
  | Array_def a -> (
      let size =
        match eval_expr ~scope:"" env a.size with
        | Int n, _ -> Some n
        | _ -> None
      in
      match t with
      | Array_type (n, t) ->
          Option.fold ~none:true ~some:(( = ) n) size
          && converts ~visited env t a.elt_type.data
      | Struct_type _ -> false
      | _ -> converts ~visited env t a.elt_type.data)
  | Struct_def s -> (
      let members =
        List.map
          (fun ann : Ast.struct_type_member -> (Ast.unannotate ann).Ast.data)
          s.members
      in
      let member name =
        List.find_opt
          (fun (m : Ast.struct_type_member) -> m.name.data = name)
          members
      in
      match t with
      | Struct_type ms ->
          List.for_all
            (fun (name, t) ->
              match member name with
              | Some m -> converts ~visited env t m.type_.data
              | None -> false)
            ms
      | Array_type _ -> false
      | _ ->
          List.for_all
            (fun (m : Ast.struct_type_member) ->
              converts ~visited env t m.type_.data)
            members)
  | Enum_def e -> (
      match t with
      | Enum_type { at; _ } -> at = e.name.loc
      | Array_type _ | Struct_type _ | Integer | F64 | Bool_type | String_type
        ->
          false
      | Any -> true)
  | Abstract_def -> true

let check_default ~scope env def (e : Ast.expr Ast.node) =
  let t = value_type (fst (eval_typed ~scope env e)) in
  if converts_def ~visited:[] env t def then []
  else
    let what =
      match def with
      | Array_def a -> "array " ^ a.name.data
      | Struct_def s -> "struct " ^ s.name.data
      | Enum_def e -> "enum " ^ e.name.data
      | Abstract_def | Alias_def _ -> "its type"
    in
    [
      error ~sm_name:scope e.loc
        (Fmt.str "cannot convert %a to %s" pp_value_type t what);
    ]

let check_converts ~scope env (e : Ast.expr Ast.node)
    (tn : Ast.type_name Ast.node) =
  let v, diags = eval_typed ~scope env e in
  let t = value_type v in
  if converts ~visited:[] env t tn.data then diags
  else
    diags
    @ [
        errorf ~sm_name:scope e.loc "cannot convert %a to %a" pp_value_type t
          Print.pp_type_name tn.data;
      ]

let displayable env tn = displayable ~visited:[] env tn

let check_array_expr ~scope tu_env (e : Ast.expr Ast.node) =
  let _, diags = eval_expr ~scope tu_env e in
  match e.data with
  | Ast.Array [] -> [ error ~sm_name:scope e.loc "empty array expression" ]
  | _ -> diags

let check_struct_expr_dupes ~scope (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Struct ms ->
      let seen = Hashtbl.create 8 in
      let diags = ref [] in
      List.iter
        (fun (m : Ast.struct_member Ast.node) ->
          let name = m.data.name.data in
          match Hashtbl.find_opt seen name with
          | Some _ ->
              diags :=
                error ~sm_name:scope m.data.name.loc
                  (Fmt.str "duplicate member '%s' in struct expression" name)
                :: !diags
          | None -> Hashtbl.replace seen name true)
        ms;
      List.rev !diags
  | _ -> []

let resolve_alias env (tn : Ast.type_name) =
  let rec go visited env (tn : Ast.type_name) =
    match tn with
    | Ast.Qual qi -> (
        match find env (fun env -> env.types) qi.data with
        | Some (_, Alias_def target) when List.memq target visited -> tn
        | Some (env, Alias_def target) -> go (target :: visited) env target.data
        | _ -> tn)
    | _ -> tn
  in
  go [] env tn

let is_integer_type (tn : Ast.type_name) =
  match tn with Ast.Int _ -> true | _ -> false

let is_integer_type_resolved env (tn : Ast.type_name Ast.node) =
  match resolve_alias env tn.data with Ast.Int _ -> true | _ -> false

type format_field = Default | Integer | Rational of int option

let format_fields s =
  let len = String.length s in
  let rec text i acc =
    if i >= len then Ok (List.rev acc)
    else
      match s.[i] with
      | '{' when i + 1 < len && s.[i + 1] = '{' -> text (i + 2) acc
      | '}' when i + 1 < len && s.[i + 1] = '}' -> text (i + 2) acc
      | '{' -> field (i + 1) acc
      | '}' -> Error "unmatched '}'"
      | _ -> text (i + 1) acc
  and field i acc =
    match String.index_from_opt s i '}' with
    | None -> Error "unclosed '{'"
    | Some j -> (
        let spec = String.sub s i (j - i) in
        let rational precision = function
          | 'e' | 'f' | 'g' -> Ok (Rational precision)
          | _ -> Error "invalid replacement field"
        in
        let f =
          match spec with
          | "" -> Ok Default
          | "c" | "d" | "x" | "o" -> Ok Integer
          | "e" | "f" | "g" -> Ok (Rational None)
          | _ when String.length spec >= 3 && spec.[0] = '.' ->
              let digits = String.sub spec 1 (String.length spec - 2) in
              let all_digits = String.for_all (fun c -> c >= '0' && c <= '9') in
              if not (all_digits digits) then Error "invalid replacement field"
              else
                let n =
                  Option.value (int_of_string_opt digits) ~default:max_int
                in
                rational (Some n) spec.[String.length spec - 1]
          | _ -> Error "invalid replacement field"
        in
        match f with Ok f -> text (j + 1) (f :: acc) | Error _ as e -> e)
  in
  text 0 []

let max_precision = 100

let check_format ~scope env (fmt : string Ast.node) args =
  let err fmt' =
    errorf ~sm_name:scope fmt.loc ("invalid format string: " ^^ fmt')
  in
  match format_fields fmt.data with
  | Error msg -> [ err "%s" msg ]
  | Ok fields when List.length fields < List.length args ->
      [ err "missing replacement field" ]
  | Ok fields when List.length fields > List.length args ->
      [ err "too many replacement fields" ]
  | Ok fields ->
      List.concat_map
        (fun (field, (t : Ast.type_name Ast.node)) ->
          let name () = Fmt.str "%a" Print.pp_type_name t.data in
          match (field, resolve_alias env t.data) with
          | _, Ast.Qual qi
            when Option.is_none (find env (fun e -> e.types) qi.data) ->
              []
          | Default, _ | Integer, Ast.Int _ -> []
          | Integer, _ -> [ err "%s is not an integer type" (name ()) ]
          | Rational (Some n), _ when n > max_precision ->
              [ err "precision value %d is out of range" n ]
          | Rational _, Ast.Float _ -> []
          | Rational _, _ -> [ err "%s is not a floating-point type" (name ()) ])
        (List.combine fields args)

let component env (qi : Ast.qual_ident Ast.node) =
  Option.map snd (find env (fun env -> env.components) qi.data)

let interface env qi = Option.map snd (find env (fun env -> env.interfaces) qi)
