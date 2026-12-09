open Check_env

type group = Ast.group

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
  | Template
  | System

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
  | Template -> "module template"
  | System -> "system"

type type_def =
  | Abstract_def
  | Alias_def of Ast.type_name Ast.node
  | Array_def of Ast.def_array
  | Enum_def of Ast.def_enum
  | Struct_def of Ast.def_struct

type def =
  | Type_def of type_def
  | Constant_def of Ast.def_constant
  | Enum_constant_def of Ast.def_enum * Ast.def_enum_constant
  | Port_def of Ast.def_port
  | Component_def of Ast.def_component
  | Instance_def of Ast.def_component_instance
  | Topology_def of Ast.def_topology
  | State_machine_def of Ast.def_state_machine
  | Module_def
  | Interface_def of Ast.def_interface
  | Template_def of Ast.def_module_template
  | System_def of Ast.def_system

type symbol = {
  name : string list;
  loc : Ast.loc;
  def : def;
  members : scope option;
}

and scope = symbol list SMap.t

(* The scopes around a point, innermost first: the last one is the top
   level. *)
type tu_env = scope list

let kind s =
  match s.def with
  | Type_def _ -> Type
  | Constant_def _ | Enum_constant_def _ -> Constant
  | Port_def _ -> Port
  | Component_def _ -> Component
  | Instance_def _ -> Instance
  | Topology_def _ -> Topology
  | State_machine_def _ -> State_machine
  | Module_def -> Module
  | Interface_def _ -> Interface
  | Template_def _ -> Template
  | System_def _ -> System

let full_name s = String.concat "." s.name
let unqualified_name s = List.nth s.name (List.length s.name - 1)

(* As in fpp-check, a module is in every name group but the system one. *)
let groups : def -> group list = function
  | Type_def (Enum_def _) -> [ `Type; `Value ]
  | Type_def (Abstract_def | Alias_def _ | Array_def _ | Struct_def _) ->
      [ `Type ]
  | Constant_def _ | Enum_constant_def _ -> [ `Value ]
  | Port_def _ -> [ `Port ]
  | Component_def _ -> [ `Component; `State_machine; `Type; `Value ]
  | Instance_def _ | Topology_def _ -> [ `Instance ]
  | State_machine_def _ -> [ `State_machine; `Type; `Value ]
  | Module_def ->
      [
        `Component;
        `Instance;
        `Interface;
        `Port;
        `State_machine;
        `Template;
        `Type;
        `Value;
      ]
  | Interface_def _ -> [ `Interface ]
  | Template_def _ -> [ `Template ]
  | System_def _ -> [ `System ]

let use_group : symbol_kind -> group = function
  | Type -> `Type
  | Constant -> `Value
  | Port -> `Port
  | Component -> `Component
  | Instance | Topology -> `Instance
  | State_machine -> `State_machine
  | Interface -> `Interface
  | Template -> `Template
  | System -> `System
  | Module -> invalid_arg "Check_tu_env.use_group: a module has no use"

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

let opt f = Option.fold ~none:[] ~some:f
let each f l = List.concat_map (fun ann -> f (Ast.unannotate ann).Ast.data) l

let definition (m : Ast.module_member) =
  match (type_def m, m) with
  | Some (id, d), _ -> Some (id, Type_def d)
  | None, Def_constant c -> Some (c.name, Constant_def c)
  | None, Def_port p -> Some (p.name, Port_def p)
  | None, Def_component c -> Some (c.name, Component_def c)
  | None, Def_component_instance i -> Some (i.name, Instance_def i)
  | None, Def_topology t -> Some (t.name, Topology_def t)
  | None, Def_state_machine sm -> Some (sm.name, State_machine_def sm)
  | None, Def_module d -> Some (d.name, Module_def)
  | None, Def_interface i -> Some (i.name, Interface_def i)
  | None, Def_module_template t -> Some (t.name, Template_def t)
  | None, Def_system s -> Some (s.name, System_def s)
  | ( None,
      ( Def_abs_type _ | Def_alias_type _ | Def_array _ | Def_enum _
      | Def_struct _ | Spec_loc _ | Spec_include _ | Spec_template_expand _ ) )
    ->
      None

(* A state machine with a body also defines the enum of its states. *)
let state_machine_members (sm : Ast.def_state_machine) =
  match sm.members with
  | None -> []
  | Some members ->
      defs state_machine_def members
      @ [ ([], { sm.name with data = Ast.Def_enum (state_enum sm) }, []) ]

(* [scope] where [s] is also a definition of [id], the last one. *)
let add (id : Ast.ident Ast.node) s scope =
  let prev = Option.value ~default:[] (SMap.find_opt id.data scope) in
  SMap.add id.data (s :: prev) scope

(* The scope of the definitions [members] of the scope [path]. *)
let rec scope_of ~path members =
  List.fold_left
    (fun scope ann ->
      let m = (Ast.unannotate ann).Ast.data in
      match definition m with
      | None -> scope
      | Some (id, def) ->
          let name = path @ [ id.data ] in
          add id { name; loc = id.loc; def; members = body ~name m } scope)
    SMap.empty members

(* The scope of the body of [m], named [name], if [m] has one. *)
and body ~name : Ast.module_member -> scope option = function
  | Def_module m -> Some (scope_of ~path:name m.members)
  | Def_component c -> Some (scope_of ~path:name (defs component_def c.members))
  | Def_state_machine sm ->
      Some (scope_of ~path:name (state_machine_members sm))
  | Def_enum e ->
      Some
        (List.fold_left
           (fun scope ann ->
             let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
             let def = Enum_constant_def (e, c) in
             let name = name @ [ c.name.data ] in
             add c.name { name; loc = c.name.loc; def; members = None } scope)
           SMap.empty e.constants)
  | _ -> None

let build_tu_env members = [ scope_of ~path:[] (merge_modules members) ]

(* The body of the definition [name] of [scope], if it has one. *)
let body_of scope name =
  Option.bind (SMap.find_opt name scope) (List.find_map (fun s -> s.members))

let rec enter_path env = function
  | [] -> env
  | name :: rest -> (
      match env with
      | scope :: _ -> (
          match body_of scope name with
          | Some body -> enter_path (body :: env) rest
          | None -> env)
      | [] -> env)

let enter_module env name = enter_path env [ name ]

(* The scope that [member] opens, its kind, its name and its definitions: a
   module, a component or a state machine. *)
let sub_scope : Ast.module_member -> _ = function
  | Ast.Def_module m -> Some (`Module, m.name, m.members)
  | Ast.Def_component c ->
      Some (`Component, c.name, defs component_def c.members)
  | Ast.Def_state_machine { name; members = Some ms; _ } ->
      Some (`State_machine, name, defs state_machine_def ms)
  | _ -> None

let body ~scope env m =
  Option.map
    (fun (kind, (id : Ast.ident Ast.node), members) ->
      (scope @ [ (kind, id.data) ], enter_module env id.data, members))
    (sub_scope m)

let in_scopes f ~scope env members =
  let rec go ~scope env members =
    List.concat_map
      (fun ann ->
        let n = Ast.unannotate ann in
        f ~scope env n
        @
        match body ~scope env n.Ast.data with
        | Some (scope, env, members) -> go ~scope env members
        | None -> [])
      members
  in
  go ~scope env members

let qualified scope name = String.concat "." (List.map snd scope @ [ name ])

let state_machines members =
  in_scopes
    (fun ~scope _ (n : Ast.module_member Ast.node) ->
      match n.data with
      | Ast.Def_state_machine sm -> [ (qualified scope sm.name.data, sm) ]
      | _ -> [])
    ~scope:[] (build_tu_env members) members

let root env = match List.rev env with [] -> [] | top :: _ -> [ top ]

(* The last definition of [name] in [scope] that is in the name group [g]. *)
let lookup g scope name =
  Option.bind (SMap.find_opt name scope)
    (List.find_opt (fun s -> List.mem g (groups s.def)))

(* The definition of [name] in [g] in the innermost scope of [env] that has
   one, with the scopes around it. *)
let rec innermost g env name =
  match env with
  | [] -> None
  | scope :: outer -> (
      match lookup g scope name with
      | Some s -> Some (env, s)
      | None -> innermost g outer name)

type resolution =
  | Found of tu_env * symbol  (** The definition, with the scopes around it. *)
  | Undefined
  | Not_qualifier of symbol
      (** A qualifier names [symbol], which has no body. *)

let of_option = function Some (env, s) -> Found (env, s) | None -> Undefined

(* Spec: an identifier names the innermost definition of its name group, an
   absolute one the definition at the top level, and in [q.x], [q] names a
   definition of the name group of [q.x], whose body defines [x]. *)
let rec resolve g env : Ast.qual_ident -> _ = function
  | Ast.Unqualified id -> of_option (innermost g env id.data)
  | Ast.Absolute id -> of_option (innermost g (root env) id.data)
  | Ast.Qualified (q, id) -> (
      match resolve g env q.data with
      | (Undefined | Not_qualifier _) as r -> r
      | Found (_, ({ members = None; _ } as s)) -> Not_qualifier s
      | Found (env, { members = Some scope; _ }) ->
          of_option
            (Option.map (fun s -> (scope :: env, s)) (lookup g scope id.data)))

let named g env name =
  let rec go env = function
    | [] -> None
    | [ x ] -> (
        match env with
        | scope :: _ -> Option.map (fun s -> (env, s)) (lookup g scope x)
        | [] -> None)
    | x :: rest -> (
        match env with
        | scope :: _ ->
            Option.bind (body_of scope x) (fun body -> go (body :: env) rest)
        | [] -> None)
  in
  go (root env) name

let find g env qi =
  match resolve g env qi with
  | Found (env, s) -> Some (env, s)
  | Undefined | Not_qualifier _ -> None

let symbol g env qi = Option.map snd (find g env qi)

let full_name_of want env qi =
  match symbol (use_group want) env qi with
  | Some s when kind s = want -> Some (full_name s)
  | Some _ | None -> None

let article word =
  match word.[0] with 'a' | 'e' | 'i' | 'o' | 'u' -> "an" | _ -> "a"

(* A kind of symbol, after its article. *)
let pp_kind ppf kind =
  let word = string_of_symbol_kind kind in
  Fmt.pf ppf "%s %s" (article word) word

(* The first name of [qi] that [g] does not define, as fpp-check reports it:
   an absolute name is reported at its dot. *)
let rec undefined g env (qi : Ast.qual_ident Ast.node) =
  match qi.data with
  | Ast.Qualified (q, id) ->
      if Option.is_some (find g env q.data) then id else undefined g env q
  | Ast.Unqualified id -> id
  | Ast.Absolute id -> { id with loc = qi.loc }

(* The kinds of symbol that a use of [kind] accepts: a component instance can
   name a topology. *)
let accepted = function Instance -> [ Instance; Topology ] | kind -> [ kind ]

(* A use of [kind] looks [qi] up in the name group of [kind], as fpp-check
   does: a symbol of that group but of another kind is a misuse. *)
let check_symbol_as want ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  let g = use_group want in
  match resolve g tu_env qi.data with
  | Found (_, s) when List.mem (kind s) (accepted want) -> []
  | Found (_, s) ->
      [
        errorf ~scope qi.loc "'%s' is %a, not %a"
          (Ast.string_of_qual_ident qi.data)
          pp_kind (kind s) pp_kind want;
      ]
  | Not_qualifier s ->
      [
        errorf ~scope qi.loc "invalid use of %s '%s': not a qualifier"
          (string_of_symbol_kind (kind s))
          (full_name s);
      ]
  | Undefined ->
      let id = undefined g tu_env qi in
      [
        errorf ~scope id.loc "undefined %s '%s'"
          (string_of_symbol_kind want)
          id.data;
      ]

(* A name whose qualifier is a constant selects a member of its value, which
   its evaluation checks. *)
let check_use ~scope env : Ast.use -> _ = function
  | Name_use qi -> (
      match resolve `Value env qi.data with
      | Not_qualifier s when kind s = Constant -> []
      | _ -> check_symbol_as Constant ~scope env qi)
  | Type_use { data = Qual qi; _ } -> check_symbol_as Type ~scope env qi
  | Type_use _ -> []

let check_names ~scope env e =
  List.concat_map (check_use ~scope env) (Ast.expr_uses e)

let check_type_names ~scope env tn =
  List.concat_map (check_use ~scope env) (Ast.type_uses tn)

let enum_has_constant (e : Ast.def_enum) name =
  List.exists
    (fun ann ->
      let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
      c.name.data = name)
    e.constants

(* The type that [qi] names in [env], with the scopes around it. *)
let type_definition env qi =
  match find `Type env qi with
  | Some (env, { def = Type_def d; _ }) -> Some (env, d)
  | _ -> None

let resolve_alias env (tn : Ast.type_name) =
  let rec go visited env (tn : Ast.type_name) =
    match tn with
    | Ast.Qual qi -> (
        match type_definition env qi.data with
        | Some (env', Alias_def target) when not (List.memq target visited) ->
            go (target :: visited) env' target.data
        | _ -> (env, tn))
    | Ast.Bool | Ast.Int _ | Ast.Float _ | Ast.String _ -> (env, tn)
  in
  go [] env tn

type underlying =
  | Primitive of Ast.type_name
  | Defined of { env : tu_env; name : string list; def : type_def }
  | Unknown_type

let underlying_type ~visited env tn =
  match resolve_alias env tn with
  | _, ((Ast.Bool | Ast.Int _ | Ast.Float _ | Ast.String _) as tn) ->
      Primitive tn
  | env, Ast.Qual qi -> (
      match find `Type env qi.data with
      | Some (_, { def = Type_def (Alias_def _); _ }) -> Unknown_type
      | Some (env, { def = Type_def def; name; _ })
        when not (List.mem name visited) ->
          Defined { env; name; def }
      | Some _ | None -> Unknown_type)

type eval_result =
  | Int of int
  | Float of float
  | String of string
  | Bool of bool
  | Enum of { name : string; at : Ast.loc; value : int }
  | Array of eval_result list
  | Struct of (string * eval_result) list
  | Unknown

let min_int32 = -0x8000_0000
let max_int32 = 0x7FFF_FFFF

(* fpp-check converts a floating-point value to an integer as Java casts a
   double to an int: truncated toward zero, into the 32-bit range, and NaN to
   0. *)
let int_of_value = function
  | Int n | Enum { value = n; _ } -> Some n
  | Float f when Float.is_nan f -> Some 0
  | Float f ->
      Some
        (Float.to_int
           (Float.min (Float.of_int max_int32)
              (Float.max (Float.of_int min_int32) f)))
  | String _ | Bool _ | Array _ | Struct _ | Unknown -> None

let check_numeric ~scope loc what = function
  | Int _ | Float _ | Enum _ | Unknown -> []
  | Bool _ | String _ | Array _ | Struct _ ->
      [ errorf ~scope loc "%s must be a numeric expression" what ]

(* fpp-check reports an integer that a use does not allow as an invalid
   integer value, with the reason on a line of its own. *)
let invalid_integer ~scope loc value reason =
  [ errorf ~scope loc "invalid integer value %s: %s" value reason ]

let check_int32 ~scope loc n =
  if n < min_int32 || n > max_int32 then
    invalid_integer ~scope loc (Int.to_string n) "value out of range"
  else []

let check_nonnegative ~scope loc n =
  if n < 0 then
    invalid_integer ~scope loc (Int.to_string n) "value may not be negative"
  else []

(* The decimal digits of the value of the integer literal [s], however large
   it is. *)
let decimal s =
  let base, digits =
    if String.length s > 2 && (s.[1] = 'x' || s.[1] = 'X') then
      (16, String.sub s 2 (String.length s - 2))
    else (10, s)
  in
  (* [ds * base + d], with the decimal digits [ds] least significant first. *)
  let rec times_plus d = function
    | [] -> if d = 0 then [] else (d mod 10) :: times_plus (d / 10) []
    | x :: rest ->
        let v = (x * base) + d in
        (v mod 10) :: times_plus (v / 10) rest
  in
  let value =
    String.fold_left
      (fun ds c -> times_plus (int_of_string ("0x" ^ String.make 1 c)) ds)
      [] digits
  in
  match List.rev_map Int.to_string value with
  | [] -> "0"
  | ds -> String.concat "" ds

let check_string_size ~scope (e : Ast.expr Ast.node) n =
  if n >= 0 && n <= max_int32 then []
  else [ errorf ~scope e.loc "invalid string size %d" n ]

(* The integer [n] of [r] and the diagnostics of its evaluation, with those of
   [check n]: there is no integer when there is a diagnostic. *)
let checked check r =
  match r with
  | Some n, [] -> (
      match check n with [] -> (Some n, []) | diags -> (None, diags))
  | _, diags -> (None, diags)

let rec untyped = function
  | Enum { value; _ } -> Int value
  | Array vs -> Array (List.map untyped vs)
  | Struct ms -> Struct (List.map (fun (name, v) -> (name, untyped v)) ms)
  | (Int _ | Float _ | String _ | Bool _ | Unknown) as v -> v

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

let pp_type_name ppf : Ast.type_name -> unit = function
  | String _ -> Fmt.string ppf "string"
  | tn -> Print.pp_type_name ppf tn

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

(* [v.field], as fpp-check selects a member: a member that [v] has not is an
   error at [field] that names the type of [v]. *)
let eval_dot_access ~scope v (field : Ast.ident Ast.node) diags =
  let no_member what =
    ( Unknown,
      diags @ [ errorf ~scope field.loc "no member %s in %t" field.data what ]
    )
  in
  match v with
  | Struct members -> (
      match List.assoc_opt field.data members with
      | Some v -> (v, diags)
      | None -> no_member (fun ppf -> Fmt.string ppf "anonymous struct value"))
  | Int _ | Float _ | String _ | Bool _ | Enum _ | Array _ ->
      no_member (fun ppf ->
          Fmt.pf ppf "value of type %a" pp_value_type (value_type v))
  | Unknown -> (Unknown, diags)

(* [a[i]]: the type of the stem is checked before the index. *)
let eval_subscript_access ~scope arr_val idx_val arr_loc idx_loc diags =
  match (arr_val, idx_val) with
  | (Int _ | Float _ | String _ | Bool _ | Enum _ | Struct _), _ ->
      ( Unknown,
        diags
        @ [
            errorf ~scope arr_loc "%a is not an array type" pp_value_type
              (value_type arr_val);
          ] )
  | _, (Bool _ | String _ | Array _ | Struct _) ->
      (Unknown, diags @ check_numeric ~scope idx_loc "array index" idx_val)
  | Array elts, (Int n | Enum { value = n; _ }) ->
      let last = List.length elts - 1 in
      if n < 0 then (Unknown, diags @ check_nonnegative ~scope idx_loc n)
      else if n > last then
        ( Unknown,
          diags
          @ invalid_integer ~scope idx_loc (Int.to_string n)
              (Fmt.str "index value is not in the range [0, %d]" last) )
      else (List.nth elts n, diags)
  | _ -> (Unknown, diags)

let int_type : Ast.type_int -> [ `Signed | `Unsigned ] * int = function
  | I8 -> (`Signed, 8)
  | I16 -> (`Signed, 16)
  | I32 -> (`Signed, 32)
  | I64 -> (`Signed, 64)
  | U8 -> (`Unsigned, 8)
  | U16 -> (`Unsigned, 16)
  | U32 -> (`Unsigned, 32)
  | U64 -> (`Unsigned, 64)

let numeric : Ast.type_name -> _ = function
  | Ast.Int k -> Some (int_type k :> [ `Signed | `Unsigned | `Float ] * int)
  | Ast.Float F32 -> Some (`Float, 32)
  | Ast.Float F64 -> Some (`Float, 64)
  | Ast.Bool | Ast.String _ | Ast.Qual _ -> None

(* Whether the type [tn] names in [env] is displayable, so that it has a
   known size: an abstract type, and a type that contains one, is not. A
   type that names nothing or contains itself is reported elsewhere. *)
let rec displayable ~visited env (tn : Ast.type_name) =
  match underlying_type ~visited env tn with
  | Primitive _ | Unknown_type -> true
  | Defined { env; name; def } -> (
      let visited = name :: visited in
      match def with
      | Abstract_def -> false
      | Array_def a -> displayable ~visited env a.elt_type.data
      | Struct_def s ->
          List.for_all
            (fun ann ->
              let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
              displayable ~visited env m.type_.data)
            s.members
      | Alias_def _ | Enum_def _ -> true)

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

let enum_rep (e : Ast.def_enum) =
  Option.fold ~none:(Ast.Int I32) ~some:(fun (t : _ Ast.node) -> t.data) e.type_

(* Spec: in the body of an enum, the name of one of its constants refers to
   it. *)
let in_enum (e : Ast.def_enum) (x : Ast.expr Ast.node) =
  let m =
    {
      Ast.default_mapper with
      expr =
        (fun m x ->
          match x.data with
          | Ident id when enum_has_constant e id.data ->
              {
                x with
                data =
                  Dot ({ x with data = Ident { e.name with loc = id.loc } }, id);
              }
          | _ -> Ast.default_mapper.expr m x);
    }
  in
  m.expr m x

(* [n << s] or [n >> s]: integer or enum operands and an amount in [0, 255].
   A result past the range of [int] is unknown. *)
let eval_shift ~scope op ((l : Ast.expr Ast.node), lv)
    ((r : Ast.expr Ast.node), rv) diags =
  let operand (e : Ast.expr Ast.node) = function
    | Int _ | Enum _ | Unknown -> []
    | v ->
        [
          error ~scope e.loc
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
            error ~scope r.loc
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
          @ [ error ~scope loc "invalid arithmetic operation on string type" ]
        )
    | ((Bool _ | Array _ | Struct _) as v), _
    | _, ((Bool _ | Array _ | Struct _) as v) ->
        ( Unknown,
          diags
          @ [
              errorf ~scope loc "cannot convert %a to a numeric or string type"
                pp_value_type (value_type v);
            ] )
    | Unknown, _ | _, Unknown -> (Unknown, diags)
  in
  match (op, lv, rv) with
  | Ast.Div, (Int _ | Float _ | Enum _), (Int 0 | Enum { value = 0; _ }) ->
      (Unknown, diags @ [ error ~scope re.loc "division by zero in constant" ])
  | Ast.Add, String a, String b -> (String (a ^ b), diags)
  | Ast.Add, _, _ -> arith ( + ) ( +. )
  | Ast.Sub, _, _ -> arith ( - ) ( -. )
  | Ast.Mul, _, _ -> arith ( * ) ( *. )
  | Ast.Div, _, _ -> arith ( / ) ( /. )
  | (Ast.Lshift | Ast.Rshift), _, _ -> eval_shift ~scope op l r diags

type next_id = int option

let first_id = Some 0

let identifier next given =
  let id = Option.value given ~default:next in
  (id, Option.map succ id)

let rec eval_typed ~scope tu_env (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Literal (Ast.Int s) -> (
      match Ast.int_literal e with
      | Some n -> (Int n, [])
      | None ->
          ( Unknown,
            invalid_integer ~scope e.loc (decimal s) "value out of range" ))
  | Ast.Literal (Ast.Float s) -> (
      match float_of_string_opt s with
      | Some f -> (Float f, [])
      | None -> (Unknown, []))
  | Ast.Literal (Ast.String s) -> (String s, [])
  | Ast.Literal (Ast.Bool b) -> (Bool b, [])
  | Ast.Paren inner -> eval_typed ~scope tu_env inner
  | Ast.Sizeof t -> (
      match t.data with
      | Qual qi when not (displayable ~visited:[] tu_env t.data) ->
          ( Unknown,
            [
              errorf ~scope t.loc
                "size of type '%s' is not known: it is not displayable"
                (Ast.string_of_qual_ident qi.data);
            ] )
      | tn -> (
          match serialized_size tu_env tn with
          | Some n -> (Int n, [])
          | None -> (Unknown, [])))
  | Ast.Unop (Ast.Minus, inner) -> (
      let v, diags = eval_typed ~scope tu_env inner in
      match v with
      | Int n | Enum { value = n; _ } -> (Int (-n), diags)
      | Float f -> (Float (-.f), diags)
      | Struct _ | Array _ ->
          ( Unknown,
            diags
            @ [
                error ~scope e.loc "cannot negate a struct or array expression";
              ] )
      | _ -> (Unknown, diags))
  | Ast.Binop (l, op, r) ->
      let lv, ld = eval_typed ~scope tu_env l in
      let rv, rd = eval_typed ~scope tu_env r in
      let diags = ld @ rd in
      eval_binop ~scope e.loc op (l, lv) (r, rv) diags
  | Ast.Ident _ | Ast.Absolute_ident _ -> (
      match Option.bind (Ast.qual_ident_of_expr e) (find `Value tu_env) with
      | Some (env, { def = Constant_def c; _ }) -> (eval_constant env c, [])
      | _ -> (Unknown, []))
  | Ast.Array es -> (
      let vals, diags = List.split (List.map (eval_typed ~scope tu_env) es) in
      let diags =
        List.concat diags
        @
        match common_list (List.map value_type vals) with
        | Ok _ -> []
        | Error (a, b, i) ->
            [
              errorf ~scope (List.nth es i).loc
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

(* FPP spec "Serialized Sizes": the serialized size of the type [tn], named in
   [tu_env], if its sizes have values. A string type stores its length in the
   framework type [FwSizeStoreType], and has [FW_FIXED_LENGTH_STRING_SIZE]
   characters when it has no size. A type whose size is being computed has
   none, as it is in a cycle that {!Check_sym} reports. *)
and serialized_size tu_env (tn : Ast.type_name) =
  let framework = Ast.qual_ident_of_path Ast.dummy_loc in
  match tn with
  | Ast.Int _ | Ast.Float _ ->
      Option.map (fun (_, bits) -> bits / 8) (numeric tn)
  | Ast.Bool -> Some 1
  | Ast.String size ->
      let length =
        serialized_size tu_env
          (Ast.Qual (Ast.node Ast.dummy_loc (framework string_length_type)))
      in
      let chars =
        match size with
        | Some e -> fst (eval_string_size ~scope:[] tu_env e "string size")
        | None -> (
            match find `Value tu_env (framework string_size_default) with
            | Some (env, { def = Constant_def c; _ }) ->
                int_of_value (eval_constant env c)
            | _ -> None)
      in
      Option.bind length (fun l -> Option.map (( + ) l) chars)
  | Ast.Qual qi -> (
      match find `Type tu_env qi.data with
      | Some (env, { def = Type_def def; loc; _ })
        when not (Hashtbl.mem eval_visiting loc) ->
          Hashtbl.replace eval_visiting loc ();
          let size = type_def_size env def in
          Hashtbl.remove eval_visiting loc;
          size
      | _ -> None)

and type_def_size env = function
  | Abstract_def -> None
  | Alias_def t -> serialized_size env t.data
  | Array_def a ->
      Option.bind
        (fst (eval_array_size ~scope:[] env a.size "array size"))
        (fun n -> Option.map (( * ) n) (serialized_size env a.elt_type.data))
  | Enum_def e -> serialized_size env (enum_rep e)
  | Struct_def s ->
      List.fold_left
        (fun acc ann ->
          let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
          let n =
            Option.fold ~none:(Some 1)
              ~some:(fun e ->
                fst (eval_array_size ~scope:[] env e "array size"))
              m.size
          in
          match (acc, n, serialized_size env m.type_.data) with
          | Some acc, Some n, Some size -> Some (acc + (n * size))
          | _ -> None)
        (Some 0) s.members

and eval_numeric ~scope tu_env (e : Ast.expr Ast.node) what =
  let v, diags = eval_typed ~scope tu_env e in
  match diags @ check_numeric ~scope e.loc what v with
  | [] -> (int_of_value v, [])
  | diags -> (None, diags)

and eval_int32 ~scope tu_env (e : Ast.expr Ast.node) what =
  checked (check_int32 ~scope e.loc) (eval_numeric ~scope tu_env e what)

and eval_array_size ~scope tu_env (e : Ast.expr Ast.node) what =
  checked
    (fun n ->
      if n <= 0 then [ errorf ~scope e.loc "invalid array size %d" n ] else [])
    (eval_int32 ~scope tu_env e what)

and eval_string_size ~scope tu_env e what =
  checked (check_string_size ~scope e) (eval_numeric ~scope tu_env e what)

(* The value of the constant [c], of its type if it has one. Its errors are
   those of its definition, reported there, not at each use. *)
and eval_constant tu_env (c : Ast.def_constant) =
  let key = c.name.loc in
  if Hashtbl.mem eval_visiting key then Unknown
  else (
    Hashtbl.replace eval_visiting key ();
    let v, _ = eval_typed ~scope:[] tu_env c.value in
    Hashtbl.remove eval_visiting key;
    match c.type_ with
    | Some t -> of_type ~visited:[] tu_env t.data v
    | None -> v)

(* [v] as a value of the type [tn] of [env], as fpp-check converts a value to
   a type: for an array type, each element of an array is of the type of the
   elements, and a scalar is an array of copies of itself; for a struct type, a
   struct has each member of the type, of its type, with the default value of
   that type for one that it lacks, then those that the type does not have. *)
and of_type ~visited env tn v =
  match underlying_type ~visited env tn with
  | Defined { env; name; def } -> of_def ~visited:(name :: visited) env def v
  | Primitive _ | Unknown_type -> v

and of_def ~visited env def v =
  match (def, v) with
  | Array_def a, Array vs ->
      Array (List.map (of_type ~visited env a.elt_type.data) vs)
  | Array_def a, (Int _ | Float _ | Bool _ | String _ | Enum _) ->
      copies env a (of_type ~visited env a.elt_type.data v)
  | Struct_def s, Struct ms ->
      let member ann =
        let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
        let v =
          match List.assoc_opt m.name.data ms with
          | Some v -> of_type ~visited env m.type_.data v
          | None -> default_value ~visited env m.type_.data
        in
        (m.name.data, v)
      in
      let members = List.map member s.members in
      Struct
        (members @ List.filter (fun (n, _) -> not (List.mem_assoc n members)) ms)
  | (Abstract_def | Alias_def _ | Array_def _ | Enum_def _ | Struct_def _), _ ->
      v

(* The array of the type [a] of [env] whose elements are [elt], if its size has
   a value. *)
and copies env (a : Ast.def_array) elt =
  match fst (eval_array_size ~scope:[] env a.size "array size") with
  | Some n -> Array (List.init n (fun _ -> elt))
  | None -> elt

(* The default value of the type [tn] of [env]: that of its definition, of the
   type, or else zero, false, the empty string, the first constant of an enum,
   and an array or a struct of default values. *)
and default_value ~visited env tn =
  match underlying_type ~visited env tn with
  | Primitive (Ast.Int _) -> Int 0
  | Primitive (Ast.Float _) -> Float 0.
  | Primitive Ast.Bool -> Bool false
  | Primitive (Ast.String _) -> String ""
  | Primitive (Ast.Qual _) | Unknown_type -> Unknown
  | Defined { env; name; def } -> (
      let visited = name :: visited in
      let given e = fst (eval_typed ~scope:[] env e) in
      match def with
      | Array_def a -> (
          match a.default with
          | Some d -> of_def ~visited env def (given d)
          | None -> copies env a (default_value ~visited env a.elt_type.data))
      | Struct_def s ->
          of_def ~visited env def
            (match s.default with Some d -> given d | None -> Struct [])
      | Enum_def e -> (
          match (e.default, Seq.uncons (enum_values ~scope:[] env e)) with
          | Some d, _ -> given (in_enum e d)
          | None, Some ((_, Some value), _) ->
              Enum { name = e.name.data; at = e.name.loc; value }
          | None, _ -> Unknown)
      | Abstract_def | Alias_def _ -> Unknown)

(* [x.a] names the constant [a] of the definition [x], or else the member [a]
   of the value of [x]. *)
and eval_qual_or_dot ~scope tu_env inner field =
  let named =
    Option.bind (Ast.qual_ident_of_expr inner) (fun q ->
        find `Value tu_env (Ast.Qualified ({ inner with data = q }, field)))
  in
  match named with
  | Some (env, { def = Constant_def c; _ }) -> (eval_constant env c, [])
  | Some (env, { def = Enum_constant_def (e, c); _ }) -> (
      let value =
        Seq.find_map
          (fun ((d : Ast.def_enum_constant), v) ->
            if d.name.data = c.name.data then Some v else None)
          (enum_values ~scope env e)
      in
      match Option.join value with
      | Some value -> (Enum { name = e.name.data; at = e.name.loc; value }, [])
      | None -> (Unknown, []))
  | Some _ | None ->
      let v, diags = eval_typed ~scope tu_env inner in
      eval_dot_access ~scope v field diags

(* The values of the constants of [e], in [env], in their order, each
   computed when it is needed: its own, or the one after the one before it. *)
and enum_values ~scope env (e : Ast.def_enum) =
  let given (d : Ast.def_enum_constant) =
    match d.value with
    | Some _ when Hashtbl.mem eval_visiting d.name.loc -> Some None
    | Some x ->
        Hashtbl.replace eval_visiting d.name.loc ();
        let v = eval_typed ~scope env (in_enum e x) in
        Hashtbl.remove eval_visiting d.name.loc;
        Some (int_of_value (fst v))
    | None -> None
  in
  let rec from next constants () =
    match constants with
    | [] -> Seq.Nil
    | ann :: rest ->
        let d = (Ast.unannotate ann).Ast.data in
        let v, next = identifier next (given d) in
        Seq.Cons ((d, v), from next rest)
  in
  from first_id e.constants

let eval_expr ~scope tu_env e =
  let v, diags = eval_typed ~scope tu_env e in
  (untyped v, diags)

let port_size env (g : Ast.port_instance_general) =
  match g.size with
  | None -> Some 1
  | Some e -> fst (eval_array_size ~scope:[] env e "port array size")

let eval_id ~scope tu_env (e : Ast.expr Ast.node) what =
  checked (check_nonnegative ~scope e.loc) (eval_numeric ~scope tu_env e what)

let eval_nonneg_int32 ~scope tu_env (e : Ast.expr Ast.node) what =
  checked (check_nonnegative ~scope e.loc) (eval_int32 ~scope tu_env e what)

let eval_identifier ~scope tu_env next e what =
  let given, diags =
    match e with
    | None -> (None, [])
    | Some e ->
        let id, diags = eval_id ~scope tu_env e what in
        (Some id, diags)
  in
  (identifier next given, diags)

let check_numeric_expr ~scope tu_env e what =
  snd (eval_numeric ~scope tu_env e what)

let check_nonneg_id ~scope tu_env e what = snd (eval_id ~scope tu_env e what)

(* Whether a value of type [t] converts to the type [tn] in [env]. A value
   or a type that does not tell converts; no other value converts to an
   abstract type. An enum value converts to a numeric type, and only its own
   enum accepts it. *)
let rec converts ~visited env t (tn : Ast.type_name) =
  match (t, underlying_type ~visited env tn) with
  | Any, _ | _, Unknown_type -> true
  | (Integer | F64 | Enum_type _), Primitive (Ast.Int _ | Ast.Float _) -> true
  | Bool_type, Primitive Ast.Bool -> true
  | String_type, Primitive (Ast.String _) -> true
  | _, Primitive _ -> false
  | _, Defined { env; name; def } ->
      converts_def ~visited:(name :: visited) env t def

(* Whether a value of type [t] converts to the type that [def] defines in
   [env]. A member of a struct converts to its type, whatever its size. *)
and converts_def ~visited env t = function
  | Alias_def target -> converts ~visited env t target.data
  | Array_def a -> (
      let size = fst (eval_array_size ~scope:[] env a.size "array size") in
      match t with
      | Array_type (n, t) ->
          Option.fold ~none:true ~some:(( = ) n) size
          && converts ~visited env t a.elt_type.data
      | Struct_type _ -> false
      | _ -> converts ~visited env t a.elt_type.data)
  | Struct_def s ->
      converts_members ~visited env t
        (List.map
           (fun ann ->
             let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
             (m.name.data, m.type_.data))
           s.members)
  | Enum_def e -> (
      match t with
      | Enum_type { at; _ } -> at = e.name.loc
      | Array_type _ | Struct_type _ | Integer | F64 | Bool_type | String_type
        ->
          false
      | Any -> true)
  | Abstract_def -> false

(* Whether a value of type [t] converts to a struct type whose members are
   [members], each with its type in [env]: a struct value has some of them,
   each of which converts, and a scalar converts to each. *)
and converts_members ~visited env t members =
  match t with
  | Struct_type ms ->
      List.for_all
        (fun (name, t) ->
          match List.assoc_opt name members with
          | Some tn -> converts ~visited env t tn
          | None -> false)
        ms
  | Array_type _ -> false
  | _ -> List.for_all (fun (_, tn) -> converts ~visited env t tn) members

(* The type [tn] of [env] as fpp-check names it: an array, an enum or a struct
   by its kind and its name, another defined type by its name, and a primitive
   type by its keyword. *)
let pp_type env ppf (tn : Ast.type_name) =
  match tn with
  | Qual qi -> (
      match find `Type env qi.data with
      | Some (_, ({ def = Type_def def; _ } as s)) -> (
          let name = unqualified_name s in
          match def with
          | Array_def _ -> Fmt.pf ppf "array %s" name
          | Enum_def _ -> Fmt.pf ppf "enum %s" name
          | Struct_def _ -> Fmt.pf ppf "struct %s" name
          | Abstract_def | Alias_def _ -> Fmt.string ppf name)
      | _ -> pp_type_name ppf tn)
  | Bool | Int _ | Float _ | String _ -> pp_type_name ppf tn

let check_value_converts ?parameter ~scope env (e : Ast.expr Ast.node) v target
    =
  let t = value_type v in
  let ok, pp_target =
    match target with
    | `Type tn -> (converts ~visited:[] env t tn, fun ppf -> pp_type env ppf tn)
    | `Struct members ->
        let pp_member ppf (name, tn) =
          Fmt.pf ppf "%s: %a" name pp_type_name tn
        in
        ( converts_members ~visited:[] env t members,
          fun ppf ->
            Fmt.pf ppf "{ %a }" Fmt.(list ~sep:(any ", ") pp_member) members )
  in
  let pp_argument ppf =
    Option.iter
      (Fmt.pf ppf "invalid argument for template parameter '%s': ")
      parameter
  in
  if ok then []
  else
    [
      errorf ~scope e.loc "%tcannot convert %a to %t" pp_argument pp_value_type
        t pp_target;
    ]

let displayable env tn = displayable ~visited:[] env tn

let eval_constant_value ~scope tu_env (e : Ast.expr Ast.node) =
  let v, diags = eval_typed ~scope tu_env e in
  match e.data with
  | Ast.Array [] -> (v, [ error ~scope e.loc "empty array expression" ])
  | _ -> (v, diags)

let check_struct_expr_dupes ~scope (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Struct ms ->
      duplicates ~scope ~previous:"member"
        (List.map
           (fun (m : Ast.struct_member Ast.node) ->
             let name = m.data.name in
             ( name.data,
               name.loc,
               Fmt.str "duplicate member '%s' in struct expression" name.data ))
           ms)
  | _ -> []

let is_integer_type_resolved env (tn : Ast.type_name Ast.node) =
  match resolve_alias env tn.data with _, Ast.Int _ -> true | _ -> false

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
  let err fmt' = errorf ~scope fmt.loc ("invalid format string: " ^^ fmt') in
  match format_fields fmt.data with
  | Error msg -> [ err "%s" msg ]
  | Ok fields when List.length fields < List.length args ->
      [ err "missing replacement field" ]
  | Ok fields when List.length fields > List.length args ->
      [ err "too many replacement fields" ]
  | Ok fields ->
      List.concat_map
        (fun (field, (t : Ast.type_name Ast.node)) ->
          let name () = Fmt.str "%a" pp_type_name t.data in
          match (field, resolve_alias env t.data) with
          | _, (env, Ast.Qual qi)
            when Option.is_none (type_definition env qi.data) ->
              []
          | Default, _ | Integer, (_, Ast.Int _) -> []
          | Integer, _ -> [ err "%s is not an integer type" (name ()) ]
          | Rational (Some n), _ when n > max_precision ->
              [ err "precision value %d is out of range" n ]
          | Rational _, (_, Ast.Float _) -> []
          | Rational _, _ -> [ err "%s is not a floating-point type" (name ()) ])
        (List.combine fields args)

let component env (qi : Ast.qual_ident Ast.node) =
  match symbol `Component env qi.data with
  | Some { def = Component_def c; _ } -> Some c
  | _ -> None

let interface env qi =
  match symbol `Interface env qi with
  | Some { def = Interface_def i; _ } -> Some i
  | _ -> None

let interface_ports env qi =
  let rec go visited env qi =
    match find `Interface env qi with
    | Some (_, { def = Interface_def i; _ }) when List.memq i visited -> []
    | Some (env, { def = Interface_def i; _ }) ->
        List.concat_map
          (fun (pre, (n : Ast.interface_member Ast.node), post) ->
            match n.data with
            | Ast.Port_instance p -> [ (env, (pre, { n with data = p }, post)) ]
            | Ast.Import q -> go (i :: visited) env q.data)
          i.members
    | Some _ | None -> []
  in
  go [] env qi
