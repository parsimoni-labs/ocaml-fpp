(** Shared types and utilities for translation-unit-level checks.

    Provides the TU environment type, symbol resolution, expression evaluation,
    and other helpers used across the TU check modules. This module is internal
    to the [fpp] library. *)

open Check_env

(* ── Symbol kinds ──────────────────────────────────────────────────── *)

type symbol_kind =
  | Sk_type
  | Sk_constant
  | Sk_port
  | Sk_component
  | Sk_instance
  | Sk_topology
  | Sk_state_machine
  | Sk_module
  | Sk_interface

let string_of_symbol_kind = function
  | Sk_type -> "type"
  | Sk_constant -> "constant"
  | Sk_port -> "port"
  | Sk_component -> "component"
  | Sk_instance -> "component instance"
  | Sk_topology -> "topology"
  | Sk_state_machine -> "state machine"
  | Sk_module -> "module"
  | Sk_interface -> "interface"

(* ── TU environment ────────────────────────────────────────────────── *)

type symbol = { kind : symbol_kind; loc : Ast.loc; full_name : string }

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
  types : (symbol_kind * Ast.loc) SMap.t;
  alias_targets : Ast.type_name Ast.node SMap.t;
  enums : Ast.def_enum SMap.t;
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
    alias_targets = SMap.empty;
    enums = SMap.empty;
  }

(* ── Build TU environment ──────────────────────────────────────────── *)

(** Merge the parts of each module, which can be opened several times. *)
let rec merge_modules members =
  let parts = Hashtbl.create 16 in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Mod_def_module m ->
          Hashtbl.add parts m.module_name.data m.module_members
      | _ -> ())
    members;
  List.filter_map
    (fun ((pre, n, post) as member) ->
      match n.Ast.data with
      | Ast.Mod_def_module m -> (
          let name = m.module_name.data in
          match List.rev (Hashtbl.find_all parts name) with
          | [] -> None (* merged into an earlier part *)
          | all ->
              while Hashtbl.mem parts name do
                Hashtbl.remove parts name
              done;
              let module_members = merge_modules (List.concat all) in
              let data = Ast.Mod_def_module { m with module_members } in
              Some (pre, { n with data }, post))
      | _ -> Some member)
    members

let rec build_env ~path members =
  List.fold_left
    (fun env ann ->
      let add kind (id : Ast.ident Ast.node) env =
        let s = { kind; loc = id.loc; full_name = path ^ id.data } in
        let prev =
          Option.value ~default:[] (SMap.find_opt id.data env.symbols)
        in
        { env with symbols = SMap.add id.data (s :: prev) env.symbols }
      in
      let add_type (id : Ast.ident Ast.node) env =
        let env = add Sk_type id env in
        { env with types = SMap.add id.data (Sk_type, id.loc) env.types }
      in
      match (Ast.unannotate ann).Ast.data with
      | Ast.Mod_def_abs_type t -> add_type t.abs_name env
      | Ast.Mod_def_alias_type t ->
          let env = add_type t.alias_name env in
          let alias_targets =
            SMap.add t.alias_name.data t.alias_type env.alias_targets
          in
          { env with alias_targets }
      | Ast.Mod_def_array a -> add_type a.array_name env
      | Ast.Mod_def_enum e ->
          let env = add_type e.enum_name env in
          { env with enums = SMap.add e.enum_name.data e env.enums }
      | Ast.Mod_def_struct s -> add_type s.struct_name env
      | Ast.Mod_def_constant c ->
          let env = add Sk_constant c.const_name env in
          { env with constants = SMap.add c.const_name.data c env.constants }
      | Ast.Mod_def_port p ->
          let env = add Sk_port p.port_name env in
          { env with port_defs = SMap.add p.port_name.data p env.port_defs }
      | Ast.Mod_def_component c ->
          let env = add Sk_component c.comp_name env in
          { env with components = SMap.add c.comp_name.data c env.components }
      | Ast.Mod_def_component_instance i ->
          let env = add Sk_instance i.inst_name env in
          { env with instances = SMap.add i.inst_name.data i env.instances }
      | Ast.Mod_def_topology t ->
          let env = add Sk_topology t.topo_name env in
          { env with topologies = SMap.add t.topo_name.data t env.topologies }
      | Ast.Mod_def_state_machine sm ->
          let env = add Sk_state_machine sm.sm_name env in
          let state_machines = SMap.add sm.sm_name.data sm env.state_machines in
          { env with state_machines }
      | Ast.Mod_def_module m ->
          let env = add Sk_module m.module_name env in
          let name = m.module_name.data in
          let sub = build_env ~path:(path ^ name ^ ".") m.module_members in
          { env with modules = SMap.add name sub env.modules }
      | Ast.Mod_def_interface i ->
          let env = add Sk_interface i.intf_name env in
          { env with interfaces = SMap.add i.intf_name.data i env.interfaces }
      | Ast.Mod_def_system _ | Ast.Mod_spec_loc _ | Ast.Mod_spec_include _ ->
          env)
    empty_tu_env members

let build_tu_env members = build_env ~path:"" (merge_modules members)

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
    alias_targets = SMap.union u parent.alias_targets child.alias_targets;
    enums = SMap.union u parent.enums child.enums;
  }

let enter_module env name =
  match SMap.find_opt name env.modules with
  | Some child -> overlay_env ~parent:env ~child
  | None -> env

(* ── Symbol resolution ─────────────────────────────────────────────── *)

(** [find env field qi] looks [qi] up in the maps that [field] selects. The
    first identifier is searched in all the enclosing modules, and each other
    one only in the module before it. Returns the definition, and the
    environment to resolve the names that it uses. *)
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
  walk ~scope:env env (Ast.qual_ident_to_list qi)

(** Whether a definition of one kind hides those of another kind in the
    enclosing modules, because they share a name space. *)
let hides kind other =
  match (kind, other) with
  | Sk_module, _ -> true
  | (Sk_component | Sk_state_machine), (Sk_type | Sk_constant) -> true
  | Sk_topology, Sk_instance | Sk_instance, Sk_topology -> true
  | _ -> false

let find_symbol ?(want = []) env qi =
  match find env (fun env -> env.symbols) qi with
  | None | Some (_, []) -> None
  | Some (_, (first :: _ as symbols)) -> (
      let visible s = List.mem s.kind want || List.exists (hides s.kind) want in
      match List.find_opt visible symbols with
      | Some _ as s -> s
      | None -> Some first)

let resolve_symbol ?want env qi =
  Option.map (fun s -> (s.kind, s.loc)) (find_symbol ?want env qi)

let article kind =
  match (string_of_symbol_kind kind).[0] with
  | 'a' | 'e' | 'i' | 'o' | 'u' -> "an"
  | _ -> "a"

let check_symbol_as_type ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Sk_type ] tu_env qi.data with
  | Some (Sk_type, _) -> []
  | Some (Sk_module, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is a module, not a type"
             (Ast.qual_ident_to_string qi.data));
      ]
  | Some (Sk_constant, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is a constant, not a type"
             (Ast.qual_ident_to_string qi.data));
      ]
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a type"
             (Ast.qual_ident_to_string qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None -> []

let check_symbol_as_constant ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Sk_constant ] tu_env qi.data with
  | Some (Sk_constant, _) -> []
  | Some (Sk_type, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is a type, not a constant"
             (Ast.qual_ident_to_string qi.data));
      ]
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a constant"
             (Ast.qual_ident_to_string qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None -> []

let check_symbol_as_component ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Sk_component ] tu_env qi.data with
  | Some (Sk_component, _) -> []
  | Some (Sk_module, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is a module, not a component"
             (Ast.qual_ident_to_string qi.data));
      ]
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a component"
             (Ast.qual_ident_to_string qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "undefined component '%s'"
             (Ast.qual_ident_to_string qi.data));
      ]

let check_symbol_as_topology ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Sk_topology ] tu_env qi.data with
  | Some (Sk_topology, _) -> []
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a topology"
             (Ast.qual_ident_to_string qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "undefined topology '%s'" (Ast.qual_ident_to_string qi.data));
      ]

let is_builtin_port (qi : Ast.qual_ident) =
  match qi with Ast.Unqualified id -> id.data = "serial" | _ -> false

let check_symbol_as_port ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  if is_builtin_port qi.data then []
  else
    match resolve_symbol ~want:[ Sk_port ] tu_env qi.data with
    | Some (Sk_port, _) -> []
    | Some (Sk_module, _) ->
        [
          error ~sm_name:scope qi.loc
            (Fmt.str "'%s' is a module, not a port"
               (Ast.qual_ident_to_string qi.data));
        ]
    | Some (kind, _) ->
        [
          error ~sm_name:scope qi.loc
            (Fmt.str "'%s' is %s %s, not a port"
               (Ast.qual_ident_to_string qi.data)
               (article kind)
               (string_of_symbol_kind kind));
        ]
    | None ->
        [
          error ~sm_name:scope qi.loc
            (Fmt.str "undefined port '%s'" (Ast.qual_ident_to_string qi.data));
        ]

let check_symbol_as_state_machine ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Sk_state_machine ] tu_env qi.data with
  | Some (Sk_state_machine, _) -> []
  | Some (Sk_module, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is a module, not a state machine"
             (Ast.qual_ident_to_string qi.data));
      ]
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a state machine"
             (Ast.qual_ident_to_string qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "undefined state machine '%s'"
             (Ast.qual_ident_to_string qi.data));
      ]

let check_symbol_as_instance ~scope tu_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want:[ Sk_instance; Sk_topology ] tu_env qi.data with
  | Some ((Sk_instance | Sk_topology), _) -> []
  | Some (Sk_module, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is a module, not a component instance"
             (Ast.qual_ident_to_string qi.data));
      ]
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a component instance"
             (Ast.qual_ident_to_string qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None -> []

let check_type_name ~scope tu_env (tn : Ast.type_name Ast.node) =
  match tn.data with
  | Ast.Type_qual qi -> check_symbol_as_type ~scope tu_env qi
  | _ -> []

(* ── Expression evaluation ─────────────────────────────────────────── *)

type eval_result =
  | Val_int of int
  | Val_float of float
  | Val_string of string
  | Val_bool of bool
  | Val_array of eval_result list
  | Val_struct of (string * eval_result) list
  | Val_unknown

let eval_dot_access ~scope expr_loc v field diags =
  match v with
  | Val_struct members -> (
      match List.assoc_opt field.Ast.data members with
      | Some v -> (v, diags)
      | None ->
          ( Val_unknown,
            diags
            @ [
                error ~sm_name:scope field.loc
                  (Fmt.str "struct has no member '%s'" field.data);
              ] ))
  | Val_int _ | Val_float _ | Val_string _ | Val_bool _ ->
      ( Val_unknown,
        diags
        @ [
            error ~sm_name:scope expr_loc
              "cannot access member of non-struct expression";
          ] )
  | _ -> (Val_unknown, diags)

let eval_subscript_access ~scope arr_val idx_val arr_loc idx_loc diags =
  match idx_val with
  | Val_bool _ | Val_string _ ->
      ( Val_unknown,
        diags
        @ [
            error ~sm_name:scope idx_loc
              "array index must be a numeric expression";
          ] )
  | Val_int n -> (
      match arr_val with
      | Val_array elts ->
          if n < 0 then
            ( Val_unknown,
              diags
              @ [
                  error ~sm_name:scope idx_loc
                    (Fmt.str "array index %d is negative" n);
                ] )
          else if n >= List.length elts then
            ( Val_unknown,
              diags
              @ [
                  error ~sm_name:scope idx_loc
                    (Fmt.str "array index %d is out of bounds (length %d)" n
                       (List.length elts));
                ] )
          else (List.nth elts n, diags)
      | Val_struct _ ->
          ( Val_unknown,
            diags
            @ [
                error ~sm_name:scope arr_loc "cannot index a struct expression";
              ] )
      | _ -> (Val_unknown, diags))
  | _ -> (Val_unknown, diags)

let eval_visiting = Hashtbl.create 16

let rec eval_expr ~scope tu_env (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Expr_literal (Ast.Lit_int s) -> (
      match int_of_string_opt s with
      | Some n -> (Val_int n, [])
      | None ->
          ( Val_unknown,
            [
              error ~sm_name:scope e.loc
                (Fmt.str "integer literal '%s' out of range" s);
            ] ))
  | Ast.Expr_literal (Ast.Lit_float s) -> (
      match float_of_string_opt s with
      | Some f -> (Val_float f, [])
      | None -> (Val_unknown, []))
  | Ast.Expr_literal (Ast.Lit_string s) -> (Val_string s, [])
  | Ast.Expr_literal (Ast.Lit_bool b) -> (Val_bool b, [])
  | Ast.Expr_paren inner -> eval_expr ~scope tu_env inner
  | Ast.Expr_sizeof t -> (
      match t.data with
      | Type_bool | Type_int (I8 | U8) -> (Val_int 1, [])
      | Type_int (I16 | U16) -> (Val_int 2, [])
      | Type_int (I32 | U32) | Type_float F32 -> (Val_int 4, [])
      | Type_int (I64 | U64) | Type_float F64 -> (Val_int 8, [])
      | Type_string _ | Type_qual _ -> (Val_unknown, []))
  | Ast.Expr_unop (Ast.Minus, inner) -> (
      let v, diags = eval_expr ~scope tu_env inner in
      match v with
      | Val_int n -> (Val_int (-n), diags)
      | Val_float f -> (Val_float (-.f), diags)
      | Val_struct _ | Val_array _ ->
          ( Val_unknown,
            diags
            @ [
                error ~sm_name:scope e.loc
                  "cannot negate a struct or array expression";
              ] )
      | _ -> (Val_unknown, diags))
  | Ast.Expr_binop (l, op, r) ->
      let lv, ld = eval_expr ~scope tu_env l in
      let rv, rd = eval_expr ~scope tu_env r in
      let diags = ld @ rd in
      eval_binop ~scope e.loc op lv rv diags
  | Ast.Expr_ident id -> (
      match SMap.find_opt id.data tu_env.constants with
      | Some c -> (fst (eval_constant ~scope tu_env c), [])
      | None -> (Val_unknown, []))
  | Ast.Expr_array es ->
      let vals =
        List.map
          (fun e ->
            let v, _ = eval_expr ~scope tu_env e in
            v)
          es
      in
      (Val_array vals, [])
  | Ast.Expr_struct ms ->
      let vals =
        List.map
          (fun (m : Ast.struct_member Ast.node) ->
            let v, _ = eval_expr ~scope tu_env m.data.sm_value in
            (m.data.sm_name.data, v))
          ms
      in
      (Val_struct vals, [])
  | Ast.Expr_dot (inner, field) ->
      eval_qual_or_dot ~scope tu_env e.loc inner field
  | Ast.Expr_subscript (arr, idx) ->
      let av, ad = eval_expr ~scope tu_env arr in
      let iv, id = eval_expr ~scope tu_env idx in
      eval_subscript_access ~scope av iv arr.loc idx.loc (ad @ id)

and eval_constant ~scope tu_env (c : Ast.def_constant) =
  let key = c.const_name.loc in
  if Hashtbl.mem eval_visiting key then (Val_unknown, [])
  else (
    Hashtbl.replace eval_visiting key ();
    let r = eval_expr ~scope tu_env c.const_value in
    Hashtbl.remove eval_visiting key;
    r)

and eval_qual_or_dot ~scope tu_env loc inner field =
  (* Try qualified constant resolution first (e.g. M.a) *)
  let rec expr_ids (e : Ast.expr Ast.node) =
    match e.data with
    | Ast.Expr_ident id -> Some [ id ]
    | Ast.Expr_dot (inner, f) -> (
        match expr_ids inner with
        | Some ids -> Some (ids @ [ f ])
        | None -> None)
    | _ -> None
  in
  let qual_result =
    Option.bind (expr_ids inner) (fun ids ->
        let qi = Ast.qual_ident_of_list (ids @ [ field ]) in
        Option.map
          (fun (env, c) -> eval_constant ~scope env c)
          (find tu_env (fun env -> env.constants) qi))
  in
  (* [E.c], a constant of the enum [E]: its value, or the one before plus one *)
  let enum_result () =
    Option.bind (expr_ids inner) (fun ids ->
        Option.bind
          (find tu_env (fun env -> env.enums) (Ast.qual_ident_of_list ids))
          (fun (env, (e : Ast.def_enum)) ->
            let rec go prev = function
              | [] -> None
              | ann :: rest -> (
                  let c = (Ast.unannotate ann).Ast.data in
                  let v =
                    match c.Ast.enum_const_value with
                    | Some x -> (
                        match eval_expr ~scope env x with
                        | Val_int n, _ -> Some n
                        | _ -> None)
                    | None -> Option.map succ prev
                  in
                  if c.enum_const_name.data = field.Ast.data then
                    Option.map (fun n -> (Val_int n, [])) v
                  else match v with None -> None | v -> go v rest)
            in
            go (Some (-1)) e.enum_constants))
  in
  match qual_result with
  | Some r -> r
  | None -> (
      match enum_result () with
      | Some r -> r
      | None ->
          let v, diags = eval_expr ~scope tu_env inner in
          eval_dot_access ~scope loc v field diags)

and eval_binop ~scope loc op lv rv diags =
  match (lv, rv) with
  | Val_int a, Val_int b -> (
      match op with
      | Ast.Add -> (Val_int (a + b), diags)
      | Ast.Sub -> (Val_int (a - b), diags)
      | Ast.Mul -> (Val_int (a * b), diags)
      | Ast.Div ->
          if b = 0 then
            ( Val_unknown,
              diags
              @ [ error ~sm_name:scope loc "division by zero in constant" ] )
          else (Val_int (a / b), diags))
  | Val_float a, Val_float b -> (
      match op with
      | Ast.Add -> (Val_float (a +. b), diags)
      | Ast.Sub -> (Val_float (a -. b), diags)
      | Ast.Mul -> (Val_float (a *. b), diags)
      | Ast.Div -> (Val_float (a /. b), diags))
  | Val_int a, Val_float b -> (
      match op with
      | Ast.Add -> (Val_float (Float.of_int a +. b), diags)
      | Ast.Sub -> (Val_float (Float.of_int a -. b), diags)
      | Ast.Mul -> (Val_float (Float.of_int a *. b), diags)
      | Ast.Div -> (Val_float (Float.of_int a /. b), diags))
  | Val_float a, Val_int b -> (
      match op with
      | Ast.Add -> (Val_float (a +. Float.of_int b), diags)
      | Ast.Sub -> (Val_float (a -. Float.of_int b), diags)
      | Ast.Mul -> (Val_float (a *. Float.of_int b), diags)
      | Ast.Div ->
          if b = 0 then
            ( Val_unknown,
              diags
              @ [ error ~sm_name:scope loc "division by zero in constant" ] )
          else (Val_float (a /. Float.of_int b), diags))
  | Val_string _, _ | _, Val_string _ ->
      ( Val_unknown,
        diags
        @ [
            error ~sm_name:scope loc
              "invalid arithmetic operation on string type";
          ] )
  | _ -> (Val_unknown, diags)

let check_expr ~scope tu_env (e : Ast.expr Ast.node) =
  let _, diags = eval_expr ~scope tu_env e in
  diags

let check_numeric_expr ~scope tu_env (e : Ast.expr Ast.node) what =
  let v, diags = eval_expr ~scope tu_env e in
  match v with
  | Val_string _ ->
      diags
      @ [
          error ~sm_name:scope e.loc
            (Fmt.str "%s must be a numeric expression" what);
        ]
  | Val_bool _ ->
      diags
      @ [
          error ~sm_name:scope e.loc
            (Fmt.str "%s must be a numeric expression" what);
        ]
  | _ -> diags

let check_nonneg_id ~scope tu_env (e : Ast.expr Ast.node) what =
  let v, diags = eval_expr ~scope tu_env e in
  match v with
  | Val_int n when n < 0 ->
      diags
      @ [ error ~sm_name:scope e.loc (Fmt.str "%s must be non-negative" what) ]
  | Val_string _ ->
      diags
      @ [
          error ~sm_name:scope e.loc
            (Fmt.str "%s must be a numeric expression" what);
        ]
  | _ -> diags

let check_array_mixed_elements ~scope tu_env (es : Ast.expr Ast.node list) loc =
  let has_struct = ref false in
  let has_array = ref false in
  List.iter
    (fun e ->
      let v, _ = eval_expr ~scope tu_env e in
      match v with
      | Val_struct _ -> has_struct := true
      | Val_array _ -> has_array := true
      | _ -> ())
    es;
  if !has_struct && !has_array then
    [
      error ~sm_name:scope loc
        "array expression mixes struct and array elements";
    ]
  else []

let check_array_expr ~scope tu_env (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Expr_array [] -> [ error ~sm_name:scope e.loc "empty array expression" ]
  | Ast.Expr_array es ->
      let v_diags =
        let _, diags = eval_expr ~scope tu_env e in
        diags
      in
      v_diags @ check_array_mixed_elements ~scope tu_env es e.loc
  | Ast.Expr_struct _ ->
      let _, diags = eval_expr ~scope tu_env e in
      diags
  | _ ->
      let _, diags = eval_expr ~scope tu_env e in
      diags

let check_struct_expr_dupes ~scope (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Expr_struct ms ->
      let seen = Hashtbl.create 8 in
      let diags = ref [] in
      List.iter
        (fun (m : Ast.struct_member Ast.node) ->
          let name = m.data.sm_name.data in
          match Hashtbl.find_opt seen name with
          | Some _ ->
              diags :=
                error ~sm_name:scope m.data.sm_name.loc
                  (Fmt.str "duplicate member '%s' in struct expression" name)
                :: !diags
          | None -> Hashtbl.replace seen name true)
        ms;
      List.rev !diags
  | _ -> []

(* ── Type helpers ──────────────────────────────────────────────────── *)

let is_numeric_type = function
  | Ast.Type_int _ | Ast.Type_float _ -> true
  | _ -> false

(** Follow type aliases. *)
let resolve_alias env (tn : Ast.type_name) =
  let rec go visited env (tn : Ast.type_name) =
    match tn with
    | Ast.Type_qual qi -> (
        match find env (fun env -> env.alias_targets) qi.data with
        | Some (_, target) when List.memq target visited -> tn
        | Some (env, target) -> go (target :: visited) env target.data
        | None -> tn)
    | _ -> tn
  in
  go [] env tn

let is_numeric_resolved_tu _tu_env (tn : Ast.type_name Ast.node) =
  match tn.data with
  | Ast.Type_int _ | Ast.Type_float _ -> true
  | Ast.Type_bool -> true
  | Ast.Type_qual _ ->
      (* Qualified types might alias numeric types; be conservative *)
      true
  | _ -> false

let is_integer_type (tn : Ast.type_name) =
  match tn with Ast.Type_int _ -> true | _ -> false

let is_integer_type_resolved env (tn : Ast.type_name Ast.node) =
  match resolve_alias env tn.data with Ast.Type_int _ -> true | _ -> false

let is_float_type (tn : Ast.type_name) =
  match tn with Ast.Type_float _ -> true | _ -> false

let is_float_type_resolved env (tn : Ast.type_name Ast.node) =
  match resolve_alias env tn.data with Ast.Type_float _ -> true | _ -> false

let count_format_repls s =
  let n = ref 0 in
  let i = ref 0 in
  let len = String.length s in
  while !i < len do
    if s.[!i] = '{' then (
      let j = ref (!i + 1) in
      while !j < len && s.[!j] <> '}' do
        incr j
      done;
      if !j < len then (
        incr n;
        i := !j + 1)
      else i := len)
    else incr i
  done;
  !n

type format_spec_kind = Fmt_default | Fmt_integer | Fmt_float of int option

let classify_format_spec spec =
  let len = String.length spec in
  if len = 0 then Fmt_default
  else
    let last = spec.[len - 1] in
    match last with
    | 'd' | 'x' | 'o' -> Fmt_integer
    | 'e' | 'f' | 'g' ->
        if len > 1 && spec.[0] = '.' then
          let prec_str = String.sub spec 1 (len - 2) in
          match int_of_string_opt prec_str with
          | Some n -> Fmt_float (Some n)
          | None -> Fmt_float None
        else Fmt_float None
    | _ -> Fmt_default

let extract_format_spec fmt =
  let len = String.length fmt in
  let rec scan i =
    if i >= len then Fmt_default
    else if fmt.[i] = '{' then (
      let j = ref (i + 1) in
      while !j < len && fmt.[!j] <> '}' do
        incr j
      done;
      if !j >= len then Fmt_default
      else
        let spec = String.sub fmt (i + 1) (!j - i - 1) in
        classify_format_spec spec)
    else scan (i + 1)
  in
  scan 0

let check_format_string ~scope loc (fmt : string) n_expected =
  let diags = ref [] in
  let n_repls = count_format_repls fmt in
  if n_repls <> n_expected then
    diags :=
      error ~sm_name:scope loc
        (Fmt.str "format string has %d replacement%s but expected %d" n_repls
           (if n_repls <> 1 then "s" else "")
           n_expected)
      :: !diags;
  let len = String.length fmt in
  let i = ref 0 in
  while !i < len do
    if fmt.[!i] = '{' then (
      let j = ref (!i + 1) in
      while !j < len && fmt.[!j] <> '}' do
        incr j
      done;
      if !j >= len then (
        diags :=
          error ~sm_name:scope loc "unclosed '{' in format string" :: !diags;
        i := len)
      else i := !j + 1)
    else incr i
  done;
  List.rev !diags

(* ── Component lookup ──────────────────────────────────────────────── *)

let component env (qi : Ast.qual_ident Ast.node) =
  Option.map snd (find env (fun env -> env.components) qi.data)

let interface env qi = Option.map snd (find env (fun env -> env.interfaces) qi)
