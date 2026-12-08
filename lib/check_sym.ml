(** Symbol kind validation and dependency cycle detection.

    Checks that referenced symbols have the expected kind (type, constant,
    component, etc.) and detects definition cycles. This module is internal to
    the [fpp] library. *)

open Check_env
open Check_tu_env

(* ── Symbol kind checks ───────────────────────────────────────────── *)

let article kind =
  match (string_of_symbol_kind kind).[0] with
  | 'a' | 'e' | 'i' | 'o' | 'u' -> "an"
  | _ -> "a"

let resolve_in ~want ~tu_env ~root_env (qi : Ast.qual_ident Ast.node) =
  match resolve_symbol ~want tu_env qi.data with
  | Some _ as r -> r
  | None -> resolve_symbol ~want root_env qi.data

let check_as_constant_with_root ~scope tu_env root_env
    (qi : Ast.qual_ident Ast.node) =
  match resolve_in ~want:[ Constant ] ~tu_env ~root_env qi with
  | Some (Constant, _) -> []
  | Some (Type, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is a type, not a constant"
             (Ast.string_of_qual_ident qi.data));
      ]
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a constant"
             (Ast.string_of_qual_ident qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None -> []

let check_as_component_with_root ~scope tu_env root_env
    (qi : Ast.qual_ident Ast.node) =
  match resolve_in ~want:[ Component ] ~tu_env ~root_env qi with
  | Some (Component, _) -> []
  | Some (kind, _) ->
      [
        error ~sm_name:scope qi.loc
          (Fmt.str "'%s' is %s %s, not a component"
             (Ast.string_of_qual_ident qi.data)
             (article kind)
             (string_of_symbol_kind kind));
      ]
  | None -> []

let check_params ~scope tu_env (params : Ast.formal_param_list) =
  List.concat_map
    (fun ann ->
      let fp : Ast.formal_param = (Ast.unannotate ann).Ast.data in
      check_type_name ~scope tu_env fp.type_)
    params

(* The type names of a definition. *)
let check_def_types ~scope tu_env : Ast.module_member -> _ = function
  | Def_alias_type t -> check_type_name ~scope tu_env t.type_
  | Def_array a -> check_type_name ~scope tu_env a.elt_type
  | Def_enum { type_ = Some t; _ } -> check_type_name ~scope tu_env t
  | Def_struct s ->
      List.concat_map
        (fun ann ->
          let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
          check_type_name ~scope tu_env m.type_)
        s.members
  | Def_port p -> (
      check_params ~scope tu_env p.params
      @
      match p.return with
      | Some t -> check_type_name ~scope tu_env t
      | None -> [])
  | _ -> []

let check_component_member ~scope tu_env : Ast.component_member -> _ = function
  | Spec_command c -> check_params ~scope tu_env c.params
  | Spec_event e -> check_params ~scope tu_env e.params
  | Spec_internal_port p -> check_params ~scope tu_env p.params
  | Spec_param p -> check_type_name ~scope tu_env p.type_
  | Spec_tlm_channel t -> check_type_name ~scope tu_env t.type_
  | Spec_record r -> check_type_name ~scope tu_env r.type_
  | m -> (
      match component_def m with
      | Some d -> check_def_types ~scope tu_env d
      | None -> [])

let rec check_expr_symbol_kinds ~scope ~root_env tu_env (e : Ast.expr Ast.node)
    =
  match e.data with
  | Ast.Ident id ->
      let qi = Ast.node id.loc (Ast.Unqualified id) in
      check_as_constant_with_root ~scope tu_env root_env qi
  | Ast.Absolute_ident id ->
      let qi = Ast.node id.loc (Ast.Absolute id) in
      check_as_constant_with_root ~scope tu_env root_env qi
  | Ast.Paren inner -> check_expr_symbol_kinds ~scope ~root_env tu_env inner
  | Ast.Unop (_, inner) -> check_expr_symbol_kinds ~scope ~root_env tu_env inner
  | Ast.Binop (l, _, r) ->
      check_expr_symbol_kinds ~scope ~root_env tu_env l
      @ check_expr_symbol_kinds ~scope ~root_env tu_env r
  | _ -> []

let rec check_symbol_kinds ~scope ~root_env tu_env members =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      match n.Ast.data with
      | ( Ast.Def_alias_type _ | Ast.Def_array _ | Ast.Def_enum _
        | Ast.Def_struct _ | Ast.Def_port _ ) as d ->
          check_def_types ~scope tu_env d
      | Ast.Def_constant c ->
          check_expr_symbol_kinds ~scope ~root_env tu_env c.value
      | Ast.Def_component_instance i ->
          check_as_component_with_root ~scope tu_env root_env i.component
      | Ast.Def_module m ->
          let sub_env = enter_module tu_env m.name.data in
          check_symbol_kinds
            ~scope:(scope ^ "." ^ m.name.data)
            ~root_env sub_env m.members
      | Ast.Def_component c ->
          let scope = scope ^ "." ^ c.name.data in
          let sub_env = enter_module tu_env c.name.data in
          List.concat_map
            (fun ann ->
              check_component_member ~scope sub_env
                (Ast.unannotate ann).Ast.data)
            c.members
      | _ -> [])
    members

(* ── Dependency cycle detection ────────────────────────────────────── *)

(* The uses of [tn] and [e], implied ones included: the name group of each
   one and its name. *)
let rec type_uses (tn : Ast.type_name Ast.node) =
  List.map
    (fun (u : Check_implied.use) -> (u.kind, Check_implied.qual_ident tn.loc u))
    (Check_implied.of_type_name tn.data)
  @
  match tn.data with
  | Ast.Qual qi -> [ (Type, qi.data) ]
  | Ast.String (Some e) -> expr_uses e
  | _ -> []

and expr_uses (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Ident _ | Ast.Absolute_ident _ | Ast.Dot _ -> (
      match Ast.qual_ident_of_expr e with
      | Some qi -> [ (Constant, qi) ]
      | None -> (
          match e.data with Ast.Dot (inner, _) -> expr_uses inner | _ -> []))
  | Ast.Literal _ -> []
  | Ast.Paren inner | Ast.Unop (_, inner) -> expr_uses inner
  | Ast.Sizeof tn -> type_uses tn
  | Ast.Binop (l, _, r) | Ast.Subscript (l, r) -> expr_uses l @ expr_uses r
  | Ast.Array es -> List.concat_map expr_uses es
  | Ast.Struct ms ->
      List.concat_map
        (fun (m : Ast.struct_member Ast.node) -> expr_uses m.data.value)
        ms

(* The definition that [qi] names in [env], in the name group of [kind], by its
   full name: a constant of an enum is named by the enum. *)
let dep env (kind, qi) =
  match symbol ~want:[ kind ] env qi with
  | Some s when s.kind = kind -> Some (kind, s.full_name)
  | _ -> (
      match qi with
      | Ast.Qualified (q, id) when kind = Constant -> (
          match
            ( symbol ~want:[ Type ] env q.data,
              find env (fun e -> e.enums) q.data )
          with
          | Some { kind = Type; full_name; _ }, Some (_, e)
            when enum_has_constant e id.data ->
              Some (Constant, full_name ^ "." ^ id.data)
          | _ -> None)
      | _ -> None)

(* The definitions of [module_member] [n], each keyed by its name group and its
   qualified name, with its location and the definitions that its uses resolve
   to in [env]. An enum defines its type and its constants. *)
let def_deps ~path env (n : Ast.module_member Ast.node) =
  let at loc kind name uses =
    ((kind, path ^ name), loc, List.filter_map (dep env) uses)
  in
  let def kind (id : Ast.ident Ast.node) uses =
    [ at n.Ast.loc kind id.data uses ]
  in
  match n.data with
  | Ast.Def_constant c -> def Constant c.name (expr_uses c.value)
  | Ast.Def_alias_type t -> def Type t.name (type_uses t.type_)
  | Ast.Def_array a -> def Type a.name (type_uses a.elt_type)
  | Ast.Def_struct s ->
      def Type s.name
        (List.concat_map
           (fun ann ->
             let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
             type_uses m.type_)
           s.members)
  | Ast.Def_enum e ->
      let rep = match e.type_ with Some t -> type_uses t | None -> [] in
      let constant ann =
        let (c : Ast.def_enum_constant Ast.node) = Ast.unannotate ann in
        let uses =
          match c.data.value with
          | Some x -> expr_uses (in_enum e x)
          | None -> []
        in
        at c.loc Constant (e.name.data ^ "." ^ c.data.name.data) uses
      in
      def Type e.name rep @ List.map constant e.constants
  | Ast.Def_interface i ->
      def Interface i.name
        (List.filter_map
           (fun ann ->
             match (Ast.unannotate ann).Ast.data with
             | Ast.Import qi -> Some (Interface, qi.data)
             | Ast.Port_instance _ -> None)
           i.members)
  | Ast.Def_topology t ->
      def Topology t.name
        (List.filter_map
           (fun ann ->
             match (Ast.unannotate ann).Ast.data with
             | Ast.Top_import qi -> Some (Topology, qi.data)
             | Ast.Comp_instance ci -> Some (Topology, ci.instance.data)
             | _ -> None)
           t.members)
  | _ -> []

(* The definitions of the scopes of [members], in [env], and their uses, and
   the definitions in source order. *)
let build_dep_graph env members =
  let graph = Hashtbl.create 32 in
  let locs = Hashtbl.create 32 in
  let order = ref [] in
  let rec walk ~path env members =
    List.iter
      (fun ann ->
        let n = Ast.unannotate ann in
        let scope (id : Ast.ident Ast.node) members =
          walk ~path:(path ^ id.data ^ ".") (enter_module env id.data) members
        in
        match n.Ast.data with
        | Ast.Def_module m -> scope m.name m.members
        | Ast.Def_component c -> scope c.name (defs component_def c.members)
        | Ast.Def_state_machine ({ members = Some ms; _ } as sm) ->
            scope sm.name (defs state_machine_def ms)
        | _ ->
            List.iter
              (fun (key, loc, deps) ->
                if not (Hashtbl.mem graph key) then order := key :: !order;
                Hashtbl.replace locs key loc;
                Hashtbl.replace graph key deps)
              (def_deps ~path env n))
      members
  in
  walk ~path:"" env members;
  (graph, locs, List.rev !order)

(* Spec: no definition depends on itself. As fpp-check, the definitions are
   visited in source order and a cycle is reported at the first of its
   definitions that the visit reaches. *)
let check_cycles ~scope env members =
  let graph, locs, order = build_dep_graph env members in
  let visited = Hashtbl.create 32 in
  let in_stack = Hashtbl.create 32 in
  let diags = ref [] in
  let rec dfs ((_, name) as node) =
    if Hashtbl.mem in_stack node then
      let loc =
        match Hashtbl.find_opt locs node with
        | Some l -> l
        | None -> Ast.dummy_loc
      in
      diags :=
        error ~sm_name:scope loc
          (Fmt.str "definition '%s' is part of a dependency cycle" name)
        :: !diags
    else if not (Hashtbl.mem visited node) then (
      Hashtbl.replace visited node true;
      Hashtbl.replace in_stack node true;
      (match Hashtbl.find_opt graph node with
      | Some deps ->
          List.iter (fun dep -> if Hashtbl.mem graph dep then dfs dep) deps
      | None -> ());
      Hashtbl.remove in_stack node)
  in
  List.iter dfs order;
  List.rev !diags

(* ── Entry point ───────────────────────────────────────────────────── *)

let run ~scope tu_env members =
  let sym_kinds = check_symbol_kinds ~scope ~root_env:tu_env tu_env members in
  let cycles = check_cycles ~scope tu_env members in
  sym_kinds @ cycles
