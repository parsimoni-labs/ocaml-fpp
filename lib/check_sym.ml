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

let rec expr_to_qual_name (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Ident id | Ast.Absolute_ident id -> Some id.data
  | Ast.Dot (inner, field) -> (
      match expr_to_qual_name inner with
      | Some prefix -> Some (prefix ^ "." ^ field.data)
      | None -> None)
  | _ -> None

let rec expr_refs (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Ident id | Ast.Absolute_ident id -> [ id.data ]
  | Ast.Literal _ -> []
  | Ast.Paren inner -> expr_refs inner
  | Ast.Sizeof { data = Qual qi; _ } -> [ Ast.string_of_qual_ident qi.data ]
  | Ast.Sizeof _ -> []
  | Ast.Unop (_, inner) -> expr_refs inner
  | Ast.Binop (l, _, r) -> expr_refs l @ expr_refs r
  | Ast.Array es -> List.concat_map expr_refs es
  | Ast.Struct ms ->
      List.concat_map
        (fun (m : Ast.struct_member Ast.node) -> expr_refs m.data.value)
        ms
  | Ast.Dot _ -> (
      match expr_to_qual_name e with Some name -> [ name ] | None -> [])
  | Ast.Subscript (e1, e2) -> expr_refs e1 @ expr_refs e2

let type_name_ref (tn : Ast.type_name Ast.node) =
  match tn.data with
  | Ast.Qual qi -> Some (Ast.string_of_qual_ident qi.data)
  | _ -> None

let register_def_deps ~prefix graph locs (n : Ast.module_member Ast.node) =
  let qname s = if prefix = "" then s else prefix ^ "." ^ s in
  match n.Ast.data with
  | Ast.Def_constant c ->
      let name = qname c.name.data in
      Hashtbl.replace locs name c.name.loc;
      Hashtbl.replace graph name (expr_refs c.value)
  | Ast.Def_alias_type t ->
      let name = qname t.name.data in
      Hashtbl.replace locs name t.name.loc;
      let deps =
        match type_name_ref t.type_ with Some r -> [ r ] | None -> []
      in
      Hashtbl.replace graph name deps
  | Ast.Def_array a ->
      let name = qname a.name.data in
      Hashtbl.replace locs name a.name.loc;
      let deps =
        match type_name_ref a.elt_type with Some r -> [ r ] | None -> []
      in
      Hashtbl.replace graph name deps
  | Ast.Def_struct s ->
      let name = qname s.name.data in
      Hashtbl.replace locs name s.name.loc;
      let deps =
        List.filter_map
          (fun ann ->
            let m : Ast.struct_type_member = (Ast.unannotate ann).Ast.data in
            type_name_ref m.type_)
          s.members
      in
      Hashtbl.replace graph name deps
  | Ast.Def_enum e ->
      let name = qname e.name.data in
      Hashtbl.replace locs name e.name.loc;
      let type_deps =
        match e.type_ with
        | Some t -> ( match type_name_ref t with Some r -> [ r ] | None -> [])
        | None -> []
      in
      let const_deps =
        List.concat_map
          (fun ann ->
            let c : Ast.def_enum_constant = (Ast.unannotate ann).Ast.data in
            match c.value with Some e -> expr_refs e | None -> [])
          e.constants
      in
      Hashtbl.replace graph name (type_deps @ const_deps)
  | _ -> ()

let build_dep_graph members =
  let graph = Hashtbl.create 32 in
  let locs = Hashtbl.create 32 in
  let rec walk ~prefix members =
    List.iter
      (fun ann ->
        let n = Ast.unannotate ann in
        match n.Ast.data with
        | Ast.Def_module m ->
            let p =
              if prefix = "" then m.name.data else prefix ^ "." ^ m.name.data
            in
            walk ~prefix:p m.members
        | _ -> register_def_deps ~prefix graph locs n)
      members
  in
  walk ~prefix:"" members;
  (graph, locs)

let check_cycles ~scope members =
  let graph, locs = build_dep_graph members in
  let visited = Hashtbl.create 32 in
  let in_stack = Hashtbl.create 32 in
  let diags = ref [] in
  let rec dfs node =
    if Hashtbl.mem in_stack node then
      let loc =
        match Hashtbl.find_opt locs node with
        | Some l -> l
        | None -> Ast.dummy_loc
      in
      diags :=
        error ~sm_name:scope loc
          (Fmt.str "definition '%s' is part of a dependency cycle" node)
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
  Hashtbl.iter (fun name _ -> dfs name) graph;
  !diags

(* ── Entry point ───────────────────────────────────────────────────── *)

let run ~scope tu_env members =
  let sym_kinds = check_symbol_kinds ~scope ~root_env:tu_env tu_env members in
  let cycles = check_cycles ~scope members in
  sym_kinds @ cycles
