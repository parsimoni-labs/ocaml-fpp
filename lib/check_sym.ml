open Check_env
open Check_tu_env

let check_operand ~scope tu_env : Ast.operand -> _ = function
  | Expr e -> check_names ~scope tu_env e
  | Type_name t -> check_type_names ~scope tu_env t
  | Enum_expr (e, x) -> check_names ~scope tu_env (in_enum e x)

(* The names that [n] uses. The operands of a component or a state machine are
   in its scope. *)
let check_symbol_kinds ~scope tu_env (n : Ast.module_member Ast.node) =
  let component =
    match n.data with
    | Ast.Def_component_instance i ->
        check_symbol_as Component ~scope tu_env i.component
    | _ -> []
  in
  let scope, inside =
    match body ~scope tu_env n.data with
    | Some (scope, env, _) -> (scope, env)
    | None -> (scope, tu_env)
  in
  component
  @ List.concat_map (check_operand ~scope inside) (Ast.operands n.data)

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

(* The definition that [qi] names in [env], in the name group of [want], by
   its full name. *)
let dep env (want, qi) =
  match symbol (use_group want) env qi with
  | Some s when kind s = want -> Some (want, full_name s)
  | _ -> None

(* The definitions of [module_member] [n], each keyed by its name group and its
   qualified name, with its location and the definitions that its uses resolve
   to in [env]. An enum defines its type and its constants. *)
let def_deps ~scope env (n : Ast.module_member Ast.node) =
  let at loc kind name uses =
    ((kind, qualified scope name), loc, List.filter_map (dep env) uses)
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

(* The definitions of the scopes of [members], in [env], each with its location
   and its uses, and the definitions in source order. *)
let build_dep_graph env members =
  let graph = Hashtbl.create 32 in
  let order = ref [] in
  in_scopes def_deps ~scope:[] env members
  |> List.iter (fun (key, loc, deps) ->
      if not (Hashtbl.mem graph key) then order := key :: !order;
      Hashtbl.replace graph key (loc, deps));
  (graph, List.rev !order)

(* Spec: no definition depends on itself. As fpp-check, the definitions are
   visited in source order and a cycle is reported at the first of its
   definitions that the visit reaches. *)
let check_cycles ~scope env members =
  let graph, order = build_dep_graph env members in
  let visited = Hashtbl.create 32 in
  let in_stack = Hashtbl.create 32 in
  let diags = ref [] in
  (* [dfs] only visits the definitions of [graph]. *)
  let rec dfs ((_, name) as node) =
    let loc, deps = Hashtbl.find graph node in
    if Hashtbl.mem in_stack node then
      diags :=
        error ~scope loc
          (Fmt.str "definition '%s' is part of a dependency cycle" name)
        :: !diags
    else if not (Hashtbl.mem visited node) then (
      Hashtbl.replace visited node true;
      Hashtbl.replace in_stack node true;
      List.iter (fun dep -> if Hashtbl.mem graph dep then dfs dep) deps;
      Hashtbl.remove in_stack node)
  in
  List.iter dfs order;
  List.rev !diags

let run ~scope tu_env members =
  let sym_kinds = in_scopes check_symbol_kinds ~scope tu_env members in
  let cycles = check_cycles ~scope tu_env members in
  sym_kinds @ cycles
