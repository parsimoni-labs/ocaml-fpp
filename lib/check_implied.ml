open Check_env
open Check_tu_env

type use = { kind : symbol_kind; name : string list; why : string }

let of_type_name : Ast.type_name -> _ = function
  | Ast.String size ->
      let store =
        { kind = Type; name = [ "FwSizeStoreType" ]; why = "a string type" }
      in
      if Option.is_some size then [ store ]
      else
        [
          store;
          {
            kind = Constant;
            name = [ "FW_FIXED_LENGTH_STRING_SIZE" ];
            why = "a string type with no size";
          };
        ]
  | Ast.Bool | Ast.Float _ | Ast.Int _ | Ast.Qual _ -> []

let of_special_port (s : Ast.port_instance_special) =
  {
    kind = Port;
    name = String.split_on_char '.' (special_port_type s.kind);
    why = Fmt.str "the special port '%s'" s.name.data;
  }

let qual_ident loc use =
  match use.name with
  | [] -> invalid_arg "Check_implied.qual_ident"
  | x :: rest ->
      List.fold_left
        (fun q y -> Ast.Qualified (Ast.node loc q, Ast.node loc y))
        (Ast.Absolute (Ast.node loc x))
        rest

(* The implied uses of a model, with their locations: those of its type names,
   including the type names of [sizeof] expressions and of string sizes, and
   those of its special port instances. The members of a template are used
   where it is expanded. *)

let rec expr (e : Ast.expr Ast.node) =
  match e.data with
  | Ast.Sizeof t -> type_name t
  | Ast.Literal _ | Ast.Ident _ | Ast.Absolute_ident _ -> []
  | Ast.Paren e | Ast.Unop (_, e) | Ast.Dot (e, _) -> expr e
  | Ast.Binop (a, _, b) | Ast.Subscript (a, b) -> expr a @ expr b
  | Ast.Array es -> List.concat_map expr es
  | Ast.Struct ms ->
      List.concat_map
        (fun (m : Ast.struct_member Ast.node) -> expr m.data.value)
        ms

and type_name (t : Ast.type_name Ast.node) =
  List.map (fun u -> (t.loc, u)) (of_type_name t.data)
  @ match t.data with Ast.String (Some e) -> expr e | _ -> []

let operand : Ast.operand -> _ = function
  | Expr e | Enum_expr (_, e) -> expr e
  | Type_name t -> type_name t

(* [each] with the location of each member. *)
let each_at f l =
  List.concat_map
    (fun ann ->
      let n = Ast.unannotate ann in
      f n.Ast.loc n.data)
    l

let special_ports : Ast.module_member -> _ = function
  | Def_component c ->
      each_at
        (fun loc -> function
          | Ast.Spec_port_instance (Special s) -> [ (loc, of_special_port s) ]
          | _ -> [])
        c.members
  | Def_interface i ->
      each_at
        (fun loc -> function
          | Ast.Port_instance (Special s) -> [ (loc, of_special_port s) ]
          | _ -> [])
        i.members
  | _ -> []

let member ~scope:_ _ (n : Ast.module_member Ast.node) =
  List.concat_map operand (Ast.operands n.data) @ special_ports n.data

let check ~scope env (loc, use) =
  match symbol (use_group use.kind) env (qual_ident loc use) with
  | Some s when kind s = use.kind -> []
  | _ ->
      [
        errorf ~scope loc "undefined %s '%s', which %s requires"
          (string_of_symbol_kind use.kind)
          (String.concat "." use.name)
          use.why;
      ]

let run ~scope env ~type_args members =
  let uses =
    in_scopes member ~scope env members @ List.concat_map type_name type_args
  in
  List.sort_uniq compare uses |> List.concat_map (check ~scope env)
