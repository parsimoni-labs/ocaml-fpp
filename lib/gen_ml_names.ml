(* OCaml identifier and type names for generated code. *)

let snake_of_camel s =
  let buf = Buffer.create (String.length s + 4) in
  String.iteri
    (fun i c ->
      if Char.uppercase_ascii c = c && Char.lowercase_ascii c <> c && i > 0 then (
        Buffer.add_char buf '_';
        Buffer.add_char buf (Char.lowercase_ascii c))
      else Buffer.add_char buf (Char.lowercase_ascii c))
    s;
  Buffer.contents buf

let constructor_name s = String.capitalize_ascii s

let ocaml_type_of_fpp_type ?(type_env = []) (tn : Ast.type_name) =
  match tn with
  | Bool -> "bool"
  | Int (I8 | I16 | U8 | U16) -> "int"
  | Int (I32 | U32) -> "int32"
  | Int (I64 | U64) -> "int64"
  | Float (F32 | F64) -> "float"
  | String _ -> "string"
  | Qual qi -> (
      let name = Ast.string_of_qual_ident qi.data in
      match List.assoc_opt name type_env with
      | Some t -> t
      | None -> (
          let parts = List.map Ast.unnode (Ast.list_of_qual_ident qi.data) in
          match List.rev parts with
          | [] -> "unit"
          | [ single ] -> snake_of_camel single
          | last :: prefix ->
              let modules = List.rev_map constructor_name prefix in
              String.concat "." (modules @ [ snake_of_camel last ])))

let ocaml_keywords =
  [
    "and";
    "as";
    "assert";
    "begin";
    "class";
    "constraint";
    "do";
    "done";
    "downto";
    "else";
    "end";
    "exception";
    "external";
    "false";
    "for";
    "fun";
    "function";
    "functor";
    "if";
    "in";
    "include";
    "inherit";
    "initializer";
    "land";
    "lazy";
    "let";
    "lor";
    "lxor";
    "match";
    "method";
    "mod";
    "module";
    "mutable";
    "new";
    "nonrec";
    "object";
    "of";
    "open";
    "or";
    "private";
    "rec";
    "sig";
    "struct";
    "then";
    "to";
    "true";
    "try";
    "type";
    "val";
    "virtual";
    "when";
    "while";
    "with";
  ]

let sanitize_ident name =
  let s = snake_of_camel name in
  let s = if s <> "" && s.[0] >= '0' && s.[0] <= '9' then "_" ^ s else s in
  if List.mem s ocaml_keywords then s ^ "_" else s
