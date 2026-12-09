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

let name_parts qs =
  let own q = snd (Ast.split_name q) in
  let key q = snake_of_camel (own q) in
  let count = Hashtbl.create 16 in
  List.iter
    (fun q ->
      let k = key q in
      Hashtbl.replace count k
        (1 + Option.value ~default:0 (Hashtbl.find_opt count k)))
    qs;
  fun q ->
    if Hashtbl.find count (key q) > 1 then String.split_on_char '.' q
    else [ own q ]

type spelling = string * Ast.ident Ast.node * string

let error ~scope (id : Ast.ident Ast.node) fmt =
  Fmt.kstr
    (fun msg -> { Check.severity = `Error; loc = id.loc; scope; msg })
    fmt

let clashes ~scope ?(taken = []) kind (spellings : spelling list) =
  let seen = Hashtbl.create 16 in
  List.iter (fun n -> Hashtbl.replace seen n None) taken;
  List.filter_map
    (fun (what, id, n) ->
      match Hashtbl.find_opt seen n with
      | Some (Some first) ->
          Some
            (error ~scope id "%s and %s have the same OCaml %s %s" first what
               kind n)
      | Some None ->
          Some
            (error ~scope id
               "%s has the OCaml %s %s, which the generated module defines" what
               kind n)
      | None ->
          Hashtbl.replace seen n (Some what);
          None)
    spellings
