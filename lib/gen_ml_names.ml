(* [s] in lowercase with an underscore before each uppercase letter except
   the first. *)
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

(* [s], an identifier in snake case, prefixed with [_] when it starts with a
   digit and suffixed with [_] when it is an OCaml keyword. *)
let sanitize s =
  let s = if s <> "" && s.[0] >= '0' && s.[0] <= '9' then "_" ^ s else s in
  if List.mem s ocaml_keywords then s ^ "_" else s

let snake parts = String.concat "_" (List.map snake_of_camel parts)
let value parts = sanitize (snake parts)
let unused v = "_" ^ v
let module_ parts = String.capitalize_ascii (String.concat "_" parts)
let flag parts = String.map (fun c -> if c = '_' then '-' else c) (snake parts)

let enum_constructor c =
  String.concat "_"
    (List.map
       (fun s -> String.capitalize_ascii (String.lowercase_ascii s))
       (String.split_on_char '_' c))

(* The OCaml types of FPP types: a scalar, which is also the name of its
   Cmdliner converter, or the type that a named FPP type stands for. *)
type ocaml_type = Bool | Int | Int64 | Float | String | Named

let ocaml_type : Ast.type_name -> ocaml_type = function
  | Bool -> Bool
  | Int (I8 | I16 | I32 | U8 | U16 | U32) -> Int
  | Int (I64 | U64) -> Int64
  | Float (F32 | F64) -> Float
  | String _ -> String
  | Qual _ -> Named

(* A named type is read from the command line as a string. *)
let scalar_name = function
  | Bool -> "bool"
  | Int -> "int"
  | Int64 -> "int64"
  | Float -> "float"
  | String | Named -> "string"

let ocaml_type_of_fpp_type ?(named = fun _ -> None) (tn : Ast.type_name) =
  match tn with
  | Qual qi -> (
      match named qi.data with
      | Some t -> t
      | None -> (
          let parts = List.map Ast.unnode (Ast.list_of_qual_ident qi.data) in
          match List.rev parts with
          | [] -> "unit"
          | [ single ] -> value [ single ]
          | last :: prefix ->
              let modules = List.rev_map (fun m -> module_ [ m ]) prefix in
              String.concat "." (modules @ [ value [ last ] ])))
  | _ -> scalar_name (ocaml_type tn)

let cmdliner_conv tn = scalar_name (ocaml_type tn)

(* The FPP float literal [s] as an OCaml float literal: the shortest decimal
   that reads back as the same float, with a [.] when it has no exponent. A
   binary64 float needs at most 17 significant digits. *)
let ocaml_float s =
  let x = float_of_string s in
  let rec shortest digits =
    let t = Fmt.str "%.*g" digits x in
    if digits >= 17 || float_of_string t = x then t else shortest (digits + 1)
  in
  if not (Float.is_finite x) then "infinity"
  else
    let t = shortest 1 in
    if String.exists (fun c -> c = '.' || c = 'e') t then t else t ^ "."

let literal tn (v : Check_tu_env.eval_result) =
  let signed negative s = if negative then "(" ^ s ^ ")" else s in
  let float f = signed (f < 0.) (Fmt.kstr ocaml_float "%.17g" f) in
  match (ocaml_type tn, v) with
  | Int64, Int n -> Some (signed (n < 0) (Fmt.str "%dL" n))
  | Int, Int n -> Some (signed (n < 0) (string_of_int n))
  | Float, Int n -> Some (float (Float.of_int n))
  | Float, Float f -> Some (float f)
  | Bool, Bool b -> Some (string_of_bool b)
  | (String | Named), String s -> Fmt.kstr Option.some "%S" s
  | _ -> None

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

let first_of ~key xs =
  let seen = Hashtbl.create 16 in
  List.filter
    (fun x ->
      let k = key x in
      if Hashtbl.mem seen k then false
      else (
        Hashtbl.add seen k ();
        true))
    xs

type spelling = string * Ast.ident Ast.node * string

let error ~scope loc fmt =
  Fmt.kstr (fun msg -> { Check.severity = `Error; loc; scope; msg }) fmt

let clashes ~scope ?(taken = []) kind (spellings : spelling list) =
  let seen = Hashtbl.create 16 in
  List.iter (fun n -> Hashtbl.replace seen n None) taken;
  List.filter_map
    (fun (what, id, n) ->
      match Hashtbl.find_opt seen n with
      | Some (Some first) ->
          Some
            (error ~scope id.Ast.loc "%s and %s have the same OCaml %s %s" first
               what kind n)
      | Some None ->
          Some
            (error ~scope id.Ast.loc
               "%s has the OCaml %s %s, which the generated module defines" what
               kind n)
      | None ->
          Hashtbl.replace seen n (Some what);
          None)
    spellings
