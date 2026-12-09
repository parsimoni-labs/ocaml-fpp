module Ast = Ast
module Check = Check
module Dot = Dot
module Fpv = Fpv
module Gen_ml = Gen_ml
module Print = Print
module Noloc = Noloc
module Model = Model

type error = { msg : string; loc : Ast.loc }

exception Parse_error of error

let pp_error ppf e = Fmt.pf ppf "%a: %s" Ast.pp_loc e.loc e.msg

let expand tu =
  let tu, _, _ = Expand.run tu in
  tu

(* Newlines after these tokens make no end-of-line token. *)
let consumes_newlines_after = function
  | Parser.LPAREN | Parser.STAR | Parser.PLUS | Parser.COMMA | Parser.MINUS
  | Parser.ARROW | Parser.SLASH | Parser.COLON | Parser.SEMI | Parser.EQUALS
  | Parser.LBRACKET | Parser.LBRACE | Parser.ANNOTATION_PRE _ ->
      true
  | _ -> false

(* Newlines before these tokens make no end-of-line token either: a closing
   bracket ends its sequence, and a post-annotation belongs to the element
   before it. *)
let consumes_newlines_before = function
  | Parser.RPAREN | Parser.RBRACKET | Parser.RBRACE | Parser.ANNOTATION_POST _
  | Parser.EOF ->
      true
  | _ -> false

(* Wrap the lexer to emit an end-of-line token, which ends an element of a
   sequence, where newlines separate two tokens. *)
let newline_aware_lexer base_lexer =
  let last_token = ref Parser.LBRACE in
  let pending = ref None in
  Lexer.reset ();
  fun lexbuf ->
    let tok =
      match !pending with
      | Some tok ->
          pending := None;
          tok
      | None ->
          let tok = base_lexer lexbuf in
          if
            Lexer.saw_newline ()
            && (not (consumes_newlines_after !last_token))
            && not (consumes_newlines_before tok)
          then (
            pending := Some tok;
            Parser.EOL)
          else tok
    in
    last_token := tok;
    tok

(* The location [pos] of a file, in the inclusion that [sites] maps its file
   to. *)
let site sites pos =
  {
    Ast.file = pos.Lexing.pos_fname;
    line = pos.pos_lnum;
    col = pos.pos_cnum - pos.pos_bol + 1;
    included_at = List.assq_opt pos.pos_fname sites;
    expanded_at = None;
  }

let parse_error sites pos msg =
  raise (Parse_error { msg; loc = site sites pos })

(* The cycle that the inclusion of [key] closes in [stack], the files being
   included, outermost first. *)
let include_cycle stack key =
  let rec from = function
    | [] -> None
    | p :: _ as cycle when p = key -> Some (cycle @ [ key ])
    | _ :: rest -> from rest
  in
  from stack

(* Fails at [pos] if the inclusion of [key] closes a cycle in [stack]. *)
let check_cycle sites pos stack key =
  Option.iter
    (fun cycle ->
      parse_error sites pos
        (Fmt.str "include cycle: %s" (String.concat " includes " cycle)))
    (include_cycle stack key)

(* Replace [include "file"] by the tokens of the file, whose path, unless it is
   absolute, is relative to the including file. The parser takes its locations
   from the main [lexbuf], so that one is given the positions of each included
   token. Each inclusion names its file with a string of its own, which [sites]
   maps, by physical equality, to the location of the file name of its include
   specifier. *)
let including_lexer base_lexer =
  (* The files being included, innermost first: normalized path, channel,
     lexbuf, and the position of the main lexbuf to go back to. *)
  let files = ref [] in
  let root = ref "" in
  let sites = ref [] in
  let enter main pos name =
    (match !files with
    | [] -> root := Path.normalize pos.Lexing.pos_fname
    | _ :: _ -> ());
    let path = Path.resolve ~from:pos.Lexing.pos_fname name in
    let key = Path.normalize path in
    let stack = !root :: List.rev_map (fun (p, _, _, _) -> p) !files in
    check_cycle !sites pos stack key;
    let ic = try open_in path with Sys_error e -> parse_error !sites pos e in
    sites := (path, site !sites pos) :: !sites;
    let lexbuf = Lexing.from_channel ic in
    lexbuf.Lexing.lex_curr_p <-
      { lexbuf.Lexing.lex_curr_p with Lexing.pos_fname = path };
    files := (key, ic, lexbuf, main.Lexing.lex_curr_p) :: !files
  in
  let rec next main =
    let lexbuf =
      match !files with (_, _, lexbuf, _) :: _ -> lexbuf | [] -> main
    in
    let tok = base_lexer lexbuf in
    let start = lexbuf.Lexing.lex_start_p and stop = lexbuf.Lexing.lex_curr_p in
    match (tok, !files) with
    | Parser.INCLUDE, _ -> (
        match base_lexer lexbuf with
        | Parser.STRING name ->
            enter main lexbuf.Lexing.lex_start_p name;
            next main
        | _ -> parse_error !sites start "syntax error")
    | Parser.EOF, (_, ic, _, back) :: rest ->
        close_in ic;
        files := rest;
        if rest = [] then main.Lexing.lex_curr_p <- back;
        next main
    | _, [] -> tok
    | _, _ :: _ ->
        main.Lexing.lex_start_p <- start;
        main.Lexing.lex_curr_p <- stop;
        tok
  in
  let close () = List.iter (fun (_, ic, _, _) -> close_in ic) !files in
  (next, close, sites)

(* [tu] with each location in an included file at its include specifier. *)
let included sites tu =
  match sites with
  | [] -> tu
  | _ ->
      let location (l : Ast.loc) =
        match List.assq_opt l.file sites with
        | Some site -> { l with included_at = Some site }
        | None -> l
      in
      let m = { Ast.default_mapper with location } in
      {
        Ast.tu_members = Ast.map_members m (m.module_member m) tu.Ast.tu_members;
      }

let parse_lexbuf ?(includes = false) lexbuf =
  let token, close, sites =
    if includes then including_lexer Lexer.token
    else (Lexer.token, ignore, ref [])
  in
  Fun.protect ~finally:close @@ fun () ->
  try
    included !sites (Parser.translation_unit (newline_aware_lexer token) lexbuf)
  with
  | Lexer.Error (msg, pos) -> parse_error !sites pos msg
  | Parser.Error -> parse_error !sites lexbuf.Lexing.lex_start_p "syntax error"

let parse_string ?(filename = "<string>") content =
  let lexbuf = Lexing.from_string content in
  lexbuf.Lexing.lex_curr_p <-
    { lexbuf.Lexing.lex_curr_p with Lexing.pos_fname = filename };
  parse_lexbuf lexbuf

let parse_file ?includes filename =
  let ic = open_in filename in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let lexbuf = Lexing.from_channel ic in
      lexbuf.Lexing.lex_curr_p <-
        { lexbuf.Lexing.lex_curr_p with Lexing.pos_fname = filename };
      parse_lexbuf ?includes lexbuf)

let merge tus =
  { Ast.tu_members = List.concat_map (fun tu -> tu.Ast.tu_members) tus }

let parse_files files =
  let parse file =
    match parse_file ~includes:true file with
    | tu -> Either.Left tu
    | exception Parse_error e -> Either.Right e
  in
  match List.partition_map parse files with
  | tus, [] -> Ok (merge tus)
  | _, errors -> Error errors

let unannotate_node (_, node, _) = node.Ast.data

(* The values that [f] finds in [members] and in their modules. *)
let collect f members =
  List.filter_map (fun (_, m) -> f (unannotate_node m)) (Ast.in_modules members)

let components tu =
  collect
    (function Ast.Def_component c -> Some c | _ -> None)
    tu.Ast.tu_members

let topologies tu =
  List.map (fun (t : Topology.t) -> t.topo) (Topology.expand_all tu)

let port_defs tu =
  collect (function Ast.Def_port p -> Some p | _ -> None) tu.Ast.tu_members

let constants tu =
  collect
    (function Ast.Def_constant c -> Some c | _ -> None)
    tu.Ast.tu_members

let state_machines tu =
  collect
    (function Ast.Def_state_machine sm -> Some sm | _ -> None)
    tu.Ast.tu_members

type endpoint = Topology.endpoint = {
  instance : string;
  port : string;
  index : int option;
}

type connection = Topology.connection = {
  graph : string;
  from : endpoint;
  to_ : endpoint;
}

let flatten tu =
  List.map
    (fun (t : Topology.t) -> (t.full_name, Topology.connections t))
    (Topology.expand_all tu)

type async_kind = Topology.async_kind =
  | Port
  | Command
  | Internal
  | State_machine

type async_input = Topology.async_input = {
  kind : async_kind;
  name : string;
  loc : Ast.loc;
  port : string option;
  size : int option;
  priority : int option;
  queue_full : Ast.queue_full;
}

type queue = Topology.queue = {
  instance : string;
  component : string;
  component_kind : Ast.component_kind;
  queue_size : int option;
  inputs : async_input list;
}

let queues = Topology.queues
