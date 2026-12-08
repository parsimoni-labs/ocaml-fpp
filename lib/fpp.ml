(** FPP Parser.

    This module provides the main entry point for parsing FPP files using the
    Menhir-generated parser. *)

module Ast = Ast
module Check = Check
module Dot = Dot
module Fpv = Fpv
module Gen_ml = Gen_ml
module Print = Print
module Noloc = Noloc
module Model = Model

(** {1 Parse Errors} *)

type error = { msg : string; file : string; line : int; col : int }

exception Parse_error of error
exception Lexer_error = Lexer.Error

let pp_error ppf e = Fmt.pf ppf "%s:%d:%d: %s" e.file e.line e.col e.msg

let expand tu =
  let tu, _, _ = Expand.run tu in
  tu

(** {1 Parsing} *)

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

let error_of_pos msg pos =
  {
    msg;
    file = pos.Lexing.pos_fname;
    line = pos.Lexing.pos_lnum;
    col = pos.Lexing.pos_cnum - pos.Lexing.pos_bol + 1;
  }

let parse_error pos msg = raise (Parse_error (error_of_pos msg pos))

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
let check_cycle pos stack key =
  Option.iter
    (fun cycle ->
      parse_error pos
        (Fmt.str "include cycle: %s" (String.concat " includes " cycle)))
    (include_cycle stack key)

(* The location [pos] of the file name of an include specifier, in the
   inclusion that [sites] maps its file to. *)
let site sites pos =
  {
    Ast.file = pos.Lexing.pos_fname;
    line = pos.pos_lnum;
    col = pos.pos_cnum - pos.pos_bol + 1;
    included_at = List.assq_opt pos.pos_fname sites;
    expanded_at = None;
  }

(* Replace [include "file"] by the tokens of the file, whose path is relative to
   the including file. The parser takes its locations from the main [lexbuf], so
   that one is given the positions of each included token. Each inclusion names
   its file with a string of its own, which [sites] maps, by physical equality,
   to the location of the file name of its include specifier. *)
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
    let path = Filename.concat (Filename.dirname pos.Lexing.pos_fname) name in
    let key = Path.normalize path in
    let stack = !root :: List.rev_map (fun (p, _, _, _) -> p) !files in
    check_cycle pos stack key;
    let ic = try open_in path with Sys_error e -> parse_error pos e in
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
        | _ -> parse_error start "syntax error")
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
      let module I = Noloc.Map (struct
        let loc (l : Ast.loc) =
          match List.assq_opt l.file sites with
          | Some site -> { l with included_at = Some site }
          | None -> l
      end) in
      I.translation_unit tu

let parse_lexbuf ?(includes = false) lexbuf =
  let token, close, sites =
    if includes then including_lexer Lexer.token
    else (Lexer.token, ignore, ref [])
  in
  Fun.protect ~finally:close @@ fun () ->
  try
    included !sites (Parser.translation_unit (newline_aware_lexer token) lexbuf)
  with
  | Lexer.Error (msg, pos) -> raise (Parse_error (error_of_pos msg pos))
  | Parser.Error ->
      raise
        (Parse_error (error_of_pos "syntax error" lexbuf.Lexing.lex_start_p))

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

(** {1 AST Queries} *)

let unannotate_node (_, node, _) = node.Ast.data

(* Generic recursive collector over module members. *)
let rec collect f members =
  List.concat_map
    (fun ann ->
      match f (unannotate_node ann) with
      | Some x -> [ x ]
      | None -> (
          match unannotate_node ann with
          | Ast.Def_module m -> collect f m.Ast.members
          | _ -> []))
    members

let components tu =
  collect
    (function Ast.Def_component c -> Some c | _ -> None)
    tu.Ast.tu_members

let topologies tu =
  collect
    (function Ast.Def_topology t -> Some t | _ -> None)
    tu.Ast.tu_members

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
    (fun (t : Topology.t) ->
      (t.full_name, Topology.connections t.env t.members))
    (Topology.expand_all tu)

type async_kind = Topology.async_kind =
  | Port
  | Command
  | Internal
  | State_machine

type async_input = Topology.async_input = {
  kind : async_kind;
  name : string;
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
