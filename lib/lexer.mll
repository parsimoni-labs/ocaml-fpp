(** FPP Lexer. *)
{
open Parser

exception Error of string * Lexing.position

let error lexbuf msg = raise (Error (msg, lexbuf.Lexing.lex_start_p))

let string_buf = Buffer.create 256

(* The string that [rule] reads after its opening quote, located at that
   quote. *)
let string_token rule lexbuf =
  let start = lexbuf.Lexing.lex_start_p in
  Buffer.clear string_buf;
  rule lexbuf;
  lexbuf.Lexing.lex_start_p <- start;
  STRING (Buffer.contents string_buf)

(* Track whether a newline was crossed between tokens. The parser wrapper
   turns it into an end-of-line token. *)
let _saw_newline = ref false
let saw_newline () = let v = !_saw_newline in _saw_newline := false; v
let reset () = _saw_newline := false

(* A newline that does not separate tokens: in a string, or escaped. *)
let next_line lexbuf =
  let pos = lexbuf.Lexing.lex_curr_p in
  lexbuf.Lexing.lex_curr_p <- { pos with
    Lexing.pos_lnum = pos.Lexing.pos_lnum + 1;
    Lexing.pos_bol = pos.Lexing.pos_cnum;
  }

let newline lexbuf =
  _saw_newline := true;
  next_line lexbuf

let keywords = Hashtbl.create 64
let () = List.iter (fun (kw, tok) -> Hashtbl.add keywords kw tok) [
  "active", ACTIVE; "passive", PASSIVE; "queued", QUEUED;
  "action", ACTION; "array", ARRAY; "block", BLOCK;
  "choice", CHOICE; "command", COMMAND; "component", COMPONENT;
  "connections", CONNECTIONS; "constant", CONSTANT; "container", CONTAINER;
  "default", DEFAULT; "deployment", DEPLOYMENT; "dictionary", DICTIONARY; "do", DO; "else", ELSE; "enter", ENTER; "entry", ENTRY;
  "enum", ENUM; "event", EVENT; "exit", EXIT; "expand", EXPAND;
  "external", EXTERNAL;
  "guard", GUARD; "health", HEALTH; "hook", HOOK;
  "if", IF; "implements", IMPLEMENTS; "import", IMPORT; "include", INCLUDE;
  "initial", INITIAL;
  "input", INPUT; "instance", INSTANCE; "interface", INTERFACE;
  "internal", INTERNAL; "locate", LOCATE; "match", MATCH; "module", MODULE;
  "opcode", OPCODE; "output", OUTPUT; "packet", PACKET; "packets", PACKETS;
  "param", PARAM; "phase", PHASE; "port", PORT; "priority", PRIORITY;
  "product", PRODUCT;
  "record", RECORD; "recv", RECV; "ref", REF; "reg", REG;
  "request", REQUEST; "resp", RESP; "save", SAVE; "send", SEND;
  "serial", SERIAL;
  "set", SET; "get", GET; "severity", SEVERITY; "signal", SIGNAL;
  "size", SIZE; "sizeof", SIZEOF; "state", STATE; "struct", STRUCT; "system", SYSTEM;
  "telemetry", TELEMETRY; "template", TEMPLATE; "text", TEXT;
  "throttle", THROTTLE;
  "time", TIME; "topology", TOPOLOGY;
  "type", TYPE; "unmatched", UNMATCHED; "update", UPDATE; "with", WITH;
  "async", ASYNC; "sync", SYNC; "guarded", GUARDED;
  "fatal", FATAL; "warning", WARNING; "activity", ACTIVITY;
  "diagnostic", DIAGNOSTIC; "high", HIGH; "low", LOW;
  "always", ALWAYS; "change", CHANGE; "on", ON;
  "red", RED; "orange", ORANGE; "yellow", YELLOW;
  "assert", ASSERT; "at", AT; "base", BASE; "cpu", CPU; "drop", DROP;
  "every", EVERY; "format", FORMAT; "group", GROUP; "id", ID;
  "machine", MACHINE; "omit", OMIT; "queue", QUEUE; "stack", STACK;
  "true", BOOL true; "false", BOOL false;
  "U8", PRIM_TYPE "U8"; "U16", PRIM_TYPE "U16"; "U32", PRIM_TYPE "U32";
  "U64", PRIM_TYPE "U64"; "I8", PRIM_TYPE "I8"; "I16", PRIM_TYPE "I16";
  "I32", PRIM_TYPE "I32"; "I64", PRIM_TYPE "I64";
  "F32", PRIM_TYPE "F32"; "F64", PRIM_TYPE "F64";
  "bool", PRIM_TYPE "bool"; "string", STRING_KW;
]

let is_reserved s = Hashtbl.mem keywords s

let lookup_ident s =
  (* $identifier escapes keywords: $port is the identifier "port" *)
  if String.length s > 0 && s.[0] = '$' then
    IDENT (String.sub s 1 (String.length s - 1))
  else
    try Hashtbl.find keywords s with Not_found -> IDENT s
}

let digit = ['0'-'9']
let hex = ['0'-'9' 'a'-'f' 'A'-'F']
let alpha = ['a'-'z' 'A'-'Z']
let ident_start = alpha | '_' | '$'
let ident_char = alpha | digit | '_'
let int_lit = digit+ | "0x" hex+ | "0X" hex+
let float_lit = digit+ '.' digit* | '.' digit+
let ident = ident_start ident_char*
let white = [' ' '\t']+
let newline = '\r'? '\n'

rule token = parse
  | ' '+        { token lexbuf }
  | '\t'        { error lexbuf "embedded tab character: tabs are not allowed outside a string, comment or annotation" }
  | newline     { newline lexbuf; token lexbuf }
  | '\\' ' '* newline { next_line lexbuf; token lexbuf }
  | '#' [^ '\n']* { token lexbuf }
  | ';'         { SEMI }
  | '@' white? '<' { annotation_post lexbuf }
  | '@'         { annotation_pre lexbuf }
  | '{'         { LBRACE }
  | '}'         { RBRACE }
  | '['         { LBRACKET }
  | ']'         { RBRACKET }
  | '('         { LPAREN }
  | ')'         { RPAREN }
  | ':'         { COLON }
  | ','         { COMMA }
  | '.'         { DOT }
  | '='         { EQUALS }
  | "->"        { ARROW }
  | "<<"        { LSHIFT }
  | ">>"        { RSHIFT }
  | '+'         { PLUS }
  | '-'         { MINUS }
  | '*'         { STAR }
  | '/'         { SLASH }
  | "\"\"\""    { string_token multiline_string lexbuf }
  | '"'         { string_token string_literal lexbuf }
  | float_lit as f { FLOAT f }
  | int_lit as i   { INT i }
  | ident as id    { lookup_ident id }
  | eof         { EOF }
  | _ as c      { error lexbuf (Printf.sprintf "unexpected character: %c" c) }

and string_literal = parse
  | '"'         { () }
  | '\\' 'n'    { Buffer.add_char string_buf '\n'; string_literal lexbuf }
  | '\\' 't'    { Buffer.add_char string_buf '\t'; string_literal lexbuf }
  | '\\' 'r'    { Buffer.add_char string_buf '\r'; string_literal lexbuf }
  | '\\' '\\'   { Buffer.add_char string_buf '\\'; string_literal lexbuf }
  | '\\' '"'    { Buffer.add_char string_buf '"'; string_literal lexbuf }
  | newline     { error lexbuf "unterminated string" }
  | eof         { error lexbuf "unterminated string" }
  | _ as c      { Buffer.add_char string_buf c; string_literal lexbuf }

and multiline_string = parse
  | "\"\"\""    { () }
  | newline     { next_line lexbuf; Buffer.add_char string_buf '\n'; multiline_string lexbuf }
  | eof         { error lexbuf "unterminated multiline string" }
  | _ as c      { Buffer.add_char string_buf c; multiline_string lexbuf }

and annotation_pre = parse
  | white       { annotation_pre lexbuf }
  | newline     { newline lexbuf; ANNOTATION_PRE "" }
  | [^ '\n']* as s { ANNOTATION_PRE (String.trim s) }

and annotation_post = parse
  | white       { annotation_post lexbuf }
  | newline     { newline lexbuf; ANNOTATION_POST "" }
  (* Post-annotations run to end of line - don't stop at delimiters *)
  | [^ '\n']* as s { ANNOTATION_POST (String.trim s) }
