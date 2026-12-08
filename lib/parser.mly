(** FPP Grammar - Menhir parser for F Prime Prime language.

    This parser produces an AST that closely follows the structure of the
    Scala FPP compiler's AST. *)

%{
open Ast

let mk_loc startpos =
  let open Lexing in
  { Ast.file = startpos.pos_fname;
    line = startpos.pos_lnum;
    col = startpos.pos_cnum - startpos.pos_bol + 1;
    included_at = None;
    expanded_at = None }

let node startpos data = { Ast.loc = mk_loc startpos; data }

(* The port [port] of the instance that [ids] name, from the top level if
   [absolute]. *)
let port_instance_id startpos ~absolute (ids, port) =
  let rec at_top = function
    | Ast.Unqualified i -> Ast.Absolute i
    | Ast.Qualified (q, i) -> Ast.Qualified ({ q with data = at_top q.data }, i)
    | Ast.Absolute _ as q -> q
  in
  let instance = Ast.qual_ident_of_list ids in
  let instance = if absolute then at_top instance else instance in
  node startpos { Ast.component = node startpos instance; port }
%}

%token <string> IDENT
%token <string> INT
%token <string> FLOAT
%token <string> STRING
%token <bool> BOOL
%token <string> PRIM_TYPE
%token <string> ANNOTATION_PRE ANNOTATION_POST

%token ACTIVE PASSIVE QUEUED
%token ACTION ARRAY CHOICE COMMAND COMPONENT CONNECTIONS CONSTANT CONTAINER
%token DEFAULT DEPLOYMENT DICTIONARY DO ELSE ENTER ENTRY ENUM EVENT EXIT EXPAND EXTERNAL GUARD HEALTH IF
%token IMPLEMENTS IMPORT INCLUDE INITIAL INPUT INSTANCE INTERFACE INTERNAL
%token LOCATE MATCH MODULE OPCODE OUTPUT PACKET PACKETS PARAM PHASE PORT PRIORITY
%token PRODUCT RECORD RECV REG REQUEST RESP SAVE SEND
%token SERIAL SET GET SEVERITY SIGNAL SIZE SIZEOF STATE STRUCT SYSTEM TELEMETRY TEMPLATE TEXT THROTTLE
%token TIME TOPOLOGY TYPE UNMATCHED UPDATE WITH
%token ASYNC SYNC GUARDED
%token FATAL WARNING ACTIVITY DIAGNOSTIC HIGH LOW
%token ALWAYS CHANGE ON
%token RED ORANGE YELLOW
%token ASSERT AT BASE BLOCK CPU DROP EVERY FORMAT GROUP HOOK ID MACHINE OMIT QUEUE REF STACK STRING_KW
%token LBRACE RBRACE LBRACKET RBRACKET LPAREN RPAREN
%token COLON COMMA DOT EQUALS ARROW PLUS MINUS STAR SLASH LSHIFT RSHIFT SEMI EOL
%token EOF

%left LSHIFT RSHIFT
%left PLUS MINUS
%left STAR SLASH
%nonassoc UMINUS
%nonassoc LBRACKET DOT

%start <Ast.translation_unit> translation_unit

%%

translation_unit:
  ms = annotated_seq(SEMI, module_member) EOF
  { { tu_members = ms } }

(* ========== Element sequences ========== *)

(* A sequence of [X] where each element but the last ends with the
   punctuation [P] or with an end of line. *)
seq(P, X):
  | { [] }
  | x = X { [x] }
  | x = X P xs = seq(P, X) { x :: xs }
  | x = X EOL xs = seq(P, X) { x :: xs }

(* A sequence of annotated [X]. A post-annotation ends at a newline, so it
   ends its element; it may follow the punctuation. *)
annotated_seq(P, X):
  | { [] }
  | pre = annotation_pre x = X post = annotation_post { [(pre, x, post)] }
  | pre = annotation_pre x = X post = annotation_post EOL
    xs = annotated_seq(P, X)
    { (pre, x, post) :: xs }
  | pre = annotation_pre x = X P post = annotation_post option(EOL)
    xs = annotated_seq(P, X)
    { (pre, x, post) :: xs }

(* ========== Annotations ========== *)

annotation_pre:
  | { [] }
  | a = ANNOTATION_PRE rest = annotation_pre { a :: rest }

annotation_post:
  | { [] }
  | a = ANNOTATION_POST rest = annotation_post { a :: rest }

(* ========== Identifiers ========== *)

(* Every keyword is reserved: [$] escapes one into an identifier, in the
   lexer. *)
ident:
  s = IDENT { node $startpos s }

qual_ident:
  | i = ident { Unqualified i }
  | DOT i = ident { Absolute i }
  | q = qual_ident DOT i = ident { Qualified (node $startpos(q) q, i) }

qual_ident_node:
  q = qual_ident { node $startpos q }

(* ========== Literals and Expressions ========== *)

literal:
  | n = INT { (Int n : literal) }
  | f = FLOAT { (Float f : literal) }
  | s = STRING { (String s : literal) }
  | b = BOOL { (Bool b : literal) }

(* A binary expression is located at its operator, as in fpp-check. *)
expr_node:
  | e = expr { node $startpos e }
  | e1 = expr_node PLUS e2 = expr_node { node $startpos($2) (Binop (e1, Add, e2)) }
  | e1 = expr_node MINUS e2 = expr_node { node $startpos($2) (Binop (e1, Sub, e2)) }
  | e1 = expr_node STAR e2 = expr_node { node $startpos($2) (Binop (e1, Mul, e2)) }
  | e1 = expr_node SLASH e2 = expr_node { node $startpos($2) (Binop (e1, Div, e2)) }
  | e1 = expr_node LSHIFT e2 = expr_node
    { node $startpos($2) (Binop (e1, Lshift, e2)) }
  | e1 = expr_node RSHIFT e2 = expr_node
    { node $startpos($2) (Binop (e1, Rshift, e2)) }

expr:
  | l = literal { Literal l }
  | i = ident { Ident i }
  | DOT i = ident { Absolute_ident i }
  | LPAREN e = expr_node RPAREN { Paren e }
  | LBRACKET es = seq(COMMA, expr_node) RBRACKET { Array es }
  | LBRACE ms = seq(COMMA, struct_member_init) RBRACE { Struct ms }
  | MINUS e = expr_node %prec UMINUS { Unop (Minus, e) }
  | SIZEOF LPAREN t = type_name_node RPAREN { Sizeof t }
  | e = expr_node LBRACKET i = expr_node RBRACKET { Subscript (e, i) }
  | e = expr_node DOT i = ident { Dot (e, i) }

struct_member_init:
  n = ident EQUALS e = expr_node
  { node $startpos ({ name = n; value = e } : struct_member) }

(* ========== Type System ========== *)

type_name_node:
  t = type_name { node $startpos t }

type_name:
  | p = PRIM_TYPE {
      match p with
      | "U8" -> Int U8 | "U16" -> Int U16
      | "U32" -> Int U32 | "U64" -> Int U64
      | "I8" -> Int I8 | "I16" -> Int I16
      | "I32" -> Int I32 | "I64" -> Int I64
      | "F32" -> Float F32 | "F64" -> Float F64
      | "bool" -> Bool
      | _ -> Int U32  (* fallback *)
    }
  | STRING_KW { String None }
  | STRING_KW SIZE e = expr_node { String (Some e) }
  | q = qual_ident_node { Qual q }

(* ========== Formal Parameters ========== *)

param_kind:
  | { Value }
  | REF { Ref }

formal_param:
  k = param_kind n = ident COLON t = type_name_node
  { node $symbolstartpos { kind = k; name = n; type_ = t } }

formal_params:
  LPAREN ps = annotated_seq(COMMA, formal_param) RPAREN { ps }

formal_params_opt:
  | { [] }
  | ps = formal_params { ps }

(* ========== Common Clauses ========== *)

priority_clause: PRIORITY e = expr_node { e }
opcode_clause: OPCODE e = expr_node { e }
default_clause: DEFAULT e = expr_node { e }
id_clause: ID e = expr_node { e }
format_clause: FORMAT s = STRING { node $startpos(s) s }

queue_full:
  | ASSERT { Assert }
  | BLOCK { Block }
  | DROP { Drop }
  | HOOK { Hook }

queue_full_clause:
  q = queue_full { node $startpos q }

array_size: LBRACKET n = expr_node RBRACKET { n }

(* ========== Port Definitions ========== *)

port_def:
  PORT n = ident ps = formal_params_opt ret = option(preceded(ARROW, type_name_node))
  { node $startpos (Def_port { name = n; params = ps; return = ret }) }

(* ========== Port Instance Specifications ========== *)

general_port_kind:
  | ASYNC INPUT { Async_input }
  | GUARDED INPUT { Guarded_input }
  | SYNC INPUT { Sync_input }
  | INPUT { Sync_input }  (* default to sync *)
  | OUTPUT { Output }

port_instance_type:
  | q = qual_ident_node { Some q }
  | SERIAL { None }

port_instance_general:
  k = general_port_kind PORT n = ident COLON sz = option(array_size) pt = port_instance_type
  pri = option(priority_clause) qf = option(queue_full_clause)
  { General {
      kind = k;
      name = n;
      size = sz;
      port = pt;
      priority = pri;
      queue_full = qf;
    } }

special_port_kind:
  | COMMAND RECV { Command_recv }
  | COMMAND RESP { Command_resp }
  | COMMAND REG { Command_reg }
  | EVENT { (Event : special_port_kind) }
  | TEXT EVENT { (Text_event : special_port_kind) }
  | TIME GET { Time_get }
  | TELEMETRY { (Telemetry : special_port_kind) }
  | PARAM GET { Param_get }
  | PARAM SET { Param_set }
  | PRODUCT GET { Product_get }
  | PRODUCT RECV { Product_recv }
  | PRODUCT REQUEST { Product_request }
  | PRODUCT SEND { Product_send }

(* Special port kinds that don't conflict with other specs.
   COMMAND RECV/RESP/REG are excluded - they conflict with SYNC/ASYNC/GUARDED COMMAND
   and must be handled explicitly in comp_member. *)
special_port_kind_no_conflict:
  | TEXT EVENT { (Text_event : special_port_kind) }
  | TIME GET { Time_get }
  | PRODUCT GET { Product_get }
  | PRODUCT RECV { Product_recv }
  | PRODUCT REQUEST { Product_request }
  | PRODUCT SEND { Product_send }

(* Port instance special - inlined to avoid conflicts with option(special_input_kind) *)
(* Without input kind prefix *)
port_instance_special_no_prefix:
  k = special_port_kind PORT n = ident
  pri = option(priority_clause) qf = option(queue_full_clause)
  { Special {
      input_kind = None;
      kind = k;
      name = n;
      priority = pri;
      queue_full = qf;
    } }

(* With ASYNC prefix - only for non-conflicting kinds *)
port_instance_special_async:
  ASYNC k = special_port_kind_no_conflict PORT n = ident
  pri = option(priority_clause) qf = option(queue_full_clause)
  { Special {
      input_kind = Some Async;
      kind = k;
      name = n;
      priority = pri;
      queue_full = qf;
    } }

(* With SYNC prefix - only for non-conflicting kinds *)
port_instance_special_sync:
  SYNC k = special_port_kind_no_conflict PORT n = ident
  pri = option(priority_clause) qf = option(queue_full_clause)
  { Special {
      input_kind = Some Sync;
      kind = k;
      name = n;
      priority = pri;
      queue_full = qf;
    } }

(* With GUARDED prefix - only for non-conflicting kinds *)
port_instance_special_guarded:
  GUARDED k = special_port_kind_no_conflict PORT n = ident
  pri = option(priority_clause) qf = option(queue_full_clause)
  { Special {
      input_kind = Some Guarded;
      kind = k;
      name = n;
      priority = pri;
      queue_full = qf;
    } }

spec_port_instance:
  | p = port_instance_general { p }
  | p = port_instance_special_no_prefix { p }
  | p = port_instance_special_async { p }
  | p = port_instance_special_sync { p }
  | p = port_instance_special_guarded { p }

(* Internal port *)
spec_internal_port:
  INTERNAL PORT n = ident ps = formal_params_opt
  pri = option(priority_clause) qf = option(queue_full_clause)
  { ({ name = n;
      params = ps;
      priority = pri;
      queue_full = qf } : spec_internal_port) }

(* Port matching *)
spec_port_matching:
  MATCH p1 = ident WITH p2 = ident
  { { port1 = p1; port2 = p2 } }

(* ========== Parameter Specification ========== *)

(* Commands are inlined in comp_member to avoid conflict with COMMAND RECV/RESP/REG ports *)

set_opcode_clause: SET OPCODE e = expr_node { e }
save_opcode_clause: SAVE OPCODE e = expr_node { e }

(* Parameters are inlined in comp_member to avoid conflict with PARAM GET/SET ports *)

(* ========== Telemetry Specification ========== *)

tlm_update:
  | UPDATE ALWAYS { Always }
  | UPDATE ON CHANGE { On_change }

limit_kind:
  | RED { Red }
  | ORANGE { Orange }
  | YELLOW { Yellow }

tlm_limit:
  c = limit_kind e = expr_node
  { (node $startpos c, e) }

tlm_limits: LBRACE ls = seq(COMMA, tlm_limit) RBRACE { ls }
low_limits: LOW ls = tlm_limits { ls }
high_limits: HIGH ls = tlm_limits { ls }

spec_tlm_channel:
  TELEMETRY n = ident COLON t = type_name_node
  id = option(id_clause) upd = option(tlm_update) fmt = option(format_clause)
  lo = loption(low_limits) hi = loption(high_limits)
  { { name = n;
      type_ = t;
      id = id;
      update = upd;
      format = fmt;
      low = lo;
      high = hi } }

(* ========== Event Specification ========== *)

event_severity:
  | SEVERITY FATAL { Fatal }
  | SEVERITY WARNING HIGH { Warning_high }
  | SEVERITY WARNING LOW { Warning_low }
  | SEVERITY COMMAND { (Command : event_severity) }
  | SEVERITY ACTIVITY HIGH { Activity_high }
  | SEVERITY ACTIVITY LOW { Activity_low }
  | SEVERITY DIAGNOSTIC { Diagnostic }

throttle_timeout: EVERY e = expr_node { e }

event_throttle:
  THROTTLE n = expr_node timeout = option(throttle_timeout)
  { { count = n; every = timeout } }

spec_event:
  EVENT n = ident ps = formal_params_opt
  sev = event_severity id = option(id_clause) fmt = format_clause
  thr = option(event_throttle)
  { { name = n;
      params = ps;
      severity = sev;
      id = id;
      format = fmt;
      throttle = thr } }

(* ========== Data Product Specifications ========== *)

default_priority_clause: DEFAULT PRIORITY e = expr_node { e }

spec_container:
  PRODUCT CONTAINER n = ident id = option(id_clause) pri = option(default_priority_clause)
  { { name = n;
      id = id;
      default_priority = pri } }

array_flag:
  | { false }
  | ARRAY { true }

spec_record:
  PRODUCT RECORD n = ident COLON t = type_name_node arr = array_flag id = option(id_clause)
  { { name = n;
      type_ = t;
      array = arr;
      id = id } }

(* ========== State Machine Definitions ========== *)

(* Transition expression: actions and target *)
transition_expr:
  acts = loption(do_expr) ENTER tgt = qual_ident_node
  { node $symbolstartpos { actions = acts; target = tgt } }

do_expr:
  DO LBRACE is = seq(COMMA, ident) RBRACE { is }

(* Transition or do-action.
   Both alternatives start with a do expression; we factor the prefix
   to avoid an LR(1) conflict:
     on S do { a } enter T   →  Transition (with actions)
     on S do { a }           →  Do (internal transition)
     on S enter T            →  Transition (no actions)   *)
transition_or_do:
  | ENTER tgt = qual_ident_node
    { (Transition (node $startpos { actions = []; target = tgt }) : transition_or_do) }
  | acts = do_expr ENTER tgt = qual_ident_node
    { (Transition (node $startpos { actions = acts; target = tgt }) : transition_or_do) }
  | acts = do_expr
    { Do acts }

(* State transition specification *)
spec_state_transition:
  ON sig_ = ident grd = option(preceded(IF, ident)) act = transition_or_do
  { { signal = sig_; guard = grd; action = act } }

def_choice:
  CHOICE n = ident LBRACE IF g = ident t = transition_expr
  ELSE e = transition_expr RBRACE
  { ({ name = n; guard = g; if_ = t; else_ = e } : def_choice) }

(* State definition *)
state_member:
  | c = def_choice { node $startpos (Def_choice c : state_member) }
  | s = def_state { node $startpos (Def_state s : state_member) }
  | ENTRY acts = do_expr { node $startpos (Entry acts) }
  | EXIT acts = do_expr { node $startpos (Exit acts) }
  | INITIAL t = transition_expr { node $startpos (Initial t : state_member) }
  | t = spec_state_transition { node $startpos (Transition t) }
  | INCLUDE s = STRING { node $startpos (Include (node $startpos(s) s) : state_member) }

def_state:
  STATE n = ident ms = loption(delimited(LBRACE, annotated_seq(SEMI, state_member), RBRACE))
  { ({ name = n; members = ms } : def_state) }

(* State machine member *)
state_machine_member:
  | ACTION n = ident t = option(preceded(COLON, type_name_node))
    { node $startpos (Def_action { name = n; type_ = t }) }
  | GUARD n = ident t = option(preceded(COLON, type_name_node))
    { node $startpos (Def_guard { name = n; type_ = t }) }
  | SIGNAL n = ident t = option(preceded(COLON, type_name_node))
    { node $startpos (Def_signal { name = n; type_ = t }) }
  | c = def_choice { node $startpos (Def_choice c) }
  | s = def_state { node $startpos (Def_state s) }
  | INITIAL t = transition_expr { node $startpos (Initial t) }
  | INCLUDE s = STRING { node $startpos (Include (node $startpos(s) s) : state_machine_member) }
  (* Type definitions in state machines *)
  | d = dictionary(def_array) { let dictionary, a = d in node $startpos (Def_array { a with dictionary } : state_machine_member) }
  | d = dictionary(def_constant) { let dictionary, c = d in node $startpos (Def_constant { c with dictionary } : state_machine_member) }
  | d = dictionary(def_enum) { let dictionary, e = d in node $startpos (Def_enum { e with dictionary } : state_machine_member) }
  | d = dictionary(def_struct) { let dictionary, s = d in node $startpos (Def_struct { s with dictionary } : state_machine_member) }
  | TYPE n = ident { node $startpos (Def_abs_type { name = n } : state_machine_member) }
  | d = dictionary(def_alias_type) { let dictionary, t = d in node $startpos (Def_alias_type { t with dictionary } : state_machine_member) }

(* State machine definition *)
def_state_machine:
  STATE MACHINE n = ident body = option(delimited(LBRACE, annotated_seq(SEMI, state_machine_member), RBRACE))
  { ({ name = n; members = body } : def_state_machine) }

(* State machine instance in component *)
spec_state_machine_instance:
  STATE MACHINE INSTANCE n = ident COLON t = qual_ident_node
  pri = option(priority_clause) qf = option(queue_full_clause)
  { { name = n;
      machine = t;
      priority = pri;
      queue_full = qf } }

(* ========== Type Definitions ========== *)

(* A definition of a type or a constant, which [dictionary] may mark. The
   definition itself reads [dictionary = false]. *)
dictionary(X):
  | x = X { (false, x) }
  | DICTIONARY x = X { (true, x) }

def_alias_type:
  TYPE n = ident EQUALS t = type_name_node
  { { name = n; type_ = t; dictionary = false } }

def_array:
  ARRAY n = ident EQUALS LBRACKET sz = expr_node RBRACKET t = type_name_node
  def = option(default_clause) fmt = option(format_clause)
  { { name = n;
      size = sz;
      elt_type = t;
      default = def;
      format = fmt;
      dictionary = false } }

format_clause_opt:
  | { None }
  | FORMAT s = STRING { Some (node $startpos(s) s) }

struct_type_member:
  n = ident COLON sz = option(array_size) t = type_name_node fmt = format_clause_opt
  { node $startpos {
      name = n;
      type_ = t;
      size = sz;
      format = fmt } }

def_struct:
  STRUCT n = ident LBRACE ms = annotated_seq(COMMA, struct_type_member) RBRACE
  def = option(default_clause)
  { { name = n;
      members = ms;
      default = def;
      dictionary = false } }

def_enum_constant:
  n = ident v = option(preceded(EQUALS, expr_node))
  { node $startpos ({ name = n; value = v } : def_enum_constant) }

def_enum:
  ENUM n = ident t = option(preceded(COLON, type_name_node)) LBRACE
  cs = annotated_seq(COMMA, def_enum_constant) RBRACE
  def = option(default_clause)
  { { name = n;
      type_ = t;
      constants = cs;
      default = def;
      dictionary = false } }

def_constant:
  CONSTANT n = ident EQUALS e = expr_node
  { { name = n; value = e; dictionary = false } }

(* ========== Component Definition ========== *)

component_kind:
  | PASSIVE { Passive }
  | ACTIVE { Active }
  | QUEUED { Queued }

comp_member:
  (* Port instances - general and special without input kind prefix *)
  | p = port_instance_general { node $startpos (Spec_port_instance p) }
  | p = port_instance_special_no_prefix { node $startpos (Spec_port_instance p) }

  (* Commands - inlined to avoid conflict with COMMAND RECV/RESP/REG ports *)
  | SYNC COMMAND n = ident ps = formal_params_opt
    op = option(opcode_clause) pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_command { kind = Sync; name = n;
        params = ps; opcode = op; priority = pri; queue_full = qf }) }
  | ASYNC COMMAND n = ident ps = formal_params_opt
    op = option(opcode_clause) pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_command { kind = Async; name = n;
        params = ps; opcode = op; priority = pri; queue_full = qf }) }
  | GUARDED COMMAND n = ident ps = formal_params_opt
    op = option(opcode_clause) pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_command { kind = Guarded; name = n;
        params = ps; opcode = op; priority = pri; queue_full = qf }) }

  (* Special ports with SYNC/ASYNC/GUARDED prefix and COMMAND RECV/RESP/REG kind *)
  | SYNC COMMAND RECV PORT n = ident pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_port_instance (Special { input_kind = Some Sync;
        kind = Command_recv; name = n; priority = pri; queue_full = qf })) }
  | SYNC COMMAND RESP PORT n = ident pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_port_instance (Special { input_kind = Some Sync;
        kind = Command_resp; name = n; priority = pri; queue_full = qf })) }
  | SYNC COMMAND REG PORT n = ident pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_port_instance (Special { input_kind = Some Sync;
        kind = Command_reg; name = n; priority = pri; queue_full = qf })) }
  | ASYNC COMMAND RECV PORT n = ident pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_port_instance (Special { input_kind = Some Async;
        kind = Command_recv; name = n; priority = pri; queue_full = qf })) }
  | ASYNC COMMAND RESP PORT n = ident pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_port_instance (Special { input_kind = Some Async;
        kind = Command_resp; name = n; priority = pri; queue_full = qf })) }
  | ASYNC COMMAND REG PORT n = ident pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_port_instance (Special { input_kind = Some Async;
        kind = Command_reg; name = n; priority = pri; queue_full = qf })) }
  | GUARDED COMMAND RECV PORT n = ident pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_port_instance (Special { input_kind = Some Guarded;
        kind = Command_recv; name = n; priority = pri; queue_full = qf })) }
  | GUARDED COMMAND RESP PORT n = ident pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_port_instance (Special { input_kind = Some Guarded;
        kind = Command_resp; name = n; priority = pri; queue_full = qf })) }
  | GUARDED COMMAND REG PORT n = ident pri = option(priority_clause) qf = option(queue_full_clause)
    { node $startpos (Spec_port_instance (Special { input_kind = Some Guarded;
        kind = Command_reg; name = n; priority = pri; queue_full = qf })) }

  (* Special ports with SYNC/ASYNC/GUARDED prefix - non-conflicting kinds *)
  | p = port_instance_special_async { node $startpos (Spec_port_instance p) }
  | p = port_instance_special_sync { node $startpos (Spec_port_instance p) }
  | p = port_instance_special_guarded { node $startpos (Spec_port_instance p) }

  (* spec_param inlined to avoid conflict with param get/set ports *)
  | EXTERNAL PARAM n = ident COLON t = type_name_node
    def = option(default_clause) id = option(id_clause)
    setop = option(set_opcode_clause) saveop = option(save_opcode_clause)
    { node $startpos (Spec_param { name = n; type_ = t;
        default = def; id = id; set_opcode = setop;
        save_opcode = saveop; external_ = true }) }
  | PARAM n = ident COLON t = type_name_node
    def = option(default_clause) id = option(id_clause)
    setop = option(set_opcode_clause) saveop = option(save_opcode_clause)
    { node $startpos (Spec_param { name = n; type_ = t;
        default = def; id = id; set_opcode = setop;
        save_opcode = saveop; external_ = false }) }
  | t = spec_tlm_channel { node $startpos (Spec_tlm_channel t) }
  | e = spec_event { node $startpos (Spec_event e) }
  | i = spec_internal_port { node $startpos (Spec_internal_port i) }
  | c = spec_container { node $startpos (Spec_container c) }
  | r = spec_record { node $startpos (Spec_record r) }
  | s = def_state_machine { node $startpos (Def_state_machine s : component_member) }
  | i = spec_state_machine_instance { node $startpos (Spec_sm_instance i) }
  | m = spec_port_matching { node $startpos (Spec_port_matching m) }
  | TYPE n = ident { node $startpos (Def_abs_type { name = n } : component_member) }
  | d = dictionary(def_alias_type) { let dictionary, t = d in node $startpos (Def_alias_type { t with dictionary } : component_member) }
  | d = dictionary(def_array) { let dictionary, a = d in node $startpos (Def_array { a with dictionary } : component_member) }
  | d = dictionary(def_struct) { let dictionary, s = d in node $startpos (Def_struct { s with dictionary } : component_member) }
  | d = dictionary(def_enum) { let dictionary, e = d in node $startpos (Def_enum { e with dictionary } : component_member) }
  | d = dictionary(def_constant) { let dictionary, c = d in node $startpos (Def_constant { c with dictionary } : component_member) }
  | INCLUDE s = STRING { node $startpos (Spec_include (node $startpos(s) s) : component_member) }
  | IMPORT i = qual_ident_node { node $startpos (Spec_import_interface i) }

def_component:
  k = component_kind COMPONENT n = ident LBRACE ms = annotated_seq(SEMI, comp_member) RBRACE
  { { kind = k;
      name = n;
      members = ms } }

(* ========== Interface Definition ========== *)

intf_member:
  | p = spec_port_instance { node $startpos (Port_instance p) }
  | IMPORT i = qual_ident_node { node $startpos (Import i) }

def_interface:
  INTERFACE n = ident LBRACE ms = annotated_seq(SEMI, intf_member) RBRACE
  { ({ name = n; members = ms } : def_interface) }

(* ========== Component Instance Definition ========== *)

spec_init:
  PHASE n = expr_node s = STRING
  { node $startpos { phase = n; code = node $startpos s } }

impl_type_opt:
  | { None }
  | TYPE s = STRING { Some s }

def_component_instance:
  INSTANCE n = ident COLON t = qual_ident_node BASE ID bid = expr_node
  impl = impl_type_opt at = option(preceded(AT, STRING))
  qs = option(preceded(pair(QUEUE, SIZE), expr_node))
  ss = option(preceded(pair(STACK, SIZE), expr_node))
  pri = option(priority_clause) cpu = option(preceded(CPU, expr_node))
  inits = loption(delimited(LBRACE, annotated_seq(SEMI, spec_init), RBRACE))
  { { name = n;
      component = t;
      base_id = bid;
      impl_type = Option.map (fun s -> node $startpos s) impl;
      file = Option.map (fun s -> node $startpos s) at;
      queue_size = qs;
      stack_size = ss;
      priority = pri;
      cpu = cpu;
      init = inits } }

(* ========== Topology Definition ========== *)

(* Parse ident.ident... and split: all but last = component, last = port *)
port_instance_id:
  | ids = port_path { port_instance_id $startpos ~absolute:false ids }
  | DOT ids = port_path { port_instance_id $startpos ~absolute:true ids }

port_path:
  | i = ident DOT p = ident { ([ i ], p) }
  | i = ident DOT r = port_path { let is, p = r in (i :: is, p) }

connection:
  unm = boption(UNMATCHED)
  src = port_instance_id src_idx = option(array_size)
  ARROW
  dst = port_instance_id dst_idx = option(array_size)
  { node $symbolstartpos {
      unmatched = unm;
      from_port = src;
      from_index = src_idx;
      to_port = dst;
      to_index = dst_idx } }

graph_direct:
  CONNECTIONS n = ident LBRACE cs = annotated_seq(COMMA, connection) RBRACE
  { Direct { graph_name = n; graph_connections = cs } }

graph_pattern_kind:
  | COMMAND { Command }
  | EVENT { Event }
  | HEALTH { Health }
  | PARAM { Param }
  | TELEMETRY { Telemetry }
  | TEXT EVENT { Text_event }
  | TIME { Time }

graph_pattern:
  k = graph_pattern_kind CONNECTIONS INSTANCE src = qual_ident_node
  targets = loption(delimited(LBRACE, seq(COMMA, qual_ident_node), RBRACE))
  { Pattern {
      pattern_kind = k;
      pattern_source = src;
      pattern_targets = targets } }

spec_connection_graph:
  | g = graph_direct { g }
  | g = graph_pattern { g }

param_override:
  n = ident EQUALS e = expr_node { (n, e) }

param_override_list:
  LPAREN ps = separated_nonempty_list(COMMA, param_override) RPAREN { ps }

spec_comp_instance:
  INSTANCE inst = qual_ident_node
  ps = option(param_override_list)
  { { instance = inst;
      params = match ps with Some l -> l | None -> [] } }

tlm_packet:
  PACKET n = ident id = option(id_clause) GROUP grp = expr_node
  LBRACE cs = seq(COMMA, qual_ident_node) RBRACE
  { { name = n;
      id = id;
      group = grp;
      channels = cs } }

tlm_packet_set_member:
  | p = tlm_packet { node $startpos (Packet p) }
  | INCLUDE s = STRING { node $startpos (Include (node $startpos(s) s) : tlm_packet_set_member) }

spec_tlm_packet_set:
  TELEMETRY PACKETS n = ident LBRACE
  ms = annotated_seq(COMMA, tlm_packet_set_member) RBRACE
  om = loption(preceded(OMIT, delimited(LBRACE, seq(COMMA, qual_ident_node), RBRACE)))
  { { name = n;
      members = ms;
      omit = om } }

topo_member:
  | c = spec_comp_instance { node $startpos (Comp_instance c) }
  | g = spec_connection_graph { node $startpos (Connection_graph g) }
  | IMPORT t = qual_ident_node { node $startpos (Top_import t) }
  | INCLUDE s = STRING { node $startpos (Include (node $startpos(s) s)) }
  | p = spec_tlm_packet_set { node $startpos (Tlm_packet_set p) }
  | PORT n = ident EQUALS p = port_instance_id { node $startpos (Port { name = n; port = p } : topology_member) }

implements:
  | { [] }
  | IMPLEMENTS is = seq(COMMA, qual_ident_node) { is }

(* Two productions, so that a topology starts at its first token: an empty
   [boption(DEPLOYMENT)] would start it at the token before. *)
def_topology:
  | t = topology_body
    { let n, is, ms = t in
      { deployment = false; name = n; implements = is; members = ms } }
  | DEPLOYMENT t = topology_body
    { let n, is, ms = t in
      { deployment = true; name = n; implements = is; members = ms } }

topology_body:
  TOPOLOGY n = ident is = implements
  LBRACE ms = annotated_seq(SEMI, topo_member) RBRACE
  { (n, is, ms) }

def_system:
  SYSTEM n = ident COLON t = qual_ident_node
  { { name = n; topology = t } }

(* ========== Location Specifiers ========== *)

loc_spec_kind:
  | COMPONENT { Component }
  | INSTANCE { Component_instance }
  | CONSTANT { Constant }
  | DICTIONARY TYPE { Dictionary_type }
  | DICTIONARY CONSTANT { Dictionary_constant }
  | INTERFACE { Interface }
  | PORT { Port }
  | STATE MACHINE { State_machine }
  | SYSTEM { System }
  | TEMPLATE { Template }
  | TOPOLOGY { Topology }
  | TYPE { Type }

spec_loc:
  LOCATE k = loc_spec_kind n = qual_ident_node AT s = STRING
  { { kind = k;
      name = n;
      path = node $startpos(s) s } }

(* ========== Module Templates ========== *)

template_param:
  | CONSTANT n = ident COLON t = type_name_node
    { node $startpos (Constant_param { name = n; type_ = t }) }
  | INSTANCE n = ident COLON i = qual_ident_node
    { node $startpos (Instance_param { name = n; interface = i }) }
  | TYPE n = ident { node $startpos (Type_param n) }

template_params_opt:
  | { [] }
  | LPAREN ps = annotated_seq(COMMA, template_param) RPAREN { ps }

template_arg:
  | CONSTANT e = expr_node { node $startpos (Constant_arg e) }
  | INSTANCE i = qual_ident_node { node $startpos (Instance_arg i) }
  | TYPE t = type_name_node { node $startpos (Type_arg t) }

template_args_opt:
  | { [] }
  | LPAREN args = seq(COMMA, template_arg) RPAREN { args }

module_members:
  LBRACE ms = annotated_seq(SEMI, module_member) RBRACE { ms }

(* ========== Module Definition ========== *)

module_member:
  | MODULE n = ident ms = module_members
    { node $startpos (Def_module { name = n; members = ms }) }
  | MODULE TEMPLATE n = ident ps = template_params_opt ms = module_members
    { node $startpos (Def_module_template { name = n; params = ps; members = ms }) }
  | EXPAND t = qual_ident_node args = template_args_opt ms = option(module_members)
    { node $startpos (Spec_template_expand { template = t; args; members = ms }) }
  | c = def_component { node $startpos (Def_component c) }
  | i = def_interface { node $startpos (Def_interface i) }
  | t = def_topology { node $startpos (Def_topology t) }
  | s = def_system { node $startpos (Def_system s) }
  | i = def_component_instance { node $startpos (Def_component_instance i) }
  | p = port_def { p }
  | TYPE n = ident { node $startpos (Def_abs_type { name = n }) }
  | d = dictionary(def_alias_type) { let dictionary, t = d in node $startpos (Def_alias_type { t with dictionary }) }
  | d = dictionary(def_array) { let dictionary, a = d in node $startpos (Def_array { a with dictionary }) }
  | d = dictionary(def_struct) { let dictionary, s = d in node $startpos (Def_struct { s with dictionary }) }
  | d = dictionary(def_enum) { let dictionary, e = d in node $startpos (Def_enum { e with dictionary }) }
  | d = dictionary(def_constant) { let dictionary, c = d in node $startpos (Def_constant { c with dictionary }) }
  | s = def_state_machine { node $startpos (Def_state_machine s) }
  | l = spec_loc { node $startpos (Spec_loc l) }
  | INCLUDE s = STRING { node $startpos (Spec_include (node $startpos(s) s)) }

%%
