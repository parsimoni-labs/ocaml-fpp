(** FPP source printer. *)

open Ast

(* Lines are laid out by hand: [ind] is the indentation of the current line and
   [nl ind] starts the next one. No formatter box or break hint is used, so the
   raw newlines of a multi-line string never disturb the layout. *)

let nl ind ppf () =
  Fmt.string ppf "\n";
  Fmt.string ppf (String.make ind ' ')

let blank ind ppf () =
  Fmt.string ppf "\n";
  nl ind ppf ()

(* {1 Lexical elements} *)

let pp_ident ppf x =
  if Lexer.is_reserved x then Fmt.pf ppf "$%s" x else Fmt.string ppf x

let rec pp_qual_ident ppf = function
  | Unqualified x -> pp_ident ppf x.data
  | Absolute x -> Fmt.pf ppf ".%a" pp_ident x.data
  | Qualified (q, x) -> Fmt.pf ppf "%a.%a" pp_qual_ident q.data pp_ident x.data

let qi ppf q = pp_qual_ident ppf q.data
let id ppf x = pp_ident ppf x.data

let contains_sub s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  go 0

(* The lexer keeps a triple-quoted string verbatim, ending it at the first
   three quotes and reading a CR LF line end as LF. *)
let triple_quotable s =
  String.contains s '\n'
  && (not (String.contains s '\r'))
  && (not (contains_sub s {|"""|}))
  && not (String.ends_with ~suffix:{|"|} s)

let pp_string_literal ppf s =
  if triple_quotable s then Fmt.pf ppf {|"""%s"""|} s
  else begin
    Fmt.string ppf {|"|};
    String.iter
      (function
        | '"' -> Fmt.string ppf {|\"|}
        | '\\' -> Fmt.string ppf {|\\|}
        | '\n' -> Fmt.string ppf {|\n|}
        | '\r' -> Fmt.string ppf {|\r|}
        | c -> Fmt.char ppf c)
      s;
    Fmt.string ppf {|"|}
  end

let sl ppf s = pp_string_literal ppf s.data

(* {1 Expressions} *)

let binop_prec = function
  | Lshift | Rshift -> 1
  | Add | Sub -> 2
  | Mul | Div -> 3

let binop = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Lshift -> "<<"
  | Rshift -> ">>"

let unary_prec = 4
let postfix_prec = 5

let prec : expr -> int = function
  | Binop (_, op, _) -> binop_prec op
  | Unop _ -> unary_prec
  | Subscript _ | Dot _ -> postfix_prec
  | Array _ | Ident _ | Absolute_ident _ | Literal _ | Paren _ | Sizeof _
  | Struct _ ->
      6

let literal ppf : literal -> unit = function
  | Int s | Float s -> Fmt.string ppf s
  | String s -> pp_string_literal ppf s
  | Bool b -> Fmt.bool ppf b

let comma ppf () = Fmt.string ppf ", "

let int_type = function
  | I8 -> "I8"
  | I16 -> "I16"
  | I32 -> "I32"
  | I64 -> "I64"
  | U8 -> "U8"
  | U16 -> "U16"
  | U32 -> "U32"
  | U64 -> "U64"

(* An operand whose precedence is below [p] is parenthesised; a tree read by
   the parser never needs it, since its parentheses are [Paren] nodes. *)
let rec expr_at p ppf e =
  if prec e < p then Fmt.pf ppf "(%a)" pp_expr e else pp_expr ppf e

and pp_expr ppf : expr -> unit = function
  | Binop (l, op, r) ->
      let p = binop_prec op in
      Fmt.pf ppf "%a %s %a" (expr_at p) l.data (binop op)
        (expr_at (p + 1))
        r.data
  | Unop (Minus, e) -> Fmt.pf ppf "-%a" (expr_at unary_prec) e.data
  | Subscript (e, i) ->
      Fmt.pf ppf "%a[%a]" (expr_at postfix_prec) e.data pp_expr i.data
  | Dot ({ data = Literal (Int _ | Float _) as e; _ }, x) ->
      (* [1.x] would lex as the float [1.]. *)
      Fmt.pf ppf "%a .%a" pp_expr e id x
  | Dot (e, x) -> Fmt.pf ppf "%a.%a" (expr_at postfix_prec) e.data id x
  | Ident x -> id ppf x
  | Absolute_ident x -> Fmt.pf ppf ".%a" id x
  | Literal l -> literal ppf l
  | Paren e -> Fmt.pf ppf "(%a)" pp_expr e.data
  | Array es -> Fmt.pf ppf "[%a]" (Fmt.list ~sep:comma pp_expr_node) es
  | Struct [] -> Fmt.string ppf "{ }"
  | Struct ms ->
      let member ppf (m : struct_member node) =
        Fmt.pf ppf "%a = %a" id m.data.name pp_expr_node m.data.value
      in
      Fmt.pf ppf "{ %a }" (Fmt.list ~sep:comma member) ms
  | Sizeof t -> Fmt.pf ppf "sizeof(%a)" ty t

and pp_expr_node ppf e = pp_expr ppf e.data

and pp_type_name ppf : type_name -> unit = function
  | Bool -> Fmt.string ppf "bool"
  | Float F32 -> Fmt.string ppf "F32"
  | Float F64 -> Fmt.string ppf "F64"
  | Int t -> Fmt.string ppf (int_type t)
  | String None -> Fmt.string ppf "string"
  | String (Some e) -> Fmt.pf ppf "string size %a" pp_expr_node e
  | Qual q -> qi ppf q

and ty ppf t = pp_type_name ppf t.data

(* {1 Clauses} *)

(* [clause kw pp] prints [ kw x] for [Some x] and nothing for [None]. *)
let clause kw pp ppf = function
  | None -> ()
  | Some x -> Fmt.pf ppf " %s %a" kw pp x

let queue_full ppf q =
  Fmt.string ppf
    (match q.data with
    | Assert -> "assert"
    | Block -> "block"
    | Drop -> "drop"
    | Hook -> "hook")

let qf ppf = function None -> () | Some q -> Fmt.pf ppf " %a" queue_full q
let priority = clause "priority" pp_expr_node
let dictionary ppf d = if d then Fmt.string ppf "dictionary "

(* {1 Annotations and blocks} *)

let pre_annotation ppf a =
  if a = "" then Fmt.string ppf "@" else Fmt.pf ppf "@@ %s" a

let post_annotation ppf a =
  if a = "" then Fmt.string ppf "@<" else Fmt.pf ppf "@@< %s" a

(* Pre-annotations go on their own lines above [x], the first post-annotation
   at the end of [x]'s last line and the others on the lines below; the lexer
   reads an annotation to the end of its line. *)
let annotated pp ind ppf (pre, x, post) =
  List.iter (fun a -> Fmt.pf ppf "%a%a" pre_annotation a (nl ind) ()) pre;
  pp ind ppf x;
  List.iteri
    (fun i a ->
      if i = 0 then Fmt.string ppf " " else nl ind ppf ();
      post_annotation ppf a)
    post

(* [lines ~sep pp ind] prints one element per line at [ind], each line
   preceded by [sep]. *)
let lines ~sep pp ind ppf xs =
  List.iteri
    (fun i x ->
      if i > 0 then sep ind ppf ();
      pp ind ppf x)
    xs

(* A brace-delimited body, one element per line, indented by two. *)
let block ?(sep = nl) pp ind ppf = function
  | [] -> Fmt.string ppf "{ }"
  | xs ->
      Fmt.string ppf "{";
      nl (ind + 2) ppf ();
      lines ~sep pp (ind + 2) ppf xs;
      nl ind ppf ();
      Fmt.string ppf "}"

let members pp = block ~sep:blank (annotated pp)
let items pp = block (annotated pp)

(* Parameters stay on one line unless one of them is annotated. *)
let params param ind ppf = function
  | [] -> ()
  | ps ->
      if List.for_all (fun (pre, _, post) -> pre = [] && post = []) ps then
        Fmt.pf ppf "(%a)"
          (Fmt.list ~sep:comma (fun ppf (_, p, _) -> param 0 ppf p))
          ps
      else begin
        Fmt.string ppf "(";
        nl (ind + 2) ppf ();
        lines ~sep:nl (annotated param) (ind + 2) ppf ps;
        nl ind ppf ();
        Fmt.string ppf ")"
      end

let formal_params =
  params (fun _ ppf (p : formal_param node) ->
      let p = p.data in
      Fmt.pf ppf "%s%a: %a"
        (match p.kind with Value -> "" | Ref -> "ref ")
        id p.name ty p.type_)

(* {1 Type definitions} *)

let abs_type ppf (d : def_abs_type) = Fmt.pf ppf "type %a" id d.name

let alias_type ppf (d : def_alias_type) =
  Fmt.pf ppf "%atype %a = %a" dictionary d.dictionary id d.name ty d.type_

let def_array ppf (d : def_array) =
  Fmt.pf ppf "%aarray %a = [%a] %a%a%a" dictionary d.dictionary id d.name
    pp_expr_node d.size ty d.elt_type
    (clause "default" pp_expr_node)
    d.default (clause "format" sl) d.format

let def_constant ppf (d : def_constant) =
  Fmt.pf ppf "%aconstant %a = %a" dictionary d.dictionary id d.name pp_expr_node
    d.value

let def_struct ind ppf (d : def_struct) =
  let member _ ppf (m : struct_type_member node) =
    let m = m.data in
    Fmt.pf ppf "%a: %a%a%a" id m.name
      (Fmt.option (fun ppf e -> Fmt.pf ppf "[%a] " pp_expr_node e))
      m.size ty m.type_ (clause "format" sl) m.format
  in
  Fmt.pf ppf "%astruct %a %a%a" dictionary d.dictionary id d.name
    (items member ind) d.members
    (clause "default" pp_expr_node)
    d.default

(* A type ascription, with no space before the colon. *)
let typed ppf = function None -> () | Some t -> Fmt.pf ppf ": %a" ty t

let def_enum ind ppf (d : def_enum) =
  let constant _ ppf (c : def_enum_constant node) =
    Fmt.pf ppf "%a%a" id c.data.name (clause "=" pp_expr_node) c.data.value
  in
  Fmt.pf ppf "%aenum %a%a %a%a" dictionary d.dictionary id d.name typed d.type_
    (items constant ind) d.constants
    (clause "default" pp_expr_node)
    d.default

(* {1 Ports} *)

let def_port ind ppf (d : def_port) =
  Fmt.pf ppf "port %a%a%a" id d.name (formal_params ind) d.params
    (clause "->" ty) d.return

let general_kind : general_port_kind -> string = function
  | Async_input -> "async input"
  | Guarded_input -> "guarded input"
  | Sync_input -> "sync input"
  | Output -> "output"

let special_kind : special_port_kind -> string = function
  | Command_recv -> "command recv"
  | Command_reg -> "command reg"
  | Command_resp -> "command resp"
  | Event -> "event"
  | Param_get -> "param get"
  | Param_set -> "param set"
  | Product_get -> "product get"
  | Product_recv -> "product recv"
  | Product_request -> "product request"
  | Product_send -> "product send"
  | Telemetry -> "telemetry"
  | Text_event -> "text event"
  | Time_get -> "time get"

let port_instance ppf : spec_port_instance -> unit = function
  | General g ->
      Fmt.pf ppf "%s port %a: %a%a%a%a" (general_kind g.kind) id g.name
        (Fmt.option (fun ppf e -> Fmt.pf ppf "[%a] " pp_expr_node e))
        g.size
        (Fmt.option ~none:(Fmt.any "serial") qi)
        g.port priority g.priority qf g.queue_full
  | Special s ->
      Fmt.pf ppf "%s%s port %a%a%a"
        (match s.input_kind with
        | None -> ""
        | Some Async -> "async "
        | Some Guarded -> "guarded "
        | Some Sync -> "sync ")
        (special_kind s.kind) id s.name priority s.priority qf s.queue_full

(* {1 State machines} *)

let actions ppf = function
  | [] -> Fmt.string ppf "{ }"
  | xs -> Fmt.pf ppf "{ %a }" (Fmt.list ~sep:comma id) xs

let transition_expr ppf (t : transition_expr node) =
  let t = t.data in
  match t.actions with
  | [] -> Fmt.pf ppf "enter %a" qi t.target
  | xs -> Fmt.pf ppf "do %a enter %a" actions xs qi t.target

(* A choice stays on one line, as the reference grammar reads no newline
   between its [if] and its [else]. *)
let def_choice ppf (c : def_choice) =
  Fmt.pf ppf "choice %a { if %a %a else %a }" id c.name id c.guard
    transition_expr c.if_ transition_expr c.else_

let rec state_member ind ppf (m : state_member node) =
  match m.data with
  | Def_choice c -> def_choice ppf c
  | Def_state s -> def_state ind ppf s
  | Entry xs -> Fmt.pf ppf "entry do %a" actions xs
  | Exit xs -> Fmt.pf ppf "exit do %a" actions xs
  | Initial t -> Fmt.pf ppf "initial %a" transition_expr t
  | Transition t ->
      Fmt.pf ppf "on %a%a %a" id t.signal (clause "if" id) t.guard
        (fun ppf (a : transition_or_do) ->
          match a with
          | Transition t -> transition_expr ppf t
          | Do xs -> Fmt.pf ppf "do %a" actions xs)
        t.action
  | Include s -> Fmt.pf ppf "include %a" sl s

and def_state ind ppf (s : def_state) =
  match s.members with
  | [] -> Fmt.pf ppf "state %a" id s.name
  | ms -> Fmt.pf ppf "state %a %a" id s.name (items state_member ind) ms

let state_machine_member ind ppf (m : state_machine_member node) =
  match m.data with
  | Def_abs_type d -> abs_type ppf d
  | Def_action d -> Fmt.pf ppf "action %a%a" id d.name typed d.type_
  | Def_alias_type d -> alias_type ppf d
  | Def_array d -> def_array ppf d
  | Def_choice c -> def_choice ppf c
  | Def_constant d -> def_constant ppf d
  | Def_enum d -> def_enum ind ppf d
  | Def_guard d -> Fmt.pf ppf "guard %a%a" id d.name typed d.type_
  | Def_signal d -> Fmt.pf ppf "signal %a%a" id d.name typed d.type_
  | Def_state s -> def_state ind ppf s
  | Def_struct d -> def_struct ind ppf d
  | Initial t -> Fmt.pf ppf "initial %a" transition_expr t
  | Include s -> Fmt.pf ppf "include %a" sl s

let def_state_machine ind ppf (d : def_state_machine) =
  match d.members with
  | None -> Fmt.pf ppf "state machine %a" id d.name
  | Some ms ->
      Fmt.pf ppf "state machine %a %a" id d.name
        (members state_machine_member ind)
        ms

(* {1 Components} *)

let severity : event_severity -> string = function
  | Activity_high -> "activity high"
  | Activity_low -> "activity low"
  | Command -> "command"
  | Diagnostic -> "diagnostic"
  | Fatal -> "fatal"
  | Warning_high -> "warning high"
  | Warning_low -> "warning low"

let limits kw ppf = function
  | [] -> ()
  | ls ->
      let limit ppf (k, e) =
        Fmt.pf ppf "%s %a"
          (match k.data with
          | Red -> "red"
          | Orange -> "orange"
          | Yellow -> "yellow")
          pp_expr_node e
      in
      Fmt.pf ppf " %s { %a }" kw (Fmt.list ~sep:comma limit) ls

let component_member_node ind ppf (m : component_member node) =
  match m.data with
  | Def_abs_type d -> abs_type ppf d
  | Def_alias_type d -> alias_type ppf d
  | Def_array d -> def_array ppf d
  | Def_constant d -> def_constant ppf d
  | Def_enum d -> def_enum ind ppf d
  | Def_state_machine d -> def_state_machine ind ppf d
  | Def_struct d -> def_struct ind ppf d
  | Spec_command c ->
      Fmt.pf ppf "%s command %a%a%a%a%a"
        (match c.kind with
        | Async -> "async"
        | Guarded -> "guarded"
        | Sync -> "sync")
        id c.name (formal_params ind) c.params
        (clause "opcode" pp_expr_node)
        c.opcode priority c.priority qf c.queue_full
  | Spec_container c ->
      Fmt.pf ppf "product container %a%a%a" id c.name (clause "id" pp_expr_node)
        c.id
        (clause "default priority" pp_expr_node)
        c.default_priority
  | Spec_event e ->
      Fmt.pf ppf "event %a%a severity %s%a format %a%a" id e.name
        (formal_params ind) e.params (severity e.severity)
        (clause "id" pp_expr_node) e.id sl e.format
        (Fmt.option (fun ppf (t : event_throttle) ->
             Fmt.pf ppf " throttle %a%a" pp_expr_node t.count
               (clause "every" pp_expr_node)
               t.every))
        e.throttle
  | Spec_internal_port p ->
      Fmt.pf ppf "internal port %a%a%a%a" id p.name (formal_params ind) p.params
        priority p.priority qf p.queue_full
  | Spec_param p ->
      Fmt.pf ppf "%sparam %a: %a%a%a%a%a"
        (if p.external_ then "external " else "")
        id p.name ty p.type_
        (clause "default" pp_expr_node)
        p.default (clause "id" pp_expr_node) p.id
        (clause "set opcode" pp_expr_node)
        p.set_opcode
        (clause "save opcode" pp_expr_node)
        p.save_opcode
  | Spec_port_instance p -> port_instance ppf p
  | Spec_port_matching m -> Fmt.pf ppf "match %a with %a" id m.port1 id m.port2
  | Spec_record r ->
      Fmt.pf ppf "product record %a: %a%s%a" id r.name ty r.type_
        (if r.array then " array" else "")
        (clause "id" pp_expr_node) r.id
  | Spec_sm_instance i ->
      Fmt.pf ppf "state machine instance %a: %a%a%a" id i.name qi i.machine
        priority i.priority qf i.queue_full
  | Spec_tlm_channel t ->
      Fmt.pf ppf "telemetry %a: %a%a%s%a%a%a" id t.name ty t.type_
        (clause "id" pp_expr_node) t.id
        (match t.update with
        | None -> ""
        | Some Always -> " update always"
        | Some On_change -> " update on change")
        (clause "format" sl) t.format (limits "low") t.low (limits "high")
        t.high
  | Spec_include s -> Fmt.pf ppf "include %a" sl s
  | Spec_import_interface q -> Fmt.pf ppf "import %a" qi q

let def_component ind ppf (c : def_component) =
  Fmt.pf ppf "%s component %a %a"
    (match c.kind with
    | Active -> "active"
    | Passive -> "passive"
    | Queued -> "queued")
    id c.name
    (members component_member_node ind)
    c.members

(* {1 Component instances} *)

let def_component_instance ind ppf (i : def_component_instance) =
  let init _ ppf (s : spec_init node) =
    Fmt.pf ppf "phase %a %a" pp_expr_node s.data.phase sl s.data.code
  in
  Fmt.pf ppf "instance %a: %a base id %a%a%a%a%a%a%a" id i.name qi i.component
    pp_expr_node i.base_id (clause "type" sl) i.impl_type (clause "at" sl)
    i.file
    (clause "queue size" pp_expr_node)
    i.queue_size
    (clause "stack size" pp_expr_node)
    i.stack_size priority i.priority
    (clause "cpu" pp_expr_node)
    i.cpu;
  match i.init with
  | [] -> ()
  | inits -> Fmt.pf ppf " %a" (items init ind) inits

(* {1 Topologies} *)

let port_instance_id ppf (p : port_instance_id node) =
  Fmt.pf ppf "%a.%a" qi p.data.component id p.data.port

let pp_index = Fmt.option (fun ppf e -> Fmt.pf ppf "[%a]" pp_expr_node e)

let connection _ ppf (c : connection node) =
  let c = c.data in
  Fmt.pf ppf "%s%a%a -> %a%a"
    (if c.unmatched then "unmatched " else "")
    port_instance_id c.from_port pp_index c.from_index port_instance_id
    c.to_port pp_index c.to_index

let pattern_kind : graph_pattern_kind -> string = function
  | Command -> "command"
  | Event -> "event"
  | Health -> "health"
  | Param -> "param"
  | Telemetry -> "telemetry"
  | Text_event -> "text event"
  | Time -> "time"

(* Telemetry channels are not comma-separated in a packet or an omit list. *)
let channels ind ppf qs = block (fun _ -> qi) ind ppf qs

let tlm_packet_set_member ind ppf (m : tlm_packet_set_member node) =
  match m.data with
  | Packet p ->
      Fmt.pf ppf "packet %a%a group %a %a" id p.name (clause "id" pp_expr_node)
        p.id pp_expr_node p.group (channels ind) p.channels
  | Include s -> Fmt.pf ppf "include %a" sl s

let topology_member_node ind ppf (m : topology_member node) =
  match m.data with
  | Comp_instance c ->
      Fmt.pf ppf "instance %a" qi c.instance;
      if c.params <> [] then
        Fmt.pf ppf "(%a)"
          (Fmt.list ~sep:comma (fun ppf (x, e) ->
               Fmt.pf ppf "%a = %a" id x pp_expr_node e))
          c.params
  | Connection_graph (Direct g) ->
      Fmt.pf ppf "connections %a %a" id g.graph_name (items connection ind)
        g.graph_connections
  | Connection_graph (Pattern p) ->
      Fmt.pf ppf "%s connections instance %a"
        (pattern_kind p.pattern_kind)
        qi p.pattern_source;
      if p.pattern_targets <> [] then
        Fmt.pf ppf " { %a }" (Fmt.list ~sep:comma qi) p.pattern_targets
  | Include s -> Fmt.pf ppf "include %a" sl s
  | Port p -> Fmt.pf ppf "port %a = %a" id p.name port_instance_id p.port
  | Tlm_packet_set s ->
      Fmt.pf ppf "telemetry packets %a %a" id s.name
        (items tlm_packet_set_member ind)
        s.members;
      if s.omit <> [] then Fmt.pf ppf " omit %a" (channels ind) s.omit
  | Top_import q -> Fmt.pf ppf "import %a" qi q

let def_topology ind ppf (t : def_topology) =
  Fmt.pf ppf "%stopology %a %a%a"
    (if t.deployment then "deployment " else "")
    id t.name
    (fun ppf -> function
      | [] -> () | is -> Fmt.pf ppf "implements %a " (Fmt.list ~sep:comma qi) is)
    t.implements
    (members topology_member_node ind)
    t.members

(* {1 Modules} *)

let loc_kind : loc_spec_kind -> string = function
  | Component -> "component"
  | Component_instance -> "instance"
  | Constant -> "constant"
  | Interface -> "interface"
  | Port -> "port"
  | State_machine -> "state machine"
  | System -> "system"
  | Template -> "template"
  | Topology -> "topology"
  | Type -> "type"
  | Dictionary_type -> "dictionary type"
  | Dictionary_constant -> "dictionary constant"

let def_interface ind ppf (i : def_interface) =
  let member _ ppf (m : interface_member node) =
    match m.data with
    | Port_instance p -> port_instance ppf p
    | Import q -> Fmt.pf ppf "import %a" qi q
  in
  Fmt.pf ppf "interface %a %a" id i.name (members member ind) i.members

let template_params =
  params (fun _ ppf (p : template_param node) ->
      match p.data with
      | Constant_param p -> Fmt.pf ppf "constant %a: %a" id p.name ty p.type_
      | Instance_param p ->
          Fmt.pf ppf "instance %a: %a" id p.name qi p.interface
      | Type_param n -> Fmt.pf ppf "type %a" id n)

let template_arg ppf (a : template_arg node) =
  match a.data with
  | Constant_arg e -> Fmt.pf ppf "constant %a" pp_expr_node e
  | Instance_arg q -> Fmt.pf ppf "instance %a" qi q
  | Type_arg t -> Fmt.pf ppf "type %a" ty t

let template_args ppf = function
  | [] -> ()
  | args -> Fmt.pf ppf "(%a)" (Fmt.list ~sep:comma template_arg) args

let rec module_member_node ind ppf (m : module_member node) =
  match m.data with
  | Def_abs_type d -> abs_type ppf d
  | Def_alias_type d -> alias_type ppf d
  | Def_array d -> def_array ppf d
  | Def_component d -> def_component ind ppf d
  | Def_component_instance d -> def_component_instance ind ppf d
  | Def_constant d -> def_constant ppf d
  | Def_enum d -> def_enum ind ppf d
  | Def_interface d -> def_interface ind ppf d
  | Def_module d ->
      Fmt.pf ppf "module %a %a" id d.name
        (members module_member_node ind)
        d.members
  | Def_module_template d ->
      Fmt.pf ppf "module template %a%a %a" id d.name (template_params ind)
        d.params
        (members module_member_node ind)
        d.members
  | Def_port d -> def_port ind ppf d
  | Def_state_machine d -> def_state_machine ind ppf d
  | Def_struct d -> def_struct ind ppf d
  | Def_system s -> Fmt.pf ppf "system %a: %a" id s.name qi s.topology
  | Def_topology d -> def_topology ind ppf d
  | Spec_include s -> Fmt.pf ppf "include %a" sl s
  | Spec_loc l ->
      Fmt.pf ppf "locate %s %a at %a" (loc_kind l.kind) qi l.name sl l.path
  | Spec_template_expand e -> (
      Fmt.pf ppf "expand %a%a" qi e.template template_args e.args;
      match e.members with
      | None -> ()
      | Some ms -> Fmt.pf ppf " %a" (members module_member_node ind) ms)

(* {1 Entry points} *)

let pp_module_member ppf m = annotated module_member_node 0 ppf m
let pp_component_member ppf m = annotated component_member_node 0 ppf m
let pp_topology_member ppf m = annotated topology_member_node 0 ppf m

(* A file: one element per line, a blank line between two, and a final
   newline unless there is no element. *)
let file pp ppf = function
  | [] -> ()
  | xs ->
      lines ~sep:blank (annotated pp) 0 ppf xs;
      Fmt.string ppf "\n"

let pp_topology_members ppf ms = file topology_member_node ppf ms
let pp_translation_unit ppf tu = file module_member_node ppf tu.tu_members
