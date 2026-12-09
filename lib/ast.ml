type loc = {
  file : string;
  line : int;
  col : int;
  included_at : loc option;
  expanded_at : loc option;
}

let dummy_loc =
  { file = "<none>"; line = 0; col = 0; included_at = None; expanded_at = None }

let rec pp_loc ppf l =
  Fmt.pf ppf "%s:%d:%d" l.file l.line l.col;
  Option.iter (Fmt.pf ppf ", included at %a" pp_loc) l.included_at;
  Option.iter (Fmt.pf ppf ", expanded at %a" pp_loc) l.expanded_at

let rec tu_loc l =
  match (l.expanded_at, l.included_at) with
  | Some e, _ -> tu_loc e
  | None, Some i -> tu_loc i
  | None, None -> l

type 'a node = { loc : loc; data : 'a }

let node loc data = { loc; data }
let unnode n = n.data

type 'a annotated = string list * 'a * string list

let unannotate (_, x, _) = x

type ident = string

type qual_ident =
  | Unqualified of ident node
  | Absolute of ident node
  | Qualified of qual_ident node * ident node

type literal =
  | Int of string
  | Float of string
  | String of string
  | Bool of bool

type binop = Add | Sub | Mul | Div | Lshift | Rshift
type unop = Minus
type type_int = I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64
type type_float = F32 | F64

type expr =
  | Array of expr node list
  | Binop of expr node * binop * expr node
  | Dot of expr node * ident node
  | Ident of ident node
  | Absolute_ident of ident node
  | Literal of literal
  | Paren of expr node
  | Sizeof of type_name node
  | Struct of struct_member node list
  | Subscript of expr node * expr node
  | Unop of unop * expr node

and struct_member = { name : ident node; value : expr node }

and type_name =
  | Bool
  | Float of type_float
  | Int of type_int
  | String of expr node option
  | Qual of qual_ident node

type param_kind = Value | Ref

type formal_param = {
  kind : param_kind;
  name : ident node;
  type_ : type_name node;
}

type formal_param_list = formal_param node annotated list
type def_abs_type = { name : ident node }

type def_alias_type = {
  name : ident node;
  type_ : type_name node;
  dictionary : bool;
}

type def_array = {
  name : ident node;
  size : expr node;
  elt_type : type_name node;
  default : expr node option;
  format : string node option;
  dictionary : bool;
}

type def_enum_constant = { name : ident node; value : expr node option }

type def_enum = {
  name : ident node;
  type_ : type_name node option;
  constants : def_enum_constant node annotated list;
  default : expr node option;
  dictionary : bool;
}

type struct_type_member = {
  name : ident node;
  type_ : type_name node;
  size : expr node option;
  format : string node option;
}

type def_struct = {
  name : ident node;
  members : struct_type_member node annotated list;
  default : expr node option;
  dictionary : bool;
}

type def_constant = { name : ident node; value : expr node; dictionary : bool }

type def_port = {
  name : ident node;
  params : formal_param_list;
  return : type_name node option;
}

type queue_full = Assert | Block | Drop | Hook
type general_port_kind = Async_input | Guarded_input | Sync_input | Output

type port_instance_general = {
  kind : general_port_kind;
  name : ident node;
  size : expr node option;
  port : qual_ident node option;
  priority : expr node option;
  queue_full : queue_full node option;
}

type special_port_kind =
  | Command_recv
  | Command_reg
  | Command_resp
  | Event
  | Param_get
  | Param_set
  | Product_get
  | Product_recv
  | Product_request
  | Product_send
  | Telemetry
  | Text_event
  | Time_get

type special_input_kind = Async | Guarded | Sync

type port_instance_special = {
  input_kind : special_input_kind option;
  kind : special_port_kind;
  name : ident node;
  priority : expr node option;
  queue_full : queue_full node option;
}

type spec_port_instance =
  | General of port_instance_general
  | Special of port_instance_special

type spec_internal_port = {
  name : ident node;
  params : formal_param_list;
  priority : expr node option;
  queue_full : queue_full node option;
}

type spec_port_matching = { port1 : ident node; port2 : ident node }
type command_kind = Async | Guarded | Sync

type spec_command = {
  kind : command_kind;
  name : ident node;
  params : formal_param_list;
  opcode : expr node option;
  priority : expr node option;
  queue_full : queue_full node option;
}

type spec_param = {
  name : ident node;
  type_ : type_name node;
  default : expr node option;
  id : expr node option;
  set_opcode : expr node option;
  save_opcode : expr node option;
  external_ : bool;
}

type tlm_update = On_change | Always
type limit_kind = Red | Orange | Yellow
type tlm_limit = limit_kind node * expr node

type spec_tlm_channel = {
  name : ident node;
  type_ : type_name node;
  id : expr node option;
  update : tlm_update option;
  format : string node option;
  low : tlm_limit list;
  high : tlm_limit list;
}

type event_severity =
  | Activity_high
  | Activity_low
  | Command
  | Diagnostic
  | Fatal
  | Warning_high
  | Warning_low

type event_throttle = { count : expr node; every : expr node option }

type spec_event = {
  name : ident node;
  params : formal_param_list;
  severity : event_severity;
  id : expr node option;
  format : string node;
  throttle : event_throttle option;
}

type spec_container = {
  name : ident node;
  id : expr node option;
  default_priority : expr node option;
}

type spec_record = {
  name : ident node;
  type_ : type_name node;
  array : bool;
  id : expr node option;
}

type transition_expr = { actions : ident node list; target : qual_ident node }

type transition_or_do =
  | Transition of transition_expr node
  | Do of ident node list

type state_member =
  | Def_choice of def_choice
  | Def_state of def_state
  | Entry of ident node list
  | Exit of ident node list
  | Initial of transition_expr node
  | Transition of spec_state_transition
  | Include of string node

and spec_state_transition = {
  signal : ident node;
  guard : ident node option;
  action : transition_or_do;
}

and def_choice = {
  name : ident node;
  guard : ident node;
  if_ : transition_expr node;
  else_ : transition_expr node;
}

and def_state = {
  name : ident node;
  members : state_member node annotated list;
}

type def_action = { name : ident node; type_ : type_name node option }
type def_guard = { name : ident node; type_ : type_name node option }
type def_signal = { name : ident node; type_ : type_name node option }
type spec_initial_transition = transition_expr node

type state_machine_member =
  | Def_abs_type of def_abs_type
  | Def_action of def_action
  | Def_alias_type of def_alias_type
  | Def_array of def_array
  | Def_choice of def_choice
  | Def_constant of def_constant
  | Def_enum of def_enum
  | Def_guard of def_guard
  | Def_signal of def_signal
  | Def_state of def_state
  | Def_struct of def_struct
  | Initial of spec_initial_transition
  | Include of string node

type def_state_machine = {
  name : ident node;
  members : state_machine_member node annotated list option;
}

type spec_state_machine_instance = {
  name : ident node;
  machine : qual_ident node;
  priority : expr node option;
  queue_full : queue_full node option;
}

type component_kind = Active | Passive | Queued

type component_member =
  | Def_abs_type of def_abs_type
  | Def_alias_type of def_alias_type
  | Def_array of def_array
  | Def_constant of def_constant
  | Def_enum of def_enum
  | Def_state_machine of def_state_machine
  | Def_struct of def_struct
  | Spec_command of spec_command
  | Spec_container of spec_container
  | Spec_event of spec_event
  | Spec_internal_port of spec_internal_port
  | Spec_param of spec_param
  | Spec_port_instance of spec_port_instance
  | Spec_port_matching of spec_port_matching
  | Spec_record of spec_record
  | Spec_sm_instance of spec_state_machine_instance
  | Spec_tlm_channel of spec_tlm_channel
  | Spec_include of string node
  | Spec_import_interface of qual_ident node

type def_component = {
  kind : component_kind;
  name : ident node;
  members : component_member node annotated list;
}

type spec_init = { phase : expr node; code : string node }

type def_component_instance = {
  name : ident node;
  component : qual_ident node;
  base_id : expr node;
  impl_type : string node option;
  file : string node option;
  queue_size : expr node option;
  stack_size : expr node option;
  priority : expr node option;
  cpu : expr node option;
  init : spec_init node annotated list;
}

type port_instance_id = { component : qual_ident node; port : ident node }

type connection = {
  unmatched : bool;
  from_port : port_instance_id node;
  from_index : expr node option;
  to_port : port_instance_id node;
  to_index : expr node option;
}

type graph_pattern_kind =
  | Command
  | Event
  | Health
  | Param
  | Telemetry
  | Text_event
  | Time

type spec_connection_graph =
  | Direct of {
      graph_name : ident node;
      graph_connections : connection node annotated list;
    }
  | Pattern of {
      pattern_kind : graph_pattern_kind;
      pattern_source : qual_ident node;
      pattern_targets : qual_ident node list;
    }

type spec_comp_instance = {
  instance : qual_ident node;
  params : (ident node * expr node) list;
}

type tlm_packet = {
  name : ident node;
  id : expr node option;
  group : expr node;
  channels : qual_ident node list;
}

type tlm_packet_set_member = Packet of tlm_packet | Include of string node

type spec_tlm_packet_set = {
  name : ident node;
  members : tlm_packet_set_member node annotated list;
  omit : qual_ident node list;
}

type topology_port = { name : ident node; port : port_instance_id node }

type topology_member =
  | Comp_instance of spec_comp_instance
  | Connection_graph of spec_connection_graph
  | Include of string node
  | Port of topology_port
  | Tlm_packet_set of spec_tlm_packet_set
  | Top_import of qual_ident node

type def_topology = {
  deployment : bool;
  name : ident node;
  implements : qual_ident node list;
  members : topology_member node annotated list;
}

type def_system = { name : ident node; topology : qual_ident node }

type loc_spec_kind =
  | Component
  | Component_instance
  | Constant
  | Interface
  | Port
  | State_machine
  | System
  | Template
  | Topology
  | Type
  | Dictionary_type
  | Dictionary_constant

type spec_loc = {
  kind : loc_spec_kind;
  name : qual_ident node;
  path : string node;
}

type interface_member =
  | Port_instance of spec_port_instance
  | Import of qual_ident node

type def_interface = {
  name : ident node;
  members : interface_member node annotated list;
}

type template_param =
  | Constant_param of { name : ident node; type_ : type_name node }
  | Instance_param of { name : ident node; interface : qual_ident node }
  | Type_param of ident node

type template_arg =
  | Constant_arg of expr node
  | Instance_arg of qual_ident node
  | Type_arg of type_name node

type module_member =
  | Def_abs_type of def_abs_type
  | Def_alias_type of def_alias_type
  | Def_array of def_array
  | Def_component of def_component
  | Def_component_instance of def_component_instance
  | Def_constant of def_constant
  | Def_enum of def_enum
  | Def_interface of def_interface
  | Def_module of def_module
  | Def_module_template of def_module_template
  | Def_port of def_port
  | Def_state_machine of def_state_machine
  | Def_struct of def_struct
  | Def_system of def_system
  | Def_topology of def_topology
  | Spec_include of string node
  | Spec_loc of spec_loc
  | Spec_template_expand of spec_template_expand

and def_module_template = {
  name : ident node;
  params : template_param node annotated list;
  members : module_member node annotated list;
}

and spec_template_expand = {
  template : qual_ident node;
  args : template_arg node list;
  members : module_member node annotated list option;
}

and def_module = {
  name : ident node;
  members : module_member node annotated list;
}

type translation_unit = { tu_members : module_member node annotated list }

let list_of_qual_ident qi =
  let rec go acc = function
    | Unqualified id | Absolute id -> id :: acc
    | Qualified (q, id) -> go (id :: acc) q.data
  in
  go [] qi

let rec is_absolute = function
  | Unqualified _ -> false
  | Absolute _ -> true
  | Qualified (q, _) -> is_absolute q.data

let string_of_type_int = function
  | I8 -> "I8"
  | I16 -> "I16"
  | I32 -> "I32"
  | I64 -> "I64"
  | U8 -> "U8"
  | U16 -> "U16"
  | U32 -> "U32"
  | U64 -> "U64"

let string_of_special_port_kind = function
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

let string_of_graph_pattern_kind : graph_pattern_kind -> string = function
  | Command -> "command"
  | Event -> "event"
  | Health -> "health"
  | Param -> "param"
  | Telemetry -> "telemetry"
  | Text_event -> "text event"
  | Time -> "time"

let string_of_qual_ident qi =
  String.concat "." (List.map unnode (list_of_qual_ident qi))

let rec qual_ident_of_expr e =
  match e.data with
  | Ident id -> Some (Unqualified id)
  | Absolute_ident id -> Some (Absolute id)
  | Dot (inner, id) ->
      Option.map
        (fun q -> Qualified ({ inner with data = q }, id))
        (qual_ident_of_expr inner)
  | _ -> None

let int_literal e =
  match e.data with Literal (Int s) -> int_of_string_opt s | _ -> None

let qual_ident_of_list = function
  | [] -> invalid_arg "qual_ident_of_list: empty list"
  | id :: rest ->
      List.fold_left
        (fun acc id -> Qualified (node id.loc acc, id))
        (Unqualified id) rest

type operand =
  | Expr of expr node
  | Type_name of type_name node
  | Enum_expr of def_enum * expr node

let opt f = Option.fold ~none:[] ~some:f
let each f l = List.concat_map (fun (_, n, _) -> f n.data) l
let expr e = [ Expr e ]
let type_name t = [ Type_name t ]
let params ps = each (fun (p : formal_param) -> type_name p.type_) ps

let def_array (a : def_array) =
  expr a.size @ type_name a.elt_type @ opt expr a.default

let def_enum (e : def_enum) =
  let in_enum x = [ Enum_expr (e, x) ] in
  opt type_name e.type_
  @ each (fun (c : def_enum_constant) -> opt in_enum c.value) e.constants
  @ opt in_enum e.default

let def_struct (s : def_struct) =
  each
    (fun (m : struct_type_member) -> type_name m.type_ @ opt expr m.size)
    s.members
  @ opt expr s.default

let port_instance = function
  | General g -> opt expr g.size @ opt expr g.priority
  | Special s -> opt expr s.priority

(* The operands of a specifier of a component: those of its definitions are
   those of module members. *)
let component_member = function
  | Spec_command c -> params c.params @ opt expr c.opcode @ opt expr c.priority
  | Spec_container c -> opt expr c.id @ opt expr c.default_priority
  | Spec_event e ->
      params e.params @ opt expr e.id
      @ opt (fun t -> expr t.count @ opt expr t.every) e.throttle
  | Spec_internal_port p -> params p.params @ opt expr p.priority
  | Spec_param p ->
      type_name p.type_ @ opt expr p.default @ opt expr p.id
      @ opt expr p.set_opcode @ opt expr p.save_opcode
  | Spec_port_instance p -> port_instance p
  | Spec_record r -> type_name r.type_ @ opt expr r.id
  | Spec_sm_instance s -> opt expr s.priority
  | Spec_tlm_channel t ->
      let limits = List.concat_map (fun (_, e) -> expr e) in
      type_name t.type_ @ opt expr t.id @ limits t.low @ limits t.high
  | Def_abs_type _ | Def_alias_type _ | Def_array _ | Def_constant _
  | Def_enum _ | Def_state_machine _ | Def_struct _ | Spec_port_matching _
  | Spec_include _ | Spec_import_interface _ ->
      []

let state_machine_member = function
  | Def_action { type_; _ } | Def_guard { type_; _ } | Def_signal { type_; _ }
    ->
      opt type_name type_
  | Def_abs_type _ | Def_alias_type _ | Def_array _ | Def_choice _
  | Def_constant _ | Def_enum _ | Def_state _ | Def_struct _ | Initial _
  | Include _ ->
      []

(* The parameter overrides of an instance are OCaml values, such as [None]. *)
let topology_member = function
  | Connection_graph (Direct d) ->
      each
        (fun c -> opt expr c.from_index @ opt expr c.to_index)
        d.graph_connections
  | Tlm_packet_set s ->
      each
        (function Packet p -> opt expr p.id @ expr p.group | Include _ -> [])
        s.members
  | Comp_instance _
  | Connection_graph (Pattern _)
  | Include _ | Port _ | Top_import _ ->
      []

let operands = function
  | Def_alias_type t -> type_name t.type_
  | Def_array a -> def_array a
  | Def_component c -> each component_member c.members
  | Def_component_instance i ->
      expr i.base_id @ opt expr i.queue_size @ opt expr i.stack_size
      @ opt expr i.priority @ opt expr i.cpu
      @ each (fun (s : spec_init) -> expr s.phase) i.init
  | Def_constant c -> expr c.value
  | Def_enum e -> def_enum e
  | Def_interface i ->
      each
        (function Port_instance p -> port_instance p | Import _ -> [])
        i.members
  | Def_module_template t ->
      each
        (function
          | Constant_param { type_; _ } -> type_name type_
          | Instance_param _ | Type_param _ -> [])
        t.params
  | Def_port p -> params p.params @ opt type_name p.return
  | Def_state_machine sm -> opt (each state_machine_member) sm.members
  | Def_struct s -> def_struct s
  | Def_topology t -> each topology_member t.members
  | Def_abs_type _ | Def_module _ | Def_system _ | Spec_include _ | Spec_loc _
  | Spec_template_expand _ ->
      []
