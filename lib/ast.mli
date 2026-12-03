(** FPP Abstract Syntax Tree.

    This module defines the abstract syntax tree for
    {{:https://nasa.github.io/fpp/fpp-users-guide.html}FPP} (F Prime Prime), the
    modeling language for NASA's F Prime flight software framework. The AST
    closely mirrors the
    {{:https://github.com/nasa/fpp/tree/main/compiler/lib/src/main/scala/fpp/compiler/ast}Scala
     reference implementation} but uses idiomatic OCaml patterns.

    The AST supports the full FPP language including:
    - Components (active, passive, queued)
    - Ports, commands, events, telemetry, parameters
    - Data products and state machines
    - Topologies and component instances
    - Type definitions (enums, structs, arrays) *)

(** {1:loc Location Tracking} *)

type loc = { file : string; line : int; col : int }
(** Source location. *)

val dummy_loc : loc
(** [dummy_loc] is a placeholder location for synthesized nodes. *)

type 'a node = { loc : loc; data : 'a }
(** Node with location. *)

val node : loc -> 'a -> 'a node
(** [node loc data] is a node with the given location and data. *)

val unnode : 'a node -> 'a
(** [unnode n] is the data from node [n]. *)

type 'a annotated = string list * 'a * string list
(** Pre and post comments. *)

val annotate : ?pre:string list -> ?post:string list -> 'a -> 'a annotated
(** [annotate ?pre ?post x] is [x] wrapped with optional pre and post
    annotations. *)

val unannotate : 'a annotated -> 'a
(** [unannotate a] is the value from annotated triple [a]. *)

(** {1:ident Identifiers} *)

type ident = string

type qual_ident =
  | Unqualified of ident node
  | Qualified of qual_ident node * ident node

(** {1:expr Literals and Expressions} *)

type literal =
  | Int of string
  | Float of string
  | String of string
  | Bool of bool

type binop = Add | Sub | Mul | Div
type unop = Minus
type type_int = I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64
type type_float = F32 | F64

type expr =
  | Array of expr node list
  | Binop of expr node * binop * expr node
  | Dot of expr node * ident node
  | Ident of ident node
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

(** {1:params Formal Parameters} *)

type param_kind = Value | Ref

type formal_param = {
  kind : param_kind;
  name : ident node;
  type_ : type_name node;
}

type formal_param_list = formal_param node annotated list

(** {1:defs Definitions} *)

type def_abs_type = { name : ident node; dictionary : bool }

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

(** {1:ports Port Definitions} *)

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

(** {1:cmd Command Specification} *)

type command_kind = Async | Guarded | Sync

type spec_command = {
  kind : command_kind;
  name : ident node;
  params : formal_param_list;
  opcode : expr node option;
  priority : expr node option;
  queue_full : queue_full node option;
}

(** {1:param Parameter Specification} *)

type spec_param = {
  name : ident node;
  type_ : type_name node;
  default : expr node option;
  id : expr node option;
  set_opcode : expr node option;
  save_opcode : expr node option;
  external_ : bool;
}

(** {1:tlm Telemetry Specification} *)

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

(** {1:event Event Specification} *)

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

(** {1:dp Data Products} *)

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

(** {1:sm State Machines} *)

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

and def_choice = { name : ident node; members : choice_member list }

and choice_member =
  | If of ident node option * transition_expr node
  | Else of transition_expr node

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

(** {1:comp Components} *)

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

(** {1:inst Component Instances} *)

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

(** {1:topo Topology} *)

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
  visibility : [ `Public | `Private ];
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
(** A port of the topology itself, [port name = instance.port]. *)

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
  members : topology_member node annotated list;
}

type def_system = { name : ident node; topology : qual_ident node }
(** System definition, [system S: T]. *)

(** {1:locspec Location Specifiers} *)

type loc_spec_kind =
  | Component
  | Component_instance
  | Constant
  | Interface
  | Port
  | State_machine
  | Topology
  | Type
  | Dictionary_type

type spec_loc = {
  kind : loc_spec_kind;
  name : qual_ident node;
  path : string node;
}

(** {1:intf Interfaces} *)

type interface_member =
  | Port_instance of spec_port_instance
  | Import of qual_ident node

type def_interface = {
  name : ident node;
  members : interface_member node annotated list;
}

(** {1:mod Modules} *)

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
  | Def_port of def_port
  | Def_state_machine of def_state_machine
  | Def_struct of def_struct
  | Def_system of def_system
  | Def_topology of def_topology
  | Spec_include of string node
  | Spec_loc of spec_loc

and def_module = {
  name : ident node;
  members : module_member node annotated list;
}

(** {1:tu Translation Unit} *)

type translation_unit = { tu_members : module_member node annotated list }

(** {1:util Utilities} *)

val qual_ident_to_list : qual_ident -> ident node list
(** [qual_ident_to_list qi] is the list of identifier nodes in [qi]. *)

val qual_ident_to_string : qual_ident -> string
(** [qual_ident_to_string qi] is the dot-separated string for [qi]. *)

val qual_ident_of_list : ident node list -> qual_ident
(** [qual_ident_of_list ids] is a qualified identifier from the list [ids]. *)
