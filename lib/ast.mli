(** FPP abstract syntax.

    The constructors follow the
    {{:https://github.com/nasa/fpp/tree/main/compiler/lib/src/main/scala/fpp/compiler/ast}abstract
     syntax of the FPP compiler}. Each node carries its source location
    ({!node}) and each member its annotation comments ({!annotated}). *)

(** {1:loc Locations} *)

type loc = {
  file : string;
  line : int;
  col : int;
  included_at : loc option;
  expanded_at : loc option;
}
(** The type for source locations, with lines and columns counted from 1, as
    fpp-check counts them. A node of an included file is at its place in that
    file, [included_at] the location of the file name of the include specifier.
    A node copied from a module template into an expansion is at its place in
    the template, [expanded_at] the location of the expansion. *)

val dummy_loc : loc
(** [dummy_loc] is the location of synthesised nodes. *)

val pp_loc : loc Fmt.t
(** [pp_loc] formats a location as [file:line:col], followed by
    [, included at file:line:col] for each include and
    [, expanded at file:line:col] for each expansion that it is in. *)

val tu_loc : loc -> loc
(** [tu_loc l] is the location in a translation unit that [l] is in: that of the
    expansion or of the include of [l], if any, and [l] otherwise. *)

type 'a node = { loc : loc; data : 'a }
(** The type for nodes: [data] at [loc]. *)

val node : loc -> 'a -> 'a node
(** [node loc data] is [{ loc; data }]. *)

val unnode : 'a node -> 'a
(** [unnode n] is [n.data]. *)

type 'a annotated = string list * 'a * string list
(** The type for values with the lines of their annotation comments, before
    ([@]) and after ([@<]) them. *)

val unannotate : 'a annotated -> 'a
(** [unannotate (_, x, _)] is [x]. *)

(** {1:ident Identifiers} *)

type ident = string
(** The type for identifiers. *)

(** The type for qualified identifiers: [A.b] is [Qualified (A, b)]. An absolute
    identifier [.a] names [a] at the top level, past the definitions that shadow
    it. *)
type qual_ident =
  | Unqualified of ident node
  | Absolute of ident node
  | Qualified of qual_ident node * ident node

(** {1:expr Literals and expressions} *)

(** The type for literals. Numbers keep their source text. *)
type literal =
  | Int of string
  | Float of string
  | String of string
  | Bool of bool

(** The type for binary operators. [Rshift] is the signed right shift. *)
type binop = Add | Sub | Mul | Div | Lshift | Rshift

(** The type for unary operators. *)
type unop = Minus

(** The type for FPP integer types. *)
type type_int = I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64

(** The type for FPP floating-point types. *)
type type_float = F32 | F64

(** The type for expressions. *)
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
(** The type for members [name = value] of a struct expression. *)

(** The type for type names. [String (Some n)] is a string of length at most
    [n]. *)
and type_name =
  | Bool
  | Float of type_float
  | Int of type_int
  | String of expr node option
  | Qual of qual_ident node

(** {1:params Formal parameters} *)

(** The type for kinds of formal parameters: by value, or [ref]. *)
type param_kind = Value | Ref

type formal_param = {
  kind : param_kind;
  name : ident node;
  type_ : type_name node;
}
(** The type for formal parameters. *)

type formal_param_list = formal_param node annotated list
(** The type for formal parameter lists. *)

(** {1:defs Definitions} *)

type def_abs_type = { name : ident node }
(** The type for abstract type definitions, [type T]. *)

type def_alias_type = {
  name : ident node;
  type_ : type_name node;
  dictionary : bool;
}
(** The type for type alias definitions, [type T = U]. *)

type def_array = {
  name : ident node;
  size : expr node;
  elt_type : type_name node;
  default : expr node option;
  format : string node option;
  dictionary : bool;
}
(** The type for array definitions. *)

type def_enum_constant = { name : ident node; value : expr node option }
(** The type for enum constants, with their value if one is given. *)

type def_enum = {
  name : ident node;
  type_ : type_name node option;
  constants : def_enum_constant node annotated list;
  default : expr node option;
  dictionary : bool;
}
(** The type for enum definitions. *)

type struct_type_member = {
  name : ident node;
  type_ : type_name node;
  size : expr node option;
  format : string node option;
}
(** The type for members of a struct definition. *)

type def_struct = {
  name : ident node;
  members : struct_type_member node annotated list;
  default : expr node option;
  dictionary : bool;
}
(** The type for struct definitions. *)

type def_constant = {
  name : ident node;
  value : expr node;
  type_ : type_name node option;
  dictionary : bool;
}
(** The type for constant definitions. A constant definition of the source has
    no [type_]. The definition that an expansion binds a constant template
    parameter by has the type of the parameter, and its value is the argument
    converted to that type. *)

(** {1:ports Ports} *)

type def_port = {
  name : ident node;
  params : formal_param_list;
  return : type_name node option;
}
(** The type for port definitions. *)

(** The type for the behaviour of an input on a full queue. *)
type queue_full = Assert | Block | Drop | Hook

(** The type for kinds of general ports. *)
type general_port_kind = Async_input | Guarded_input | Sync_input | Output

type port_instance_general = {
  kind : general_port_kind;
  name : ident node;
  size : expr node option;
  port : qual_ident node option;
  priority : expr node option;
  queue_full : queue_full node option;
}
(** The type for general port instances. *)

(** The type for kinds of special ports, such as [command recv]. *)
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

(** The type for input kinds of special ports. *)
type special_input_kind = Async | Guarded | Sync

type port_instance_special = {
  input_kind : special_input_kind option;
  kind : special_port_kind;
  name : ident node;
  priority : expr node option;
  queue_full : queue_full node option;
}
(** The type for special port instances. *)

(** The type for port instances. *)
type spec_port_instance =
  | General of port_instance_general
  | Special of port_instance_special

type spec_internal_port = {
  name : ident node;
  params : formal_param_list;
  priority : expr node option;
  queue_full : queue_full node option;
}
(** The type for internal ports. *)

type spec_port_matching = { port1 : ident node; port2 : ident node }
(** The type for port matching specifiers, [match port1 with port2]. *)

(** {1:cmd Commands} *)

(** The type for kinds of commands. *)
type command_kind = Async | Guarded | Sync

type spec_command = {
  kind : command_kind;
  name : ident node;
  params : formal_param_list;
  opcode : expr node option;
  priority : expr node option;
  queue_full : queue_full node option;
}
(** The type for commands. *)

(** {1:param Parameters} *)

type spec_param = {
  name : ident node;
  type_ : type_name node;
  default : expr node option;
  id : expr node option;
  set_opcode : expr node option;
  save_opcode : expr node option;
  external_ : bool;
}
(** The type for parameters. [external_] is [true] for an [external param]. *)

(** {1:tlm Telemetry} *)

(** The type for update kinds of telemetry channels. *)
type tlm_update = On_change | Always

(** The type for levels of telemetry limits. *)
type limit_kind = Red | Orange | Yellow

type tlm_limit = limit_kind node * expr node
(** The type for telemetry limits: a level and its value. *)

type spec_tlm_channel = {
  name : ident node;
  type_ : type_name node;
  id : expr node option;
  update : tlm_update option;
  format : string node option;
  low : tlm_limit list;
  high : tlm_limit list;
}
(** The type for telemetry channels. *)

(** {1:event Events} *)

(** The type for event severities. *)
type event_severity =
  | Activity_high
  | Activity_low
  | Command
  | Diagnostic
  | Fatal
  | Warning_high
  | Warning_low

type event_throttle = { count : expr node; every : expr node option }
(** The type for event throttles. *)

type spec_event = {
  name : ident node;
  params : formal_param_list;
  severity : event_severity;
  id : expr node option;
  format : string node;
  throttle : event_throttle option;
}
(** The type for events. *)

(** {1:dp Data products} *)

type spec_container = {
  name : ident node;
  id : expr node option;
  default_priority : expr node option;
}
(** The type for data product containers. *)

type spec_record = {
  name : ident node;
  type_ : type_name node;
  array : bool;
  id : expr node option;
}
(** The type for data product records. [array] is [true] for an array record. *)

(** {1:sm State machines} *)

type transition_expr = { actions : ident node list; target : qual_ident node }
(** The type for transition expressions: actions, then a target. *)

(** The type for the effects of a state transition: a transition, or actions
    only. *)
type transition_or_do =
  | Transition of transition_expr node
  | Do of ident node list

(** The type for members of a state. *)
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
(** The type for state transitions, [on signal if guard ...]. *)

and def_choice = {
  name : ident node;
  guard : ident node;
  if_ : transition_expr node;
  else_ : transition_expr node;
}
(** The type for choice definitions. A choice takes [if_] when [guard] holds and
    [else_] otherwise. *)

and def_state = {
  name : ident node;
  members : state_member node annotated list;
}
(** The type for state definitions. *)

type def_action = { name : ident node; type_ : type_name node option }
(** The type for action definitions, with their argument type if any. *)

type def_guard = { name : ident node; type_ : type_name node option }
(** The type for guard definitions, with their argument type if any. *)

type def_signal = { name : ident node; type_ : type_name node option }
(** The type for signal definitions, with their argument type if any. *)

type spec_initial_transition = transition_expr node
(** The type for initial transitions. *)

(** The type for members of a state machine body. *)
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
(** The type for state machine definitions. [members] is [None] for a state
    machine with no body. *)

type spec_state_machine_instance = {
  name : ident node;
  machine : qual_ident node;
  priority : expr node option;
  queue_full : queue_full node option;
}
(** The type for state machine instances. *)

(** {1:comp Components} *)

(** The type for kinds of components. *)
type component_kind = Active | Passive | Queued

(** The type for members of a component. *)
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
(** The type for component definitions. *)

(** {1:inst Component instances} *)

type spec_init = { phase : expr node; code : string node }
(** The type for init specifiers, [phase p "code"]. *)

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
(** The type for component instance definitions. *)

(** {1:topo Topology} *)

type port_instance_id = { component : qual_ident node; port : ident node }
(** The type for port instance identifiers, [instance.port]. *)

type connection = {
  unmatched : bool;
  from_port : port_instance_id node;
  from_index : expr node option;
  to_port : port_instance_id node;
  to_index : expr node option;
}
(** The type for connections. [unmatched] is [true] for an [unmatched]
    connection. *)

(** The type for kinds of connection graph patterns. *)
type graph_pattern_kind =
  | Command
  | Event
  | Health
  | Param
  | Telemetry
  | Text_event
  | Time

(** The type for connection graphs: a direct graph and its connections, or a
    pattern and its source and targets. *)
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
(** The type for instances of a topology, with their parameter overrides. *)

type tlm_packet = {
  name : ident node;
  id : expr node option;
  group : expr node;
  channels : qual_ident node list;
}
(** The type for telemetry packets. *)

(** The type for members of a telemetry packet set. *)
type tlm_packet_set_member = Packet of tlm_packet | Include of string node

type spec_tlm_packet_set = {
  name : ident node;
  members : tlm_packet_set_member node annotated list;
  omit : qual_ident node list;
}
(** The type for telemetry packet sets. *)

type topology_port = { name : ident node; port : port_instance_id node }
(** The type for ports of a topology, [port name = instance.port]. *)

(** The type for members of a topology. *)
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
(** The type for topology definitions. [implements] is the interfaces that the
    topology implements. *)

type def_system = { name : ident node; topology : qual_ident node }
(** The type for system definitions, [system S: T]. *)

(** {1:locspec Location specifiers} *)

(** The type for kinds of location specifiers. *)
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
(** The type for location specifiers. *)

(** {1:intf Interfaces} *)

(** The type for members of a port interface. *)
type interface_member =
  | Port_instance of spec_port_instance
  | Import of qual_ident node

type def_interface = {
  name : ident node;
  members : interface_member node annotated list;
}
(** The type for port interface definitions. *)

(** {1:templates Module templates} *)

(** The type for template parameters: [constant n: T], [instance i: I] and
    [type T]. *)
type template_param =
  | Constant_param of { name : ident node; type_ : type_name node }
  | Instance_param of { name : ident node; interface : qual_ident node }
  | Type_param of ident node

(** The type for template arguments: [constant e], [instance q] and [type T]. *)
type template_arg =
  | Constant_arg of expr node
  | Instance_arg of qual_ident node
  | Type_arg of type_name node

(** {1:mod Modules} *)

(** The type for members of a module. *)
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
(** The type for module template definitions. *)

and spec_template_expand = {
  template : qual_ident node;
  args : template_arg node list;
  members : module_member node annotated list option;
}
(** The type for template expansion specifiers. [members] is the expanded member
    list, [None] for an unexpanded template. *)

and def_module = {
  name : ident node;
  members : module_member node annotated list;
}
(** The type for module definitions. *)

(** {1:tu Translation units} *)

type translation_unit = { tu_members : module_member node annotated list }
(** The type for translation units. *)

(** {1:kw Keywords} *)

val string_of_type_int : type_int -> string
(** [string_of_type_int t] is the keyword of [t], such as ["U32"]. *)

val string_of_type_float : type_float -> string
(** [string_of_type_float t] is the keyword of [t], such as ["F32"]. *)

val string_of_limit_kind : limit_kind -> string
(** [string_of_limit_kind k] is the keyword of [k], such as ["red"]. *)

val string_of_component_kind : component_kind -> string
(** [string_of_component_kind k] is the keyword of [k], such as ["active"]. *)

val string_of_special_port_kind : special_port_kind -> string
(** [string_of_special_port_kind k] is the keywords of [k], such as
    ["command recv"]. *)

val string_of_graph_pattern_kind : graph_pattern_kind -> string
(** [string_of_graph_pattern_kind k] is the keywords of [k], such as
    ["text event"]. *)

(** {1:qual Qualified identifiers} *)

val list_of_qual_ident : qual_ident -> ident node list
(** [list_of_qual_ident qi] is the identifiers of [qi], outermost first. *)

val is_absolute : qual_ident -> bool
(** [is_absolute qi] is [true] iff [qi] starts with a dot. *)

val string_of_qual_ident : qual_ident -> string
(** [string_of_qual_ident qi] is the identifiers of [qi] joined by ["."]. The
    name of an absolute identifier is its full name. *)

val qual_ident_of_expr : expr node -> qual_ident option
(** [qual_ident_of_expr e] is the qualified identifier that [e] spells, if [e]
    is a name or a chain of member selections on one. *)

val expr_of_qual_ident : qual_ident -> expr
(** [expr_of_qual_ident q] is the expression that spells [q], the inverse of
    {!qual_ident_of_expr}. *)

val int_literal : expr node -> int option
(** [int_literal e] is the value of [e] if it is an integer literal that an
    [int] holds. *)

val in_modules :
  module_member node annotated list ->
  (string list * module_member node annotated) list
(** [in_modules ms] is each member of [ms] and of the modules in [ms], at any
    depth, with the path of the module that it is in, relative to [ms], in
    source order: a module comes before its members. *)

val port_instance_name : spec_port_instance -> ident node
(** [port_instance_name p] is the name of the port instance [p]. *)

val split_name : string -> string list * ident
(** [split_name n] is the qualifiers and the last identifier of the qualified
    name [n]: [split_name "A.B.c"] is [(["A"; "B"], "c")]. *)

val qual_ident_of_path : loc -> string list -> qual_ident
(** [qual_ident_of_path loc p] is the absolute qualified identifier of the
    definition whose qualified name is [p], outermost first, with each
    identifier at [loc]: [qual_ident_of_path loc ["A"; "b"]] is [.A.b].

    @raise Invalid_argument if [p] is empty. *)

val qual_ident_of_list : ident node list -> qual_ident
(** [qual_ident_of_list ids] is the qualified identifier whose identifiers are
    [ids], outermost first.

    @raise Invalid_argument if [ids] is empty. *)

(** {1:map Traversal} *)

type group =
  [ `Component
  | `Instance
  | `Interface
  | `Port
  | `State_machine
  | `System
  | `Template
  | `Type
  | `Value ]
(** The type for the name groups of the FPP specification, in which a use looks
    its name up: [`Value] is that of constants, [`Instance] that of component
    instances and topologies, [`Interface] that of port interfaces. *)

(** The type for the scopes that the members of a definition are in: those of a
    module, a component and a state machine, by name, and the body of an enum,
    where its constants are in scope. *)
type scope = Named of ident node | Enum of def_enum

val scope_name : scope -> ident
(** [scope_name s] is the name of the definition of [s]. *)

type mapper = {
  location : loc -> loc;  (** The location of every node. *)
  expr : mapper -> expr node -> expr node;
      (** Each expression of a slot, and each subexpression of those that
          {!default_mapper} maps. *)
  type_name : mapper -> type_name node -> type_name node;
      (** Each type name, those of [sizeof] expressions included. *)
  qual_ident : mapper -> group -> qual_ident node -> qual_ident node;
      (** Each use of a name outside expressions and type names, with the name
          group that it is in. *)
  enter : mapper -> scope -> mapper;
      (** The mapper of the members of a scope. *)
  module_member : mapper -> module_member -> module_member;
  component_member : mapper -> component_member -> component_member;
  state_machine_member : mapper -> state_machine_member -> state_machine_member;
  topology_member : mapper -> topology_member -> topology_member;
}
(** The type for mappers: a function for each kind of slot of a model, which
    gets the mapper to map what the slot holds. A mapper visits the slots of a
    node in source order. *)

val default_mapper : mapper
(** [default_mapper] rebuilds each node from what the mapper makes of its parts,
    with its location mapped by {!field-location}, which is the identity. Its
    {!field-enter} is the identity. *)

val map_members :
  mapper -> ('a -> 'a) -> 'a node annotated list -> 'a node annotated list
(** [map_members m f ms] is [ms] with [f] on each member and [m.location] on its
    location. *)

(** {1:operands Operands} *)

(** The type for the expressions and type names that a member holds. *)
type operand =
  | Expr of expr node
  | Type_name of type_name node
  | Enum_expr of def_enum * expr node
      (** An expression of the body of an enum, where its constants are in
          scope: the value of a constant, or the default. *)

val operands : module_member -> operand list
(** [operands m] is the operands of [m], in source order: the expressions and
    type names that {!default_mapper} maps in [m]. Those of a component or a
    state machine are those of its specifiers, which are in its scope: the
    operands of its definitions are those of the definitions. A module and a
    template expansion have none, a template has those of its parameters, and
    the parameter overrides of the instances of a topology, whose names can
    stand for OCaml values, are none. The type of a constant, which binds a
    template parameter, is not one: it is an operand of the template. *)

(** {1:uses Uses} *)

(** The type for the uses of names that expressions and type names hold. *)
type use =
  | Name_use of qual_ident node
      (** An expression that spells a name: an identifier, or a chain of member
          selections on one. *)
  | Type_use of type_name node  (** A type name. *)

val expr_uses : expr node -> use list
(** [expr_uses e] is the uses of [e], in source order: the names that it spells,
    whose qualifiers are not uses of their own, and the type names of its
    [sizeof] expressions, each followed by the uses of its size. *)

val type_uses : type_name node -> use list
(** [type_uses t] is [t] followed by the uses of its size, if it is a string
    type with a size. *)
