(** FPP Parser.

    This module parses {{:https://nasa.github.io/fpp/fpp-users-guide.html}FPP}
    (F Prime Prime) source files into an abstract syntax tree. FPP is the
    modeling language for NASA's F Prime flight software framework.

    The parser is implemented using Menhir and supports the full FPP grammar
    including components, topologies, ports, commands, events, telemetry,
    parameters, data products, and state machines.

    {2 Example}

    {[
    let tu =
      Fpp.parse_string
        {|port Toggle
            passive component Led {
              sync input port toggle: Toggle
            }|}

    let comp = Fpp.component tu
    let () = assert (Fpp.Ast.unnode comp.name = "Led")
    ]} *)

module Ast = Ast
module Check = Check
module Dot = Dot
module Fpv = Fpv
module Gen_ml = Gen_ml

(** {1 Parse Errors} *)

type error = { msg : string; file : string; line : int; col : int }

exception Parse_error of error
exception Lexer_error of string * Lexing.position

val pp_error : error Fmt.t
(** [pp_error] is a pretty-printer for parse errors. *)

(** {1 Parsing} *)

val parse_string : ?filename:string -> string -> Ast.translation_unit
(** [parse_string ?filename content] parses FPP content from a string.
    @raise Parse_error on syntax errors. *)

val parse_file : ?includes:bool -> string -> Ast.translation_unit
(** [parse_file filename] parses an FPP file. If [includes] is [true], each
    [include] specifier is replaced by the contents of the file it names;
    otherwise (the default) it is kept in the result.
    @raise Parse_error
      on syntax errors, or if an included file cannot be opened. *)

(** {1 AST Queries} *)

val modules : Ast.translation_unit -> Ast.def_module list
(** [modules tu] is all module definitions in [tu]. *)

val components : Ast.translation_unit -> Ast.def_component list
(** [components tu] is all component definitions in [tu]. *)

val components_with_namespace :
  Ast.translation_unit -> (string list * Ast.def_component) list
(** [components_with_namespace tu] is all components with their parent module
    path. Returns [(ns, comp)] pairs where [ns] is the list of parent module
    names. *)

val component_namespace : Ast.translation_unit -> Ast.def_component -> string
(** [component_namespace tu comp] is the C++ namespace for component [comp],
    i.e., the "::" separated parent module path. Returns "" if at top level. *)

val require_components : Ast.translation_unit -> Ast.def_component list
(** [require_components tu] is all components in [tu].
    @raise Parse_error if there is none. *)

val component : ?name:string -> Ast.translation_unit -> Ast.def_component
(** [component ?name tu] is the component named [name] in [tu], or the only one.
    @param name
      Component name to find. If omitted and exactly one component exists, that
      component is used.
    @raise Parse_error
      if no components found, name not found, or multiple components exist
      without a name specified. *)

val topologies : Ast.translation_unit -> Ast.def_topology list
(** [topologies tu] is all topology definitions in [tu]. *)

(** {2:flatten Flattened topologies} *)

type endpoint = Topology.endpoint = {
  instance : string;
  port : string;
  index : int option;
}
(** A port of a component instance, which has its full name, and its port
    number, numbered as the FPP specification says ([None] if no number is left
    for it). *)

type connection = Topology.connection = {
  graph : string;
  from : endpoint;
  to_ : endpoint;
}
(** A connection in the graph [graph]: a direct graph, or one that a pattern
    makes (["Command"], ["Events"], ["Health"], ...). *)

val flatten : Ast.translation_unit -> (string * connection list) list
(** [flatten tu] is each topology of [tu], by full name, with its connections
    once the topologies that it contains are expanded into it and its patterns
    into connections, as [fpp-to-layout] lays them out. *)

(** {2:queues Message queues} *)

type async_kind = Topology.async_kind =
  | Port  (** An asynchronous input port, general or special. *)
  | Command  (** An asynchronous command. *)
  | Internal  (** An internal port. *)
  | State_machine  (** A state machine instance. *)

type async_input = Topology.async_input = {
  kind : async_kind;
  name : string;  (** The port, command or state machine instance. *)
  port : string option;
      (** The input port its messages arrive on: {!field-name} for a port, the
          command receive port for a command, [None] for the others, which the
          component sends to itself. *)
  size : int option;  (** The number of ports, [None] if it is not known. *)
  priority : int option;  (** The priority, if one is given. *)
  queue_full : Ast.queue_full;
      (** What a full queue does: [Assert] if nothing is given. *)
}
(** An input that puts a message on its component's queue. *)

type queue = Topology.queue = {
  instance : string;  (** The instance, by full name. *)
  component : string;  (** Its component, by full name. *)
  component_kind : Ast.component_kind;
  queue_size : int option;
      (** The [queue size] of the instance, [None] if it has none or if it is
          not a constant. *)
  inputs : async_input list;  (** In the order of the component. *)
}
(** The queue of an active or queued component instance. *)

val queues : Ast.translation_unit -> (string * queue list) list
(** [queues tu] is each topology of [tu], by full name, with the queue of each
    active or queued instance once the topology is expanded, as {!flatten}
    expands it. Sizes, priorities and queue sizes are evaluated. *)

val instances : Ast.translation_unit -> Ast.def_component_instance list
(** [instances tu] is all component instance definitions in [tu]. *)

val port_defs : Ast.translation_unit -> Ast.def_port list
(** [port_defs tu] is all port definitions in [tu]. *)

val enums : Ast.translation_unit -> Ast.def_enum list
(** [enums tu] is all enum definitions in [tu]. *)

val structs : Ast.translation_unit -> Ast.def_struct list
(** [structs tu] is all struct definitions in [tu]. *)

val constants : Ast.translation_unit -> Ast.def_constant list
(** [constants tu] is all constant definitions in [tu]. *)

val state_machines : Ast.translation_unit -> Ast.def_state_machine list
(** [state_machines tu] is all state machine definitions in [tu]. *)

(** {1 AST Helpers} *)

val string_of_type : Ast.type_name -> string
(** [string_of_type t] is the string representation of FPP type [t]. *)

val int_of_expr : Ast.expr -> int option
(** [int_of_expr e] is the integer value of literal expression [e], if any. *)

val string_of_expr : Ast.expr -> string
(** [string_of_expr e] is the string representation of expression [e]. *)

val string_of_qual_ident : Ast.qual_ident -> string
(** [string_of_qual_ident q] is qualified identifier [q] as a dotted string. *)

(** {1 Component Member Extractors} *)

val commands : Ast.def_component -> Ast.spec_command list
(** [commands comp] is all command definitions in component [comp]. *)

val ports : Ast.def_component -> Ast.port_instance_general list
(** [ports comp] is all general port instances in component [comp]. *)

val events : Ast.def_component -> Ast.spec_event list
(** [events comp] is all event definitions in component [comp]. *)

val telemetry : Ast.def_component -> Ast.spec_tlm_channel list
(** [telemetry comp] is all telemetry channel definitions in component [comp].
*)

val params : Ast.def_component -> Ast.spec_param list
(** [params comp] is all parameter definitions in component [comp]. *)

val is_input : Ast.general_port_kind -> bool
(** [is_input kind] is [true] if [kind] is an input port. *)

val is_output : Ast.general_port_kind -> bool
(** [is_output kind] is [true] if [kind] is an output port. *)

val component_enums : Ast.def_component -> Ast.def_enum list
(** [component_enums comp] is enums defined within component [comp]. *)

val enums_with_namespace :
  Ast.translation_unit -> (string list * Ast.def_enum) list
(** [enums_with_namespace tu] is all enums with their parent module/component
    namespace path. *)
