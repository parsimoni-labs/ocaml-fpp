(** FPP models.

    [Fpp] parses {{:https://nasa.github.io/fpp/fpp-users-guide.html}FPP} (F
    Prime Prime), the modelling language of NASA's F Prime flight software
    framework, and queries the result. {!Check} checks a model, {!Dot} and
    {!Fpv} render it, and {!Gen_ml} generates OCaml from it.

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
(** Abstract syntax. *)

module Check = Check
(** Static checks. *)

module Dot = Dot
(** Graphviz rendering. *)

module Fpv = Fpv
(** fprime-visual rendering. *)

module Gen_ml = Gen_ml
(** OCaml code generation. *)

module Print = Print
(** FPP source from an AST. *)

module Noloc = Noloc
(** ASTs compared without their locations. *)

module Model = Model
(** The resolved model of a topology, for code generators. *)

(** {1:errors Errors} *)

type error = { msg : string; file : string; line : int; col : int }
(** The type for parse errors: the message [msg] at [file], [line], [col]. *)

exception Parse_error of error
(** The exception for parse errors. *)

(**/**)

exception Lexer_error of string * Lexing.position

(**/**)

val pp_error : error Fmt.t
(** [pp_error] formats a parse error as [file:line:col: msg]. *)

(** {1:parsing Parsing} *)

val parse_string : ?filename:string -> string -> Ast.translation_unit
(** [parse_string ~filename s] is the translation unit in [s]. Locations name
    [filename] (defaults to ["<string>"]).

    @raise Parse_error on a lexical or syntax error. *)

val parse_file : ?includes:bool -> string -> Ast.translation_unit
(** [parse_file ~includes file] is the translation unit in [file]. With
    [includes] (defaults to [false]) each [include] specifier is replaced by the
    file it names, relative to the including file; without it, the specifier is
    kept in the result.

    @raise Parse_error
      on a lexical or syntax error, or on an included file that cannot be opened
      or that is part of an include cycle.
    @raise Sys_error if [file] cannot be opened. *)

(** {1:templates Templates} *)

val expand : Ast.translation_unit -> Ast.translation_unit
(** [expand tu] is [tu] with each template expansion specifier replaced by the
    members that it expands to: those of its template, or its own member list if
    it has one. Their names are rewritten to resolve where they land as the
    {{:https://nasa.github.io/fpp/fpp-spec.html#Scoping-of-Names_Resolution-of-Identifiers_Inside-an-Expanded-Template}FPP
     spec} resolves them inside the expansion, and each parameter of the
    template is replaced by its argument. An expansion that names no template,
    or whose arguments do not match the parameters, expands to nothing;
    {!Check.run} reports it. Template definitions are kept. *)

(** {1:queries Queries} *)

val modules : Ast.translation_unit -> Ast.def_module list
(** [modules tu] is the top-level module definitions of [tu]. *)

val components : Ast.translation_unit -> Ast.def_component list
(** [components tu] is the component definitions of [tu] and of its modules. *)

val components_with_namespace :
  Ast.translation_unit -> (string list * Ast.def_component) list
(** [components_with_namespace tu] is [(ns, c)] for each component [c] of
    [components tu], where [ns] is the names of the modules around [c]. *)

val component_namespace : Ast.translation_unit -> Ast.def_component -> string
(** [component_namespace tu c] is the [::]-separated path of the modules around
    the first component of [tu] named like [c], or [""] if it is at top level or
    absent. *)

val require_components : Ast.translation_unit -> Ast.def_component list
(** [require_components tu] is [components tu].

    @raise Parse_error if [tu] has no component. *)

val component : ?name:string -> Ast.translation_unit -> Ast.def_component
(** [component ~name tu] is the component of [tu] called [name] or, without
    [name], its only component.

    @raise Parse_error
      if [tu] has no component, none called [name], or several and no [name]. *)

val topologies : Ast.translation_unit -> Ast.def_topology list
(** [topologies tu] is the topology definitions of [tu] and of its modules. *)

(** {2:flatten Flattened topologies} *)

type endpoint = Topology.endpoint = {
  instance : string;
  port : string;
  index : int option;
}
(** The type for connection endpoints: the port [port] of the instance
    [instance], by full name, with its port number as the FPP specification
    numbers it ([None] if no number is left for it). *)

type connection = Topology.connection = {
  graph : string;
  from : endpoint;
  to_ : endpoint;
}
(** The type for connections of the graph [graph]: a direct graph, or one that a
    pattern makes (["Command"], ["Events"], ["Health"], ...). *)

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
      (** The behaviour on a full queue, [Assert] if none is given. *)
}
(** The type for inputs that put a message on their component's queue. *)

type queue = Topology.queue = {
  instance : string;  (** The instance, by full name. *)
  component : string;  (** Its component, by full name. *)
  component_kind : Ast.component_kind;
  queue_size : int option;
      (** The [queue size] of the instance, [None] if it has none or if it is
          not a constant. *)
  inputs : async_input list;  (** In the order of the component. *)
}
(** The type for the queue of an active or queued component instance. *)

val queues : Ast.translation_unit -> (string * queue list) list
(** [queues tu] is each topology of [tu], by full name, with the queue of each
    active or queued instance once the topology is expanded, as {!flatten}
    expands it. Sizes, priorities and queue sizes are evaluated. *)

val instances : Ast.translation_unit -> Ast.def_component_instance list
(** [instances tu] is the component instance definitions of [tu] and of its
    modules. *)

val port_defs : Ast.translation_unit -> Ast.def_port list
(** [port_defs tu] is the port definitions of [tu] and of its modules. *)

val enums : Ast.translation_unit -> Ast.def_enum list
(** [enums tu] is the enum definitions of [tu] and of its modules, not those
    inside a component; see {!enums_with_namespace}. *)

val structs : Ast.translation_unit -> Ast.def_struct list
(** [structs tu] is the struct definitions of [tu] and of its modules, not those
    inside a component. *)

val constants : Ast.translation_unit -> Ast.def_constant list
(** [constants tu] is the constant definitions of [tu] and of its modules, not
    those inside a component. *)

val state_machines : Ast.translation_unit -> Ast.def_state_machine list
(** [state_machines tu] is the state machine definitions of [tu] and of its
    modules, not those inside a component. *)

(** {1:helpers Expressions and types} *)

val string_of_type : Ast.type_name -> string
(** [string_of_type t] is the FPP name of [t], without the size of a string
    type. *)

val int_of_expr : Ast.expr -> int option
(** [int_of_expr e] is the value of [e] when [e] is an integer literal, possibly
    parenthesised, and [None] otherwise. *)

val string_of_expr : Ast.expr -> string
(** [string_of_expr e] is the source text of [e] when [e] is a literal, an
    identifier, a negation or a parenthesised expression of these, and [""]
    otherwise. *)

val string_of_qual_ident : Ast.qual_ident -> string
(** [string_of_qual_ident q] is [Ast.string_of_qual_ident q]. *)

(** {1:members Component members} *)

val commands : Ast.def_component -> Ast.spec_command list
(** [commands c] is the commands of component [c]. *)

val ports : Ast.def_component -> Ast.port_instance_general list
(** [ports c] is the general port instances of component [c]. *)

val events : Ast.def_component -> Ast.spec_event list
(** [events c] is the events of component [c]. *)

val telemetry : Ast.def_component -> Ast.spec_tlm_channel list
(** [telemetry c] is the telemetry channels of component [c]. *)

val params : Ast.def_component -> Ast.spec_param list
(** [params c] is the parameters of component [c]. *)

val is_input : Ast.general_port_kind -> bool
(** [is_input k] is [true] iff [k] is an input port kind. *)

val is_output : Ast.general_port_kind -> bool
(** [is_output k] is [true] iff [k] is [Output]. *)

val component_enums : Ast.def_component -> Ast.def_enum list
(** [component_enums c] is the enums defined in component [c]. *)

val enums_with_namespace :
  Ast.translation_unit -> (string list * Ast.def_enum) list
(** [enums_with_namespace tu] is [(ns, e)] for each enum [e] of [tu], of its
    modules and of its components, where [ns] is the names of the modules and
    the component around [e]. *)
