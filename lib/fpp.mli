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

    let () =
      match Fpp.components tu with
      | [ comp ] -> assert (Fpp.Ast.unnode comp.name = "Led")
      | _ -> assert false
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

type error = { msg : string; loc : Ast.loc }
(** The type for parse errors: the message [msg] at [loc]. *)

exception Parse_error of error
(** The exception for parse errors. *)

val pp_error : error Fmt.t
(** [pp_error] formats a parse error as [loc: msg], the location as
    {!Ast.pp_loc} formats it. *)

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

val merge : Ast.translation_unit list -> Ast.translation_unit
(** [merge tus] is the translation unit holding the members of [tus], in order:
    the files of [tus] read as one translation unit, as [fpp-check] reads the
    files on its command line. *)

val parse_files : string list -> (Ast.translation_unit, error list) result
(** [parse_files files] is the translation unit that [files] hold, read as one,
    as [fpp-check] reads the files on its command line: {!merge} of
    {!parse_file} [~includes:true] of each. It is [Error errs] with the parse
    error of each file that has one, in order.

    @raise Sys_error if a file cannot be opened. *)

(** {1:templates Templates} *)

val expand : Ast.translation_unit -> Ast.translation_unit
(** [expand tu] is [tu] with each template expansion specifier replaced by the
    members that it expands to: those of its template, or its own member list if
    it has one. Their names are rewritten to resolve where they land as the
    {{:https://nasa.github.io/fpp/fpp-spec.html#Scoping-of-Names_Resolution-of-Identifiers_Inside-an-Expanded-Template}FPP
     spec} resolves them inside the expansion, and each parameter of the
    template is replaced by its argument. An expansion that names no template,
    or whose arguments do not match the parameters, expands to nothing;
    {!Check.run} reports it. Template definitions are kept. The parts of a
    module opened several times are merged into the first, as {!Check.run} reads
    them. *)

(** {1:queries Queries} *)

val components : Ast.translation_unit -> Ast.def_component list
(** [components tu] is the component definitions of [tu] and of its modules. *)

val topologies : Ast.translation_unit -> Ast.def_topology list
(** [topologies tu] is the topology definitions of [tu] and of its modules, in
    source order, not expanded. *)

val port_defs : Ast.translation_unit -> Ast.def_port list
(** [port_defs tu] is the port definitions of [tu] and of its modules. *)

val constants : Ast.translation_unit -> Ast.def_constant list
(** [constants tu] is the constant definitions of [tu] and of its modules, not
    those inside a component. *)

val state_machines : Ast.translation_unit -> Ast.def_state_machine list
(** [state_machines tu] is the state machine definitions of [tu], of its modules
    and of its components, in source order. *)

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

(** The type for kinds of asynchronous inputs. *)
type async_kind = Topology.async_kind =
  | Port  (** An asynchronous input port, general or special. *)
  | Command  (** An asynchronous command. *)
  | Internal  (** An internal port. *)
  | State_machine  (** A state machine instance. *)

type async_input = Topology.async_input = {
  kind : async_kind;
  name : string;  (** The port, command or state machine instance. *)
  loc : Ast.loc;  (** Its specifier, among the members of the component. *)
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
          not a nonnegative integer. *)
  inputs : async_input list;  (** In the order of the component. *)
}
(** The type for the queue of an active or queued component instance. *)

val queues : Ast.translation_unit -> (string * queue list) list
(** [queues tu] is each topology of [tu], by full name, with the queue of each
    active or queued instance once the topology is expanded, as {!flatten}
    expands it. Sizes, priorities and queue sizes are evaluated. *)
