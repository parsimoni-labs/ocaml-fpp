(** Topology expansion.

    A topology can contain other topologies, with [import T] or [instance T],
    and give names to ports of its instances, with [port p = i.q]. Expansion
    replaces all that by instances and connections between their ports. All the
    names in the result are qualified by their modules. This module is internal
    to the [fpp] library. *)

type t = {
  topo : Ast.def_topology;  (** The definition. *)
  full_name : string;  (** The name, qualified by its modules. *)
  own : Ast.topology_member Ast.node Ast.annotated list;
      (** The members written in the topology itself, without its parts. *)
  members : Ast.topology_member Ast.node Ast.annotated list;
      (** The members of the topology and those of each topology that it
          contains, at any depth, once. Each instance occurs once. *)
  parts : t list;  (** The topologies that it contains directly. *)
  env : Check_tu_env.tu_env;
      (** The top level of the model, where the full names resolve. *)
  components : Ast.def_component Check_env.SMap.t;
      (** The component of each instance of {!field-members}, or of a connection
          of {!field-own}, by the full name of the instance, with the ports of
          its interfaces, and port types with full names. *)
  errors : (Ast.loc * string) list;
      (** Names that are not what they should be, duplicates and cycles. *)
}
(** The type for expanded topologies. *)

val transitive_parts : t list -> t list
(** [transitive_parts parts] is the topologies that [parts] are and contain, at
    any depth, each once and after those that it contains. *)

val pp : t Fmt.t
(** [pp] formats an expanded topology as its full name and the full names of its
    instances, one per line. *)

type ctx
(** The type for expansion contexts: the expansions done so far. *)

val definition :
  Check_tu_env.group ->
  Check_tu_env.tu_env ->
  string ->
  (Check_tu_env.tu_env * Check_tu_env.symbol) option
(** [definition g root full] is {!Check_tu_env.named} of the full name [full] in
    the name group [g]. *)

val of_translation_unit : Ast.translation_unit -> ctx
(** [of_translation_unit tu] is the context of [tu]: the same for the same [tu],
    physically, while [tu] is alive, so that each topology of [tu] is expanded
    once, whichever of {!expand_all}, {!queues}, the checks or the generators
    asks for it first. *)

val root : ctx -> Check_tu_env.tu_env
(** [root ctx] is the top-level scope of the translation unit of [ctx]. *)

val expand : ctx -> string -> Check_tu_env.tu_env -> Ast.def_topology -> t
(** [expand ctx full_name env topo] expands [topo], which is defined in the
    scope [env]. *)

type instance_def = {
  inst : Ast.def_component_instance;  (** The definition, as written. *)
  inst_env : Check_tu_env.tu_env;  (** The scope of {!field-inst}. *)
  comp_name : string;  (** The full name of its component. *)
  comp : Ast.def_component;  (** Its component, as written. *)
  comp_env : Check_tu_env.tu_env;  (** The scope of {!field-comp}. *)
}
(** The type for component instances and their components, as defined. *)

val instance_def : ctx -> string -> (instance_def, string) result
(** [instance_def ctx full_name] is the component instance [full_name] and its
    component, or an error that says which one is not defined. *)

val instance :
  ctx -> string -> (Ast.def_component_instance * Ast.def_component) option
(** [instance ctx full_name] is a component instance and its component, whose
    ports are resolved as in {!t.components}. *)

val qualify :
  Check_tu_env.tu_env ->
  Check_tu_env.symbol_kind ->
  Ast.qual_ident Ast.node ->
  Ast.qual_ident Ast.node
(** [qualify env kind qi] is [qi], used in [env], with the full name of the
    definition of kind [kind] that it names, or [qi] if it names none. *)

val instance_names :
  Ast.topology_member Ast.node Ast.annotated list ->
  (string * Ast.spec_comp_instance) list
(** [instance_names members] is the instances of [members], with their names. *)

val interface_members :
  Check_tu_env.tu_env ->
  Ast.qual_ident Ast.node ->
  Ast.spec_port_instance Ast.node Ast.annotated list
(** [interface_members env qi] is the ports of the interface [qi] and of those
    that it imports, with their annotations and full names for their types. *)

val resolve_component :
  Check_tu_env.tu_env -> Ast.def_component -> Ast.def_component
(** [resolve_component env comp] is [comp], defined in the scope [env], with its
    interface imports replaced by their ports, and full names for port types. *)

type port = {
  pre : string list;  (** Its pre-annotations. *)
  spec : Ast.spec_port_instance;  (** The port instance, as written. *)
  env : Check_tu_env.tu_env;
      (** The scope where the names of {!field-spec} resolve. *)
  import : Ast.qual_ident Ast.node option;
      (** The interface import that it comes from, [None] for a port of the
          component itself. *)
}
(** The type for port instances of a component. *)

val ports : Check_tu_env.tu_env -> Ast.def_component -> port list
(** [ports env comp] is the port instances of [comp], defined in the scope
    [env], in its order, with in place of each interface import the ports of the
    interface and of those that it imports, as {!Check_tu_env.interface_ports}
    gives them. *)

val port : Ast.def_component -> string -> Ast.spec_port_instance Ast.node option
(** [port comp name] is the port instance [name] of [comp], at its specifier. *)

val special_port : Ast.def_component -> Ast.special_port_kind -> string option
(** [special_port comp kind] is the name of the special port of kind [kind] of
    [comp], if it has one. *)

val general : Ast.spec_port_instance -> Ast.port_instance_general
(** [general p] is [p] as the general port it stands for, as
    {!Check_env.general_of_special} gives a special port. *)

val port_size : Check_tu_env.tu_env -> Ast.def_component -> string -> int option
(** [port_size env comp name] is the number of ports of the port [name] of
    [comp], defined in [env], as {!Check_tu_env.port_size}; a special port is
    one. It is [None] when there is no such port or its size is not known. *)

val instance_port_size : t -> string * string -> int option
(** [instance_port_size t (i, p)] is {!port_size} of the port [p] of the
    instance [i] of [t], by full name, with the component of
    {!field-components}. *)

val topologies : Ast.translation_unit -> (string * Ast.def_topology) list
(** [topologies tu] is the topologies of [tu] and of its modules, each with its
    full name, in the order of {!expand_all}, without expanding them. *)

val expand_all : Ast.translation_unit -> t list
(** [expand_all tu] is the expansion of each topology of [tu] and of its
    modules, in the context {!of_translation_unit}. *)

val find : t list -> Ast.def_topology -> t option
(** [find ts topo] is the expansion of [topo] among [ts]: the one of [topo]
    itself, or else the one of a definition at the location of [topo]. *)

val instances : t -> (string * Ast.def_component) list
(** [instances t] is the instances of {!field-members} whose component is found,
    by full name, with their components resolved as in {!field-env}. *)

(** {1:connections Connections} *)

type endpoint = { instance : string; port : string; index : int option }
(** The type for ports of an instance, by full name, with their port number:
    [None] when none is left for it. *)

type connection = { graph : string; from : endpoint; to_ : endpoint }
(** The type for connections of the graph [graph]. *)

val connections : t -> connection list
(** [connections t] is the connections of the expanded topology [t], numbered:
    its direct connections, and those that its pattern graphs make and that are
    not already there. A pattern without targets takes every instance of
    {!t.members} that has the ports. Port numbers are assigned as in the FPP
    specification (section 5.16.2): those written in the source, then matched
    numbering for each [match p1 with p2], then the lowest free number of each
    output and [0] for each input, the connections taken in the order of section
    5.16.4. A pattern takes the ports that fpp-check takes: at its source, the
    one port of each type and direction that it needs; at each target, the
    special ports that it needs, or the ping ports of a health pattern. *)

val connection_errors : t -> (Ast.loc * string) list
(** [connection_errors t] is what [connections t] leaves out: a pattern whose
    source or explicit target lacks a port it needs, or has several, as
    fpp-check words it; and what prevents matched numbering: a connection with
    no match or several, numbers that differ or are taken, no number left. *)

val connected_instances :
  t -> connection list -> (string * Ast.def_component) list
(** [connected_instances t conns] is the instances of [t], as {!instances}, that
    a connection of [conns] goes from or to. *)

(** {1:queues Message queues} *)

(** The type for kinds of asynchronous inputs. *)
type async_kind =
  | Port  (** An asynchronous input port, general or special. *)
  | Command  (** An asynchronous command. *)
  | Internal  (** An internal port. *)
  | State_machine  (** A state machine instance. *)

type async_input = {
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

val async_inputs : Check_tu_env.tu_env -> Ast.def_component -> async_input list
(** [async_inputs env comp] is the asynchronous inputs of [comp], defined in
    [env], in its order: its asynchronous input ports, general or special, its
    asynchronous commands, its internal ports and its state machine instances.
    The ports of the interfaces it imports count once {!resolve_component} has
    put them in [comp]. *)

val queue_full : Ast.queue_full Ast.node option -> Ast.queue_full
(** [queue_full q] is the behaviour on a full queue that [q] gives, [Assert] if
    none, as the FPP specification says (section 5.4). *)

type queue = {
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
    active or queued instance of its expansion. *)
