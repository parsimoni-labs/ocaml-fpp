(** The resolved model of a topology.

    A topology once its expansion is resolved: each of its instances with its
    component, its constants evaluated, its ports with their sizes and port
    types, and the absolute identifiers of its commands, events, channels and
    parameters; the numbered connections between them; and the definitions of
    the port types and the data types that they use. All names are full names,
    qualified by their modules.

    This is what a code generator needs, and what [fpp-to-cpp] computes for the
    topology code it generates. *)

(** {1:types Types} *)

(** The type for data types. *)
type ty =
  | Bool
  | Int of Ast.type_int
  | Float of Ast.type_float
  | String of int option  (** With its maximum size, if one is given. *)
  | Named of string  (** A type definition, by full name. *)

type member = {
  name : string;
  type_ : ty;
  size : int option;  (** The size of a member that is an array. *)
}
(** The type for members of a structure. *)

(** The type for type definitions. *)
type typedef =
  | Alias of ty
  | Enum of { rep : ty; constants : (string * int) list }
      (** With its representation type, [I32] if none is given, and the value of
          each constant. *)
  | Struct of member list
  | Array of { size : int; elt : ty }
  | Abstract

val pp_ty : ty Fmt.t
(** [pp_ty] formats a type as FPP writes it. *)

(** {1:ports Ports} *)

type param = { name : string; type_ : ty; ref_ : bool }
(** The type for formal parameters. *)

type port_def = { name : string; params : param list; return : ty option }
(** The type for port definitions. *)

type port = {
  name : string;
  kind : Ast.general_port_kind;
      (** [Output], or the kind of an input port, special ports included. *)
  special : Ast.special_port_kind option;
  port_type : string option;
      (** The full name of the port definition, [None] for a serial port. The
          port definitions of the special ports are those of F Prime: [Fw.Cmd],
          [Fw.Log], [Fw.Time], ... *)
  size : int;
}
(** The type for ports of a component. *)

(** {1:instances Instances} *)

type command = {
  name : string;
  opcode : int;  (** Absolute: the base id of the instance plus its opcode. *)
  kind : Ast.command_kind;
  params : param list;
}
(** The type for commands. *)

type event = {
  name : string;
  id : int;  (** Absolute. *)
  severity : Ast.event_severity;
  params : param list;
}
(** The type for events. *)

type channel = { name : string; id : int;  (** Absolute. *) type_ : ty }
(** The type for telemetry channels. *)

type parameter = {
  name : string;
  id : int;  (** Absolute. *)
  type_ : ty;
  set_opcode : int;  (** Absolute. *)
  save_opcode : int;  (** Absolute. *)
}
(** The type for parameters. *)

type signal = { name : string; type_ : ty option }
(** The type for signals of a state machine, with the type of their argument. *)

type state_machine = {
  name : string;  (** The name of the instance in its component. *)
  machine : string;  (** The full name of the state machine. *)
  priority : int option;
  queue_full : Ast.queue_full;  (** [Assert] when none is given. *)
  signals : signal list option;
      (** In the order of their definitions; [None] for an external state
          machine, whose signals FPP does not give. *)
}
(** The type for state machine instances of a component. *)

type instance = {
  name : string;  (** The full name. *)
  component : string;  (** The full name of its component. *)
  component_kind : Ast.component_kind;
  base_id : int;
  queue_size : int option;
  stack_size : int option;
  priority : int option;
  cpu : int option;
  impl_type : string option;  (** The C++ type of its [type] specifier. *)
  impl_file : string option;
      (** The file of its [at] specifier, relative to the current directory. *)
  file : string;  (** The FPP file that defines the instance. *)
  component_file : string;  (** The FPP file that defines its component. *)
  phases : (string * string) list;
      (** The code of its [phase] specifiers, with the name of each phase
          (["configComponents"], ...), in order. *)
  ports : port list;
  commands : command list;
  events : event list;
  channels : channel list;
  params : parameter list;
  state_machines : state_machine list;
}
(** The type for component instances. Commands, events, channels and parameters
    are numbered as the FPP specification says: the identifier given, or one
    more than the one before. The set and save opcodes of a parameter take their
    place in the sequence of command opcodes. *)

(** {1:topologies Topologies} *)

type t
(** The type for resolved topologies. *)

val v : Ast.translation_unit -> string -> (t, string) result
(** [v tu name] is the topology of [tu] whose full name is [name], resolved. It
    is [Error msg] when there is no such topology, when the topology checks of
    {!Fpp.Check} find an error in it, when the component of an instance, a state
    machine or a type that an instance uses cannot be found, when a constant
    cannot be evaluated, or when a connection has no port number left. *)

val name : t -> string
(** [name t] is the full name of [t]. *)

val file : t -> string
(** [file t] is the FPP file that defines [t]. *)

val instances : t -> instance list
(** [instances t] is the instances of the expansion of [t], sorted by name. *)

val instance : t -> string -> instance option
(** [instance t name] is the instance of [t] whose full name is [name]. *)

val connections : t -> Topology.connection list
(** [connections t] is the connections of [t], numbered (section 5.16), pattern
    graphs included: those of {!Fpp.val-flatten}. Each endpoint has a number. *)

val port_def : t -> string -> port_def option
(** [port_def t name] is the port definition whose full name is [name], or
    [None] if there is none or a type that it uses cannot be found. *)

val typedef : t -> string -> typedef option
(** [typedef t name] is the type definition whose full name is [name], or [None]
    if there is none or it cannot be resolved. The state enum [S.State] that a
    state machine [S] with a body implies is one. *)

val typedefs : t -> ty list -> (string * typedef) list
(** [typedefs t tys] is the definitions of the named types of [tys] and of those
    that they use, each once, in the order they are first met. *)

val constant : t -> string -> int option
(** [constant t name] is the integer value of the constant whose full name is
    [name], if there is one, as fpp-check converts it: an integer, or the
    integer part of a floating-point value. *)
