(** Diagnostics and state machine environments.

    [Check_env] defines the diagnostics that every check reports, and the
    environment of names of a state machine that {!Check_core} (errors) and
    {!Check_warn} (warning-level analyses) share. This module is internal to the
    [fpp] library. *)

(** {1:maps Ordered maps and sets over strings} *)

module SMap : Map.S with type key = string
module SSet : Set.S with type elt = string

(** {1:diagnostics Diagnostics}

    A diagnostic has a severity, a source location, a scope and a message. *)

type scope =
  ([ `Module | `Component | `State_machine | `Topology ] * string) list
(** The type for scopes: the kind and the name of each module, component, state
    machine or topology that encloses a definition, outermost first. The top
    level is [[]]. *)

type diagnostic = {
  severity : [ `Error | `Warning ];
  loc : Ast.loc;
  scope : scope;  (** The scope that the diagnostic is in. *)
  msg : string;
}

val state_machine_of : diagnostic -> string option
(** [state_machine_of d] is the name of the state machine that [d] is in, if
    any. *)

val pp_diagnostic : diagnostic Fmt.t
(** [pp_diagnostic] formats a diagnostic as
    [location: severity in SM 'name': msg] in a state machine [name], and as
    [location: severity: msg] elsewhere, the location as {!Ast.pp_loc} formats
    it. *)

val error : scope:scope -> Ast.loc -> string -> diagnostic
(** [error ~scope loc msg] is an error diagnostic. *)

val errorf :
  scope:scope ->
  Ast.loc ->
  ('a, Format.formatter, unit, diagnostic) format4 ->
  'a
(** [errorf ~scope loc fmt] is [error ~scope loc (Fmt.str fmt ...)]. *)

val warning : scope:scope -> Ast.loc -> string -> diagnostic
(** [warning ~scope loc msg] is a warning diagnostic. *)

val warningf :
  scope:scope ->
  Ast.loc ->
  ('a, Format.formatter, unit, diagnostic) format4 ->
  'a
(** [warningf ~scope loc fmt] is [warning ~scope loc (Fmt.str fmt ...)]. *)

(** {1:levels Severity levels} *)

type level =
  | Off  (** Analysis disabled. *)
  | Warning  (** Analysis reports warnings. *)
  | Error  (** Analysis reports errors; warnings promoted to errors. *)

val run_analysis : level -> (unit -> diagnostic list) -> diagnostic list
(** [run_analysis level f] runs [f ()] if [level] is not {!constructor-Off}.
    When [level] is {!constructor-Error}, all diagnostics returned by [f] are
    promoted to errors. *)

(** {1:env Name environment}

    The environment maps each action, guard, signal, state and choice of a state
    machine to its source location. It also records the optional types of the
    actions, guards and signals. The other definitions of a state machine are
    those of its scope, in {!Check_tu_env}. *)

type env = {
  actions : Ast.loc SMap.t;
  guards : Ast.loc SMap.t;
  signals : Ast.loc SMap.t;
  states : Ast.loc SMap.t;
  choices : Ast.loc SMap.t;
  action_types : Ast.type_name Ast.node option SMap.t;
  guard_types : Ast.type_name Ast.node option SMap.t;
  signal_types : Ast.type_name Ast.node option SMap.t;
}

val build_sm_env : Ast.state_machine_member Ast.node Ast.annotated list -> env
(** [build_sm_env members] is the environment of the top-level declarations of
    the state machine body [members]. *)

val build_state_env : Ast.def_state -> env -> env
(** [build_state_env state env] is [env] with the states and choices defined
    directly inside [state]. *)

(** {1:special Special ports} *)

val special_port_type : Ast.special_port_kind -> string
(** [special_port_type k] is the name of the [Fw] port type that a special port
    of kind [k] has, such as ["Fw.Cmd"] for [command recv]. *)

val general_of_special : Ast.port_instance_special -> Ast.port_instance_general
(** [general_of_special s] is [s] as the general port it stands for: its type is
    {!special_port_type}, and it is an input for [command recv] and
    [product recv], an output otherwise. *)

(** {1:targets Transition targets} *)

val target_name : Ast.qual_ident Ast.node -> string
(** [target_name qi] is the dotted name of the transition target [qi]. *)

val is_qualified_target : Ast.qual_ident Ast.node -> bool
(** [is_qualified_target qi] is [true] iff [qi] is a dotted path to a substate.
*)

(** A state, or a choice with the name of the state that encloses it, located at
    its definition. *)
type sm_node =
  | State of Ast.def_state Ast.node
  | Choice of string * Ast.def_choice Ast.node

type sm_names = (string, sm_node) Hashtbl.t
(** The states and choices of a state machine. A name is qualified by the
    enclosing states, since two states can each have a choice of the same name.
*)

val qualify_name : string -> string -> string
(** [qualify_name scope name] is the key of {!sm_names} for [name] defined in
    the state [scope], or at the top level if [scope] is [""]. *)

val sm_names : Ast.state_machine_member Ast.node Ast.annotated list -> sm_names
(** [sm_names members] is the names in the body of a state machine. *)

val resolve_name :
  sm_names -> scope:string -> string -> (string * sm_node) option
(** [resolve_name names ~scope name] is what [name] means inside the state
    [scope] ([""] for the state machine itself), with its qualified name. It is
    looked up in [scope], then in the states around it. *)

val target_node :
  sm_names ->
  scope:string ->
  Ast.qual_ident Ast.node ->
  (string * sm_node) option
(** [target_node names ~scope qi] is what the transition target [qi] means
    inside the state [scope]: [resolve_name names ~scope] of its name, or of its
    name inside the state machine itself if [qi] is absolute. *)

val choice_transitions : Ast.def_choice -> Ast.transition_expr Ast.node list
(** [choice_transitions c] is the branches of [c]. *)

(** {1:states States} *)

val state_direct_signals : Ast.def_state -> SSet.t
(** [state_direct_signals st] is the signals that an [on signal ...] of [st]
    handles. *)

val state_has_substates : Ast.def_state -> bool
(** [state_has_substates st] is [true] iff [st] defines a nested state. *)

val collect_substates : Ast.def_state -> Ast.def_state list
(** [collect_substates st] is the states defined directly in [st]. *)

val collect_sm_states :
  Ast.state_machine_member Ast.node Ast.annotated list -> Ast.def_state list
(** [collect_sm_states members] is the top-level states of the state machine
    body [members]. *)
