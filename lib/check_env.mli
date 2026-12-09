(** Diagnostics and state machine environments.

    [Check_env] defines the diagnostics that every check reports, and the state
    tree and environment of names of a state machine that {!Check_core}
    (errors), {!Check_warn} (warning-level analyses), {!Dot} and {!Gen_ml_sm}
    share. This module is internal to the [fpp] library. *)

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

(** {1:duplicates Duplicates}

    A key that an element repeats is an error at the element, which names the
    location of the first element with that key. *)

val repeats : ('a -> 'k list) -> 'a list -> ('a * 'k * 'a) list
(** [repeats keys xs] is each element [x] of [xs] that has a key of an element
    before it, in order, with the first key [k] of [keys x] that one before it
    has and the first element of [xs] that has [k]. An element that repeats a
    key gives none of its keys to the elements after it. *)

val first_or_repeat :
  ('a -> 'k list) -> 'a list -> ('a, 'a * 'k * 'a) result list
(** [first_or_repeat keys xs] is each element [x] of [xs], in order: [Ok x] if
    it has no key of an element before it, and else the [Error] that {!repeats}
    gives for it. *)

val distinct : ('a -> 'k list) -> 'a list -> 'a list
(** [distinct keys xs] is each element of [xs] that {!repeats} does not give, in
    order. *)

val duplicate :
  scope:scope -> previous:string -> Ast.loc -> string -> Ast.loc -> diagnostic
(** [duplicate ~scope ~previous loc msg first] is the error [msg] at [loc] about
    the repeat of what is at [first], which fpp-check calls the previous
    [previous], such as ["definition"] or ["occurrence"]. *)

val duplicates :
  scope:scope ->
  previous:string ->
  ('k * Ast.loc * string) list ->
  diagnostic list
(** [duplicates ~scope ~previous xs] is {!duplicate} of each [(k, at, msg)] of
    [xs] whose key [k] one before it has, at [at], with the location of the
    first one. *)

val redefinition : scope:scope -> Ast.loc -> string -> Ast.loc -> diagnostic
(** [redefinition ~scope loc name first] is the error at [loc] that the symbol
    [name], defined at [first], is defined again. *)

(** {1:cycles Cycles} *)

type 'a cycles = {
  closed : 'a list list;
      (** Each cycle that an edge back to a node on the path of the search
          closes, from that node, in the order the search closes them. *)
  returns : 'a list;
      (** The first node of each of {!field-closed}, each once, in the order the
          search first returns to it. *)
  components : 'a list list;
      (** The strongly connected components, a component before those that it
          reaches. *)
}
(** The type for the cycles of a graph of nodes of type ['a]. *)

val cycles : succs:('a -> 'a list) -> 'a list -> 'a cycles
(** [cycles ~succs roots] is the cycles of the graph whose edges go from each
    node [v] to each of [succs v], searched depth first from each of [roots] in
    turn and from each successor in order. The nodes are compared structurally.
*)

(** {1:levels Severity levels} *)

type level =
  | Off  (** Analysis disabled. *)
  | Warning  (** Analysis reports warnings. *)
  | Error  (** Analysis reports errors; warnings promoted to errors. *)

val run_analysis : level -> (unit -> diagnostic list) -> diagnostic list
(** [run_analysis level f] runs [f ()] if [level] is not {!constructor-Off}.
    When [level] is {!constructor-Error}, all diagnostics returned by [f] are
    promoted to errors. *)

(** {1:framework Framework definitions of string types} *)

val string_length_type : string list
(** [string_length_type] is the qualified name of the framework type that stores
    the length of a string, [FwSizeStoreType]. *)

val string_size_default : string list
(** [string_size_default] is the qualified name of the framework constant that
    is the size of a string type with no size, [FW_FIXED_LENGTH_STRING_SIZE]. *)

(** {1:special Special ports} *)

val special_port_type : Ast.special_port_kind -> string list
(** [special_port_type k] is the qualified name of the [Fw] port type that a
    special port of kind [k] has, such as [["Fw"; "Cmd"]] for [command recv]. *)

val general_of_special : Ast.port_instance_special -> Ast.port_instance_general
(** [general_of_special s] is [s] as the general port it stands for: its type is
    {!special_port_type}, and it is an input for [command recv] and
    [product recv], an output otherwise. *)

(** {1:tree The state tree}

    The states and choices of a state machine form a tree: each is in the state
    machine itself or in a state. A name is qualified by the states that enclose
    it, and names a state or a choice inside the state that is its scope: [""]
    for the state machine itself. *)

val target_name : Ast.qual_ident Ast.node -> string
(** [target_name qi] is the dotted name of the transition target [qi]. *)

val is_qualified_target : Ast.qual_ident Ast.node -> bool
(** [is_qualified_target qi] is [true] iff [qi] is a dotted path to a substate.
*)

(** A state or a choice, located at its definition. *)
type sm_node =
  | State of Ast.def_state Ast.node
  | Choice of Ast.def_choice Ast.node

type sm_names
(** The type for the state tree of a state machine. *)

val sm_names : Ast.state_machine_member Ast.node Ast.annotated list -> sm_names
(** [sm_names members] is the state tree of the state machine body [members]. *)

val qualify_name : string -> string -> string
(** [qualify_name scope name] is the qualified name of [name] defined in the
    state [scope]. *)

val scope_of : string -> string
(** [scope_of q] is the scope that the qualified name [q] is defined in. *)

val nodes : sm_names -> (string * sm_node) list
(** [nodes names] is the states and choices of [names] by qualified name, each
    state before its members, in source order. *)

val find : sm_names -> string -> sm_node option
(** [find names q] is what the qualified name [q] names in [names]: its last
    definition, if it has several. *)

val root : sm_names -> Ast.state_member Ast.node list
(** [root names] is the states, choices and initial transitions of the state
    machine itself, in source order. *)

val members : sm_names -> (string * Ast.state_member Ast.node) list
(** [members names] is the {!root} members and those of each state at every
    depth, each with its scope, each state before its members, in source order.
*)

val resolve_name :
  sm_names -> scope:string -> string -> (string * sm_node) option
(** [resolve_name names ~scope name] is what the identifier [name] means inside
    [scope], with its qualified name. It is looked up in [scope], then in the
    states around it. *)

val resolve_target :
  sm_names ->
  scope:string ->
  Ast.qual_ident Ast.node ->
  (string * sm_node, Ast.ident Ast.node) result
(** [resolve_target names ~scope qi] is what the transition target [qi] means
    inside [scope]: its first name as {!resolve_name} resolves it, from the
    state machine itself if [qi] is absolute, then each next name inside the
    state before it. It is [Error id] with the first name [id] that names
    nothing, located at the dot of an absolute [qi] for its first name, as
    fpp-check reports it. *)

val target_node :
  sm_names ->
  scope:string ->
  Ast.qual_ident Ast.node ->
  (string * sm_node) option
(** [target_node names ~scope qi] is {!resolve_target} without the name that
    names nothing. *)

val choice_transitions : Ast.def_choice -> Ast.transition_expr Ast.node list
(** [choice_transitions c] is the branches of [c]. *)

(** The type for the uses of a name in a state machine. *)
type use =
  | Action of Ast.ident Ast.node  (** An action that a transition does. *)
  | Guard of Ast.ident Ast.node  (** The guard of a transition or a choice. *)
  | Signal of Ast.ident Ast.node  (** The signal of a transition. *)
  | Target of Ast.qual_ident Ast.node
      (** The state or choice that a transition goes to. *)

val uses : sm_names -> (string * use) list
(** [uses names] is each use of a name in the {!members} of [names], with the
    scope of its member, in source order: the signal and the guard of a
    transition before the actions of what it does, and the actions of a
    transition before its target. *)

val state_has_substates : Ast.def_state -> bool
(** [state_has_substates st] is [true] iff [st] defines a nested state. *)

val initial_transition :
  Ast.state_member Ast.node list -> Ast.transition_expr Ast.node option
(** [initial_transition members] is the first initial transition of [members],
    if any. *)

val entry_actions : Ast.def_state -> Ast.ident Ast.node list
(** [entry_actions st] is the actions of the [entry] specifiers of [st], in
    source order. *)

val exit_actions : Ast.def_state -> Ast.ident Ast.node list
(** [exit_actions st] is the actions of the [exit] specifiers of [st], in source
    order. *)

val enter :
  sm_names ->
  string * sm_node ->
  (((string * Ast.def_state Ast.node) * Ast.transition_expr Ast.node) list
  * (string * sm_node))
  option
(** [enter names n] is where entering [n] ends: [n] if it is a choice or a state
    without substates, else where entering the target of its initial transition
    ends. It comes with each state with substates that entering [n] passes
    through and its initial transition, outermost first. It is [None] when a
    state with substates has no initial transition or one whose target is not
    one of its members. *)

val reach :
  ?enter:bool ->
  sm_names ->
  scope:string ->
  Ast.qual_ident Ast.node ->
  (Ast.qual_ident Ast.node * (string * sm_node) option) list
(** [reach names ~scope qi] is each target that a transition to [qi] written in
    [scope] reaches through choices, in source order, with what it means, if
    anything. Each choice is followed once. With [~enter:true] (default [false])
    each target is {!enter}ed first, and means nothing if entering it ends
    nowhere. *)

val ancestors : sm_names -> string -> (string * Ast.def_state Ast.node) list
(** [ancestors names q] is the states that enclose [q], innermost first. *)

val crossed :
  sm_names ->
  source:string ->
  target:string ->
  (string * Ast.def_state Ast.node) list
  * (string * Ast.def_state Ast.node) list
(** [crossed names ~source ~target] is the states that a transition from the
    leaf state or choice [source] to the state or choice [target] exits,
    innermost first, and those that it enters before it enters [target],
    outermost first. They are the states below the lowest common ancestor of
    [source] and [target]: the innermost state, or the state machine itself,
    that strictly encloses both. A transition from a state to itself or to one
    of its ancestors thus exits that state. *)

val transitions :
  sm_names -> string -> (string * Ast.spec_state_transition) list
(** [transitions names q] is the transitions of the state [q]: its own, then
    those of each of its {!ancestors} on the signals that no state below it
    handles, each with the state that it is in. *)

val leaves : sm_names -> (string * Ast.def_state Ast.node) list
(** [leaves names] is the states of [names] without substates, as {!nodes}
    orders them. *)

(** {1:env Name environment}

    The environment holds the state tree of a state machine, and maps each
    action, guard and signal to its source location and its optional type. The
    other definitions of a state machine are those of its scope, in
    {!Check_tu_env}. *)

type env = {
  names : sm_names;
  actions : Ast.loc SMap.t;
  guards : Ast.loc SMap.t;
  signals : Ast.loc SMap.t;
  action_types : Ast.type_name Ast.node option SMap.t;
  guard_types : Ast.type_name Ast.node option SMap.t;
  signal_types : Ast.type_name Ast.node option SMap.t;
}

val build_sm_env : Ast.state_machine_member Ast.node Ast.annotated list -> env
(** [build_sm_env members] is the environment of the state machine body
    [members]. *)
