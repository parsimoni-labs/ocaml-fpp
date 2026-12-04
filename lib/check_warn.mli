(** Warning-level analyses for state machines.

    These analyses find patterns that may be bugs but are not errors. Each
    analysis has a level in {!Check.config}.

    This module is internal to the [fpp] library. *)

(** {1 Signal coverage}

    For each leaf state (a state with no substate), checks that every signal of
    the state machine has a handler, either an [on signal ...] of the state or
    one of an ancestor. A state without a handler ignores the signal. *)

val signal_coverage :
  sm_name:string ->
  Check_env.env ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [signal_coverage ~sm_name env members] is a warning at each leaf state of
    [members] for each signal of [env] that neither the state nor one of its
    ancestors handles. It is empty when [env] has no signal. *)

(** {1 Liveness}

    Detects groups of states that form a cycle with no exit path to a terminal
    state: the strongly connected components of the transition graph. A state
    machine in such a cycle keeps transitioning and never reaches a quiescent
    state. *)

val liveness :
  sm_name:string ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [liveness ~sm_name members] is a warning for each set of two or more leaf
    states of [members] that is a strongly connected component of the transition
    graph and from which no leaf state without a successor in that graph can be
    reached. It is located at the first state of the set by name, and is empty
    when [members] has at most one leaf state. *)

(** {1 Unused declarations}

    Reports actions, guards, and signals that are declared but never referenced
    in any transition, choice, entry action, or exit action. *)

val unused_declarations :
  sm_name:string ->
  Check_env.env ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [unused_declarations ~sm_name env members] is a warning for each action,
    guard and signal of [env] that no transition, choice, initial transition,
    entry or exit action of [members] references. *)

(** {1 Transition shadowing}

    Warns when a child state handles a signal that an ancestor state already
    handles. The child's handler overrides the ancestor's. This is valid FPP but
    may be accidental. *)

val transition_shadowing :
  sm_name:string ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [transition_shadowing ~sm_name members] is a warning at each state of
    [members] for each signal that it handles and that one of its ancestors also
    handles. *)

(** {1 Guard completeness}

    Warns when a choice has no [else] branch. Such a choice does not transition
    when no guard holds. UML calls a model ill-formed when no guard of a choice
    holds, and recommends an [else] branch. Only the presence of an [else]
    branch is checked; guards are not evaluated. *)

val guard_completeness :
  sm_name:string ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [guard_completeness ~sm_name members] is a warning for each choice of
    [members], at any depth, that has no [else] branch. *)

(** {1 Deadlock detection}

    Warns about leaf states that have no outgoing transition and no ancestor
    with a signal handler. Once entered, such a state reacts to no signal. It is
    reported only when the state machine declares a signal. *)

val deadlock_states :
  sm_name:string ->
  Check_env.env ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [deadlock_states ~sm_name env members] is a warning for each leaf state of
    [members] that has no transition and no ancestor with one. It is empty when
    [env] has no signal. *)
