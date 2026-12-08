(** Warning-level analyses for state machines.

    These analyses find patterns that may be bugs but are not errors. Each
    analysis has a level in {!Check.config}, and reports its warnings in the
    scope [sm] of the state machine.

    This module is internal to the [fpp] library. *)

(** {1:coverage Signal coverage}

    A leaf state is a state with no substate. A leaf state ignores a signal that
    neither it nor one of its ancestors handles. *)

val signal_coverage :
  sm:Check_env.scope ->
  Check_env.env ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [signal_coverage ~sm env members] is a warning at each leaf state of
    [members] for each signal of [env] that neither the state nor one of its
    ancestors handles. It is empty when [env] has no signal. *)

(** {1:liveness Liveness}

    A state machine in a cycle of states with no exit keeps transitioning and
    never reaches a quiescent state. *)

val liveness :
  sm:Check_env.scope ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [liveness ~sm members] is a warning for each set of two or more leaf states
    of [members] that is a strongly connected component of the transition graph
    and from which no leaf state without a successor in that graph can be
    reached. It is located at the first state of the set by name, and is empty
    when [members] has at most one leaf state. *)

(** {1:unused Unused declarations} *)

val unused_declarations :
  sm:Check_env.scope ->
  Check_env.env ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [unused_declarations ~sm env members] is a warning for each action, guard
    and signal of [env] that no transition, choice, initial transition, entry or
    exit action of [members] references. *)

(** {1:shadowing Transition shadowing}

    The handler of a state overrides those of its ancestors for the same signal.
    This is valid FPP but may be accidental. *)

val transition_shadowing :
  sm:Check_env.scope ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [transition_shadowing ~sm members] is a warning at each state of [members]
    for each signal that it handles and that one of its ancestors also handles.
*)

(** {1:deadlock Deadlock detection}

    Once entered, a leaf state with no transition and no ancestor with one
    reacts to no signal. *)

val deadlock_states :
  sm:Check_env.scope ->
  Check_env.env ->
  Ast.state_machine_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [deadlock_states ~sm env members] is a warning for each leaf state of
    [members] that has no transition and no ancestor with one. It is empty when
    [env] has no signal. *)
