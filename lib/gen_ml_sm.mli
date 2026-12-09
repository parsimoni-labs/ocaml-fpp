(** State machine to OCaml code generation.

    [Gen_ml_sm] generates an OCaml module from an FPP state machine. The module
    has a phantom type per leaf state, a state GADT and a signal variant. It
    declares [ACTIONS] and [GUARDS] module types, and a [Make] functor that
    implements [create], [state] and [step]. This module is internal to the
    [fpp] library; {!Gen_ml} re-exports it. *)

val pp : Ast.def_state_machine Fmt.t
(** [pp] formats a state machine as an OCaml module. It formats nothing for a
    state machine with no body. The state machine must have no errors in
    {!Check.run}.

    @raise Invalid_argument on some state machines that have errors. *)
