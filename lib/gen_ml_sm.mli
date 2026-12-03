(** State machine to OCaml code generation.

    Produces an OCaml module from an FPP state machine: a phantom type per leaf
    state, a state GADT, a signal variant, [ACTIONS] and [GUARDS] module types,
    and a [Make] functor implementing [create], [state] and [step]. This module
    is internal to the [fpp] library; {!Gen_ml} re-exports it. *)

val pp : Ast.def_state_machine Fmt.t
(** [pp ppf sm] prints [sm] as an OCaml module. External state machines (no
    body) produce no output. *)
