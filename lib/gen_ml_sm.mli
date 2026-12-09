(** State machine to OCaml code generation.

    [Gen_ml_sm] generates an OCaml module from an FPP state machine. The module
    has a phantom type per leaf state, a state GADT and a signal variant. It
    declares [ACTIONS] and [GUARDS] module types, and a [Make] functor that
    implements [create], [state] and [step]. This module is internal to the
    [fpp] library; {!Gen_ml} re-exports it. *)

val errors : Ast.def_state_machine -> Check.diagnostic list
(** [errors sm] is why {!pp} cannot generate OCaml for [sm], which FPP accepts:
    a leaf state whose name is not capitalised in OCaml, and each leaf state,
    choice or type that is spelt in OCaml as one before it, or as a type that
    the generated module defines. *)

val pp : Ast.def_state_machine Fmt.t
(** [pp] formats a state machine as an OCaml module. It formats nothing for a
    state machine with no body. The state machine must have no errors in
    {!Check.run} and in {!errors}.

    @raise Invalid_argument
      on some state machines that have errors in {!Check.run}, and on those that
      have errors in {!errors}. *)
