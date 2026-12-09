(** The plan of the OCaml code of state machines.

    [Gen_ml_sm] decides, from an FPP state machine, every type, constructor,
    call and transition of the OCaml module that {!Gen_ml} prints for it: a
    phantom type per leaf state, a state GADT, a signal variant, the [ACTIONS]
    and [GUARDS] module types and a [Make] functor that implements [create],
    [state] and [step]. The plan names everything by its OCaml spelling. This
    module is internal to the [fpp] library. *)

(** {1:types Types} *)

(** The type for the right-hand sides of the type definitions of a state
    machine. *)
type rhs =
  | Variant of string list  (** The constructors of an enum. *)
  | Record of (string * string) list
      (** The fields of a struct, each with its type. *)
  | Abbrev of string  (** The type of an array or an alias. *)

type type_def = { name : string; rhs : rhs }
(** The type for the type definitions of a state machine. *)

(** {1:transitions Transitions} *)

type call = { fn : string; arg : string option }
(** The type for the calls [fn ctx] of an action, a guard or a choice, and
    [fn ctx arg] for one that takes the value [arg] of the signal. *)

(** The type for where a transition ends. *)
type goto =
  | Stay  (** In the state that it is in. *)
  | State of string  (** In the leaf state of the constructor. *)
  | Choice of call  (** Where the function of a choice goes. *)

type effect_ = { run : call list; goto : goto }
(** The type for what a transition does: the actions [run], in order, then
    [goto]. *)

type choice = {
  fn : string;  (** The function of the choice. *)
  param : string option;  (** The value of the signal, if it takes it. *)
  guard : call;
  if_ : effect_;
  else_ : effect_;
}
(** The type for choices: [if_] when [guard] holds, [else_] otherwise. *)

type case = {
  signal : string;  (** The constructor of the signal. *)
  var : string option;  (** The variable of its value, if it has one. *)
  guard : call option;
  effect_ : effect_;  (** What it does when [guard] holds, if any. *)
}
(** The type for the transitions of a leaf state on a signal. *)

type leaf_step = {
  state : string;  (** The constructor of the leaf state. *)
  cases : case list;  (** Never empty. *)
  others : bool;  (** [true] iff another signal leaves the state as it is. *)
}
(** The type for the transitions of a leaf state that handles a signal. *)

type step = {
  leaves : leaf_step list;
  catch_all : bool;  (** [true] iff a leaf state handles no signal. *)
}
(** The type for the [step] function of a state machine with signals. *)

(** {1:plan Plan} *)

type t = {
  name : string;  (** The FPP name of the state machine. *)
  types : type_def list;
  states : (string * string) list;
      (** The constructor and the phantom type of each leaf state. *)
  signals : (string * string option) list;
      (** The constructor of each signal, with the type of its value. *)
  module_types : (string * (string * string) list) list;
      (** [ACTIONS] and [GUARDS], when they have values, each value with its
          type. *)
  params : (string * string) list;
      (** The parameters of [Make], each with its module type. *)
  ctx : string option;  (** The type of the context, if there is one. *)
  choices : choice list;
  rec_ : bool;  (** [true] iff a choice enters a choice. *)
  step : step option;  (** None without signals. *)
  create : effect_;  (** The initial transition. *)
}
(** The type for the code of a state machine with a body. *)

val v : Ast.def_state_machine -> (t option, Check.diagnostic list) result
(** [v sm] is the code of [sm], [None] when it has no body, or why it cannot be
    generated, which FPP accepts: a leaf state whose name is not capitalised in
    OCaml, and each leaf state, choice or type that is spelt in OCaml as one
    before it, or as a type that the generated module defines. [sm] must have no
    errors in {!Check.run}; the errors that it would report and that keep the
    code from being written are reported too. *)

val pp : t Fmt.t
(** [pp] formats the structure of a plan, for tests and debugging.
    {!Gen_ml.pp_ml} formats the code that it plans. *)
