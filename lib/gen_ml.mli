(** OCaml code generation.

    [Gen_ml] generates OCaml from FPP state machines and topologies. A state
    machine becomes a module with a state GADT and a [Make] functor over its
    actions and guards. A topology becomes module aliases, the functor
    applications of its instances and one lazy binding per connection graph. A
    state machine with no body generates nothing. *)

(** {1:targets Targets} *)

(** The type for deployment targets of an entry point. *)
type target = Unix | MacOS | Xen | Qubes | Hvt | Spt | Virtio | Muen | Genode

val targets : target list
(** [targets] is every target, in the order of {!type-target}. *)

val target_of_string : string -> target option
(** [target_of_string s] is the target named [s], case ignored, with ["macosx"]
    or ["macos"] for {!MacOS}, and [None] if there is none. *)

val string_of_target : target -> string
(** [string_of_target t] is the name of [t] that {!target_of_string} reads:
    ["macosx"] for {!MacOS}. *)

(** {1:sm State machines} *)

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

(** {1:files Files} *)

(** The type for the units of a file. *)
type unit_ =
  | Sm of { module_ : string; def : Ast.def_state_machine }
      (** The state machine [def], in the module [module_] when wrapped. *)
  | Topology of Gen_ml_topology.topology

type entry = {
  name : string;  (** The name of the unikernel. *)
  force : string;  (** The lazy group binding that starts it. *)
  os : string;  (** The OS module that runs its main loop. *)
}
(** The type for the [Mirage_runtime] entry points of unikernels. *)

type file = {
  wrap : bool;  (** [true] iff each unit is in a module named after it. *)
  module_types : (string * string) list;
  terms : Gen_ml_topology.term list;
  units : unit_ list;
  entry : entry option;
  selected : string list;
      (** The names of the topologies that the file is generated from, which an
          interface with no declarations names. *)
}
(** The type for the generated code of FPP definitions. *)

(** The type for what to generate. *)
type job =
  | Library of {
      sms : Ast.def_state_machine list;
      topologies : Ast.def_topology list;
    }  (** The state machines [sms] and the topologies [topologies]. *)
  | Unikernel of {
      topologies : Ast.def_topology list;
      names : string list;
      target : target;
    }
      (** The topologies [topologies], selected by [names], and one entry point
          for them on [target]. *)

val v : Ast.translation_unit -> job -> (file, Check.diagnostic list) result
(** [v tu job] is the code of [job], or why it cannot be generated, which FPP
    accepts: the errors that {!Check.run} reports in its state machines, or else
    those of {!errors}, then those of {!Gen_ml_topology.v} in its topologies. In
    a unikernel, the entry point parses [Mirage_bootvar.argv], sets up logging
    and the random number generator, forces the last lazy group binding of the
    last topology, and runs the main loop of the OS module of the target:
    [Unix_os] for {!Unix} and {!MacOS}, [Xen_os] for {!Xen} and {!Qubes},
    [Solo5_os] otherwise. A unikernel whose topologies have no group binding has
    no entry point. *)

val pp_ml : file Fmt.t
(** [pp_ml] formats the code of a file, with ocamlformat disabled: its module
    types, its state machines, the terms of its topologies, each registered once
    under its flag, its topologies, then its entry point. *)

val pp_mli : file Fmt.t
(** [pp_mli] formats the interface of the topologies of a file, with ocamlformat
    disabled after its doc comment: its module types, then, for each topology, a
    module declaration for each instance whose component is not named [Runtime]
    and a [val] for each lazy group binding. An instance whose component has an
    [import] gets that module type; another instance that is not a leaf gets
    [sig type t end]; a leaf instance with a qualified component path gets a
    module alias. *)
