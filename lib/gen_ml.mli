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

(** {1:names Names} *)

val module_name : string -> string
(** [module_name name] is the OCaml module name of the FPP definition [name]:
    [name] with its first letter capitalised. *)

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

(** {1:topologies Topologies} *)

type topologies
(** The type for topologies generated together. *)

type topology
(** The type for topologies to generate OCaml from, expanded. *)

val topologies :
  Ast.translation_unit ->
  Ast.def_topology list ->
  (topologies, Check.diagnostic list) result
(** [topologies tu defs] is the topologies [defs] of [tu], generated together,
    or why they cannot be generated, which FPP accepts: each instance whose
    variable is spelt as that of one before it, then each value that they bind
    to the same name as one before it, or as an instance or a group binding of a
    topology, then each override [instance i(p = v)] that OCaml cannot write in
    the type of [p]. An instance is named after its own name, or after its full
    name, its parts joined by [_], where another instance has an own name that
    is spelt the same in OCaml. The values bound are the terms of the parameters
    that are not optional and that no override or init spec sets, and the
    arguments that Runtime instances give, once each. A value is bound to its
    own name in snake case, or to the names of its instance and its own, joined
    by [_], where another of them has a name that is spelt the same in OCaml. *)

val topology_list : topologies -> topology list
(** [topology_list t] is the expansion of each topology of [t] that generates
    code: one with an instance whose component is not named [Runtime]. *)

val topology_name : topology -> string
(** [topology_name t] is the name of [t], as defined. *)

val pp_parameters : topologies Fmt.t
(** [pp_parameters] formats the terms that the parameters of the topologies are
    bound to, each registered once under its flag: its OCaml name in kebab case.
    They must come before {!pp_topology}. *)

val pp_topology : topology Fmt.t
(** [pp_topology] formats a topology as OCaml code. *)

val topology_active_instance_names : topology -> (string * string) list
(** [topology_active_instance_names t] is [(name, name)] for each lazy group
    binding of [t], in the order that {!pp_topology} formats them.
    {!val-pp_entry_point} forces the last one. *)

val pp_entry_point :
  Format.formatter ->
  target:target ->
  topo_name:string ->
  (string * string) list ->
  unit
(** [pp_entry_point ppf ~target ~topo_name names] formats a [Mirage_runtime]
    entry point named [topo_name]. It parses [Mirage_bootvar.argv], sets up
    logging and the random number generator, forces the lazy binding named by
    the first component of the last element of [names], and runs the main loop
    of the OS module of [target]: [Unix_os] for {!Unix} and {!MacOS}, [Xen_os]
    for {!Xen} and {!Qubes}, [Solo5_os] otherwise. It formats nothing if [names]
    is empty. *)

val has_module_types : topologies -> bool
(** [has_module_types t] is [true] iff a topology of [t] has an instance whose
    component has interface ports and imports an interface. *)

val pp_module_types : topologies Fmt.t
(** [pp_module_types] formats [module type X = P] for each instance [X] of the
    topologies whose component has interface ports and imports [P], once each,
    after an empty line. They must come before {!pp_parameters}. *)

(** {2:mli Interfaces} *)

val pp_mli_module_types : topologies Fmt.t
(** [pp_mli_module_types] formats the module types of {!pp_module_types}, one
    per line, for an interface. *)

val pp_topology_mli : ?types:topologies -> topology Fmt.t
(** [pp_topology_mli ~types] formats the interface of a topology: the module
    types of [types], if any, a module declaration for each instance whose
    component is not named [Runtime], and a [val] for each lazy group binding.
    An instance whose component has an [import] gets that module type; another
    instance that is not a leaf gets [sig type t end]; a leaf instance with a
    qualified component path gets a module alias. *)
