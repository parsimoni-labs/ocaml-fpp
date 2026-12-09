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

val topology_errors :
  Ast.translation_unit -> Ast.def_topology -> Check.diagnostic list
(** [topology_errors tu topo] is why {!pp_topology} cannot generate OCaml for
    [topo], which FPP accepts: each parameter bound to the same name as one
    before it, or as an instance or a group binding of [topo]. A parameter is
    bound to its own name in snake case, or to the names of its instance and its
    own, joined by [_], where another parameter of [topo] has a name that is
    spelt the same in OCaml. *)

val pp_topology : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology tu] formats a topology of [tu] as OCaml code. It formats
    nothing when {!topology_has_output} is [false]. The topology must have no
    errors in {!topology_errors}.

    @raise Invalid_argument
      on a topology that has errors in {!topology_errors}, and when OCaml cannot
      write the value of an override [instance i(p = v)] in the type of [p]. *)

val topology_has_output : Ast.translation_unit -> Ast.def_topology -> bool
(** [topology_has_output tu topo] is [true] iff an instance of [topo] resolves
    to a component that is not named [Runtime], that is iff {!pp_topology}
    formats something. *)

val topology_active_instance_names :
  Ast.translation_unit -> Ast.def_topology -> (string * string) list
(** [topology_active_instance_names tu topo] is [(name, name)] for each lazy
    group binding of [topo], in the order that {!pp_topology} formats them.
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

val pp_topology_module_types : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology_module_types tu] formats [module type X = P] for each instance
    [X] of a topology whose component has interface ports and imports [P]. *)

(** {2:mli Interfaces} *)

val pp_topology_mli : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology_mli tu] formats the interface of a topology: a module
    declaration for each instance whose component is not named [Runtime], and a
    [val] for each lazy group binding. An instance whose component has an
    [import] gets that module type; another instance that is not a leaf gets
    [sig type t end]; a leaf instance with a qualified component path gets a
    module alias. *)
