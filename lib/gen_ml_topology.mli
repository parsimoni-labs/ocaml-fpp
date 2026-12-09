(** Topology to OCaml code generation.

    [Gen_ml_topology] generates OCaml from the expansions of FPP topologies by
    {!Topology}, and the matching [.mli]. A leaf instance becomes a module alias
    and an instance with output connections a functor application. An unresolved
    component parameter becomes a Cmdliner registration, and each connection
    group a lazy binding. This module is internal to the [fpp] library;
    {!Gen_ml} re-exports it. *)

(** {1:topologies Topologies} *)

type t
(** The type for topologies generated together. *)

type topology
(** The type for topologies to generate OCaml from, expanded. *)

val v : Ast.translation_unit -> Ast.def_topology list -> t
(** [v tu defs] is the topologies [defs] of [tu], generated together. *)

val topologies : t -> topology list
(** [topologies t] is the expansion of each topology of [t] that generates code:
    one with an instance whose component is not named [Runtime]. *)

val name : topology -> string
(** [name t] is the name of [t], as defined. *)

(** {1:gen Code generation} *)

val errors : t -> Check.diagnostic list
(** [errors t] is why {!pp_parameters} cannot generate OCaml for [t], which FPP
    accepts: each instance of the topologies of [t] whose variable is spelt as
    that of one before it, then each value that they bind to the same name as
    one before it, or as an instance or a group binding of a topology of [t]. An
    instance is named after its own name, or after its full name, its parts
    joined by [_], where another instance has an own name that is spelt the same
    in OCaml. The values bound are the terms of the parameters that are not
    optional and that no override or init spec sets, and the arguments that
    Runtime instances give, once each. A value is bound to its own name in snake
    case, or to the names of its instance and its own, joined by [_], where
    another of them has a name that is spelt the same in OCaml. *)

val pp_parameters : t Fmt.t
(** [pp_parameters] formats the terms that the parameters of the topologies are
    bound to, each registered once under its flag: its OCaml name in kebab case.
    They must come before {!pp_topology}.

    @raise Invalid_argument on topologies that have errors in {!errors}. *)

val pp_topology : topology Fmt.t
(** [pp_topology] formats a topology as OCaml code.

    @raise Invalid_argument
      when OCaml cannot write the value of an override [instance i(p = v)] in
      the type of [p]. *)

val pp_topology_module_types : topology Fmt.t
(** [pp_topology_module_types] formats [module type X = P] for each instance [X]
    of a topology whose component has interface ports and imports [P]. *)

val pp_topology_mli : topology Fmt.t
(** [pp_topology_mli] formats the interface of a topology: a module declaration
    for each instance whose component is not named [Runtime], and a [val] for
    each lazy group binding. *)

(** {1:queries Queries} *)

val topology_active_instance_names : topology -> (string * string) list
(** [topology_active_instance_names t] is [(name, name)] for each lazy group
    binding of [t], in emission order. *)
