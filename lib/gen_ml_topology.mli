(** Topology to OCaml code generation.

    [Gen_ml_topology] generates OCaml from the expansions of FPP topologies by
    {!Topology}, and the matching [.mli]. A leaf instance becomes a module alias
    and an instance with output connections a functor application. An unresolved
    component parameter becomes a Cmdliner registration, and each connection
    group a lazy binding. This module is internal to the [fpp] library;
    {!Gen_ml} re-exports it. *)

(** {1:topologies Topologies} *)

type topology
(** The type for topologies to generate OCaml from, expanded. *)

val topologies : Ast.translation_unit -> Ast.def_topology list -> topology list
(** [topologies tu defs] is the expansion of each topology of [defs], defined in
    [tu], that generates code: one with an instance whose component is not named
    [Runtime]. *)

val name : topology -> string
(** [name t] is the name of [t], as defined. *)

(** {1:gen Code generation} *)

val errors : topology -> Check.diagnostic list
(** [errors t] is why {!pp_topology} cannot generate OCaml for [t], which FPP
    accepts: each parameter bound to the same name as one before it, or as an
    instance or a group binding of [t]. A parameter is bound to its own name in
    snake case, or to the names of its instance and its own, joined by [_],
    where another parameter of [t] has a name that is spelt the same in OCaml.
*)

val pp_topology : topology Fmt.t
(** [pp_topology] formats a topology as OCaml code. The topology must have no
    errors in {!errors}.

    @raise Invalid_argument
      on a topology that has errors in {!errors}, and when OCaml cannot write
      the value of an override [instance i(p = v)] in the type of [p]. *)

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
