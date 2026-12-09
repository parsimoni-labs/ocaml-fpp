(** Topology to OCaml code generation.

    [Gen_ml_topology] generates OCaml from FPP topologies, and the matching
    [.mli]. A leaf instance becomes a module alias and an instance with output
    connections a functor application. An unresolved component parameter becomes
    a Cmdliner registration, and each connection group a lazy binding. This
    module is internal to the [fpp] library; {!Gen_ml} re-exports it. *)

(** {1:gen Code generation} *)

val pp_topology : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology tu] formats a topology of [tu] as OCaml code. It formats
    nothing when {!topology_has_output} is [false]. *)

val pp_topology_module_types : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology_module_types tu] formats [module type X = P] for each instance
    [X] of a topology whose component has interface ports and imports [P]. *)

val pp_topology_mli : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology_mli tu] formats the interface of a topology: a module
    declaration for each instance whose component is not named [Runtime], and a
    [val] for each lazy group binding. *)

(** {1:queries Queries} *)

val topology_has_output : Ast.translation_unit -> Ast.def_topology -> bool
(** [topology_has_output tu topo] is [true] iff an instance of [topo] resolves
    to a component that is not named [Runtime], that is iff {!pp_topology}
    formats something. *)

val topology_is_fully_bound : Ast.translation_unit -> Ast.def_topology -> bool
(** [topology_is_fully_bound tu topo] is [topology_has_output tu topo]. *)

val topology_active_instance_names :
  Ast.translation_unit -> Ast.def_topology -> (string * string) list
(** [topology_active_instance_names tu topo] is [(name, name)] for each lazy
    group binding of [topo], in emission order. *)
