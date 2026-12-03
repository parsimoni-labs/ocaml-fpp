(** Topology to OCaml code generation.

    Produces OCaml code from FPP topologies: module aliases for leaf instances,
    functor applications for instances with output connections, Cmdliner
    registrations for unresolved component params, and one lazy binding per
    connection group. Also produces the matching [.mli]. This module is internal
    to the [fpp] library; {!Gen_ml} re-exports it. *)

(** {1 Code generation} *)

val pp_topology : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology tu] prints a topology as OCaml code. Empty topologies produce
    no output. *)

val pp_topology_module_types : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology_module_types tu] prints [module type X = Sig.Path] declarations
    for components that have interface ports and an [import] declaration. *)

val pp_topology_mli : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology_mli tu] prints the interface of a topology: module declarations
    for non-runtime instances and a [val] declaration for each connection group
    lazy binding. *)

(** {1 Queries} *)

val topology_has_output : Ast.translation_unit -> Ast.def_topology -> bool
(** [topology_has_output tu topo] is [true] when [topo] has non-runtime
    instances, i.e. when {!pp_topology} prints something. *)

val topology_is_fully_bound : Ast.translation_unit -> Ast.def_topology -> bool
(** [topology_is_fully_bound tu topo] is [true] when [topo] has non-runtime
    instances. *)

val topology_connect_names :
  Ast.translation_unit -> Ast.def_topology -> string list
(** [topology_connect_names tu topo] is the connection group names of [topo], as
    given by {!collect_direct_connections}. *)

val topology_active_instance_names :
  Ast.translation_unit -> Ast.def_topology -> (string * string) list
(** [topology_active_instance_names tu topo] is [(name, name)] for each lazy
    group binding of [topo], in emission order. *)

(** {1 Topology helpers} *)

val collect_topologies : Ast.translation_unit -> Ast.def_topology list
(** [collect_topologies tu] is the topology definitions of [tu], including those
    nested one module deep. *)

val flatten_topology :
  Ast.translation_unit -> Ast.def_topology -> Ast.def_topology
(** [flatten_topology tu topo] is [topo] with its [import] directives resolved
    recursively. Public instances and connections from imported topologies are
    merged in; an instance redeclared by [topo] overrides the imported one. *)

val resolve_topology_instances :
  Ast.translation_unit ->
  Ast.def_topology ->
  (string * Ast.def_component_instance * Ast.def_component) list
(** [resolve_topology_instances tu topo] is
    [(instance_name, component_instance, component)] for each instance of [topo]
    whose definition and component resolve in [tu]. *)

val collect_direct_connections :
  Ast.def_topology -> (string * Ast.connection list) list
(** [collect_direct_connections topo] is the direct connections of [topo]
    grouped by snake-case graph name, in first-seen order. Groups with the same
    name are merged; the [Dataflow] group is excluded. *)

val all_connections : (string * Ast.connection list) list -> Ast.connection list
(** [all_connections groups] is the concatenation of the connections in
    [groups]. *)

val pid_inst_name : Ast.port_instance_id -> string
(** [pid_inst_name pid] is the instance name of [pid]. *)
