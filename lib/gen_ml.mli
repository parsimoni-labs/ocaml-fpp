(** OCaml code generation.

    [Gen_ml] generates OCaml from FPP state machines and topologies. A state
    machine becomes a module with a state GADT and a [Make] functor over its
    actions and guards. A topology becomes module aliases, the functor
    applications of its instances and one lazy binding per connection graph. A
    state machine with no body generates nothing. *)

(** {1:targets Targets} *)

(** The type for deployment targets of an entry point. *)
type target = Unix | MacOS | Xen | Qubes | Hvt | Spt | Virtio | Muen | Genode

val target_of_string : string -> target option
(** [target_of_string s] is the target named [s], case ignored, with ["macosx"]
    or ["macos"] for {!MacOS}, and [None] if there is none. *)

val os_module_of_target : target -> string
(** [os_module_of_target t] is the OS main module of [t]: ["Unix_os"] for
    {!Unix} and {!MacOS}, ["Xen_os"] for {!Xen} and {!Qubes}, and ["Solo5_os"]
    otherwise. *)

(** {1:sm State machines} *)

val pp : Ast.def_state_machine Fmt.t
(** [pp] formats a state machine as an OCaml module. It formats nothing for a
    state machine with no body. The state machine must have no errors in
    {!Check.run}.

    @raise Invalid_argument on some state machines that have errors. *)

(** {1:topologies Topologies} *)

val pp_topology : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology tu] formats a topology of [tu] as OCaml code. It formats
    nothing when {!topology_has_output} is [false]. *)

val topology_has_output : Ast.translation_unit -> Ast.def_topology -> bool
(** [topology_has_output tu topo] is [true] iff an instance of [topo] resolves
    to a component that is not named [Runtime], that is iff {!pp_topology}
    formats something. *)

val topology_is_fully_bound : Ast.translation_unit -> Ast.def_topology -> bool
(** [topology_is_fully_bound tu topo] is [topology_has_output tu topo]. *)

val topology_connect_names :
  Ast.translation_unit -> Ast.def_topology -> string list
(** [topology_connect_names tu topo] is the snake-case names of the direct
    graphs of [topo], [Dataflow] excluded, in first-seen order. *)

val topology_active_instance_names :
  Ast.translation_unit -> Ast.def_topology -> (string * string) list
(** [topology_active_instance_names tu topo] is [(name, name)] for each lazy
    group binding of [topo], in emission order. {!val-pp_entry_point} forces the
    last one. *)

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
    of [os_module_of_target target]. It formats nothing if [names] is empty. *)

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

(** {1:helpers Topology helpers} *)

val collect_topologies : Ast.translation_unit -> Ast.def_topology list
(** [collect_topologies tu] is the top-level topologies of [tu] and the first
    topology of each top-level module. *)

val flatten_topology :
  Ast.translation_unit -> Ast.def_topology -> Ast.def_topology
(** [flatten_topology tu topo] is [topo] with its [import] directives resolved
    recursively. The public instances and the connections of imported topologies
    are merged in; an instance that [topo] declares again overrides the imported
    one. *)

val resolve_topology_instances :
  Ast.translation_unit ->
  Ast.def_topology ->
  (string * Ast.def_component_instance * Ast.def_component) list
(** [resolve_topology_instances tu topo] is
    [(instance_name, component_instance, component)] for each instance of [topo]
    whose definition and component resolve in [tu]. *)

val collect_direct_connections :
  Ast.def_topology -> (string * Ast.connection list) list
(** [collect_direct_connections topo] is the connections of the direct graphs of
    [topo], grouped by snake-case graph name in first-seen order. Graphs with
    the same name are merged and the [Dataflow] graph is excluded. *)

val all_connections : (string * Ast.connection list) list -> Ast.connection list
(** [all_connections groups] is the concatenation of the connections of
    [groups]. *)

val pid_inst_name : Ast.port_instance_id -> string
(** [pid_inst_name pid] is the dotted instance name of [pid]. *)
