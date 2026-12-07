(** Component instance and topology validation.

    Validates component instances (property requirements by component kind),
    instance ID conflicts, and topology members (imports, connection patterns,
    instance references). This module is internal to the [fpp] library. *)

val check_topology :
  scope:string ->
  unconnected:Check_env.level ->
  sync_cycle:Check_env.level ->
  Topology.ctx ->
  Check_tu_env.tu_env ->
  Ast.def_topology ->
  full_name:string ->
  Check_env.diagnostic list
(** [check_topology ~scope ~unconnected ~sync_cycle ctx env topo ~full_name] is
    the diagnostics of the topology [topo], defined in the scope [env], whose
    full name is [full_name]. Its expansion is the one of [ctx]. *)

val run :
  scope:string ->
  unconnected:Check_env.level ->
  sync_cycle:Check_env.level ->
  Check_tu_env.tu_env ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~scope ~unconnected ~sync_cycle env members] is the diagnostics of the
    component instances and topologies of [members]. [unconnected] and
    [sync_cycle] are the levels of the two topology analyses. *)
