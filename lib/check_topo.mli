(** Component instance and topology checks.

    [Check_topo] checks component instances (the specifiers that the kind of
    their component requires) and the conflicts between their identifiers, and
    topology members (imports, connection patterns, instance references). This
    module is internal to the [fpp] library. *)

val check_topology :
  scope:Check_env.scope ->
  unconnected:Check_env.level ->
  sync_cycle:Check_env.level ->
  Topology.ctx ->
  Check_tu_env.tu_env ->
  Ast.def_topology ->
  Check_env.diagnostic list
(** [check_topology ~scope ~unconnected ~sync_cycle ctx env topo] is the
    diagnostics of the topology [topo], defined in the scope [env]. [scope] is
    the scope of its members, which ends with [topo]. Its expansion is the one
    of [ctx]. *)

val check_instance_arg :
  Topology.ctx ->
  Check_tu_env.tu_env ->
  scope:Check_env.scope ->
  name:string ->
  interface:Ast.qual_ident Ast.node ->
  Ast.qual_ident Ast.node ->
  Check_env.diagnostic list
(** [check_instance_arg ctx env ~scope ~name ~interface instance] is the errors
    of the argument [instance] of the template parameter [name], which must
    implement [interface]: each port of the interface is a port of the instance
    of the same kind, type and size, as in an [implements] clause. *)

val unconnected :
  Check_tu_env.tu_env ->
  Ast.module_member Ast.node Ast.annotated list ->
  (string * string list) list
(** [unconnected env members] is the full name of each topology of [members],
    with the ports that fpp-check [-u] reports as unconnected in it: those with
    a direction of its instances that no connection, direct or from a pattern,
    goes from or to. *)

val run :
  scope:Check_env.scope ->
  unconnected:Check_env.level ->
  sync_cycle:Check_env.level ->
  Check_tu_env.tu_env ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~scope ~unconnected ~sync_cycle env members] is the diagnostics of the
    component instances and topologies of [members]. [unconnected] and
    [sync_cycle] are the levels of the two topology analyses. *)
