(** Translation-unit checks.

    [Check_tu] runs the checks of every definition of a translation unit. They
    cover redefinitions, symbol kinds and dependency cycles, constant
    expressions, component members, and instances and topologies. This module is
    internal to the [fpp] library. *)

val run :
  unconnected:Check_env.level ->
  sync_cycle:Check_env.level ->
  Topology.ctx ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~unconnected ~sync_cycle ctx members] is the diagnostics of the
    translation unit [members], whose names and topology expansions are those of
    [ctx]. [unconnected] and [sync_cycle] are the levels of the two topology
    analyses. *)
