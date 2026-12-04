(** Component checks.

    [Check_comp] checks component, port and interface definitions. For a
    component it checks the ports it requires, its member identifiers and
    duplicates, its type references and its special ports. This module is
    internal to the [fpp] library. *)

val run :
  scope:string ->
  Check_tu_env.tu_env ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~scope env members] is the diagnostics of the component, port and
    interface definitions of [members]. *)
