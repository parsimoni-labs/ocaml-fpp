(** Symbol kinds and definition cycles.

    [Check_sym] checks that each reference names a symbol of the expected kind
    (type, constant, component, ...), and finds the cycles between definitions.
    This module is internal to the [fpp] library. *)

val run :
  scope:Check_env.scope ->
  Check_tu_env.tu_env ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~scope env members] is the diagnostics of the symbol kinds and
    definition cycles of [members]. *)
