(** F Prime framework definitions.

    [Check_framework] checks the type and constant definitions whose qualified
    names are those of the F Prime framework definitions: each follows the rule
    of its name, such as [FwSizeType] being an alias of an unsigned integer
    type, and has only modules as qualifiers. This module is internal to the
    [fpp] library. *)

val run :
  scope:Check_env.scope ->
  Check_tu_env.tu_env ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~scope env members] is the errors of the framework definitions of
    [members]. *)
