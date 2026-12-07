(** Type and constant checks.

    [Check_def] checks arrays, enums, structs, constants and type aliases at the
    translation-unit level. It evaluates their sizes and defaults, checks their
    format strings and references, and checks the paths of location specifiers.
    This module is internal to the [fpp] library. *)

val run :
  scope:string ->
  Check_tu_env.tu_env ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~scope env members] is the diagnostics of the type and constant
    definitions of [members]. *)

val is_type_displayable :
  Ast.module_member Ast.node Ast.annotated list -> Ast.type_name -> bool
(** [is_type_displayable members tn] is [true] iff [tn] is a displayable type in
    [members]. An abstract type is not displayable. *)
