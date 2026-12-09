(** Redefinition checks.

    [Check_redef] finds a name defined twice in the same namespace of a scope,
    where a scope is the translation unit, a module, a component, an enum or a
    struct. The port instances of a component are those of its port interface,
    which {!Check_comp} checks. This module is internal to the [fpp] library. *)

val run :
  scope:Check_env.scope ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~scope members] is an error for each name defined twice in the same
    namespace of a scope of [members]. *)
