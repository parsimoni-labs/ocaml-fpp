(** Expansion of module templates.

    This module is internal to the [fpp] library. *)

val run :
  Ast.translation_unit -> Ast.translation_unit * Check_env.diagnostic list
(** [run tu] is [tu] with each template expansion specifier replaced by the
    members that it expands to, with the errors of the expansions that it drops:
    those that name no template, or whose arguments do not match the parameters
    of their template. Template definitions are kept. *)
