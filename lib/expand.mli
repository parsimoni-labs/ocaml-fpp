(** Expansion of module templates.

    This module is internal to the [fpp] library. *)

type argument = {
  scope : string;  (** The module of the expansion, for diagnostics. *)
  name : string;  (** The parameter. *)
  type_ : Ast.type_name Ast.node;  (** Its type, with absolute names. *)
  value : Ast.expr Ast.node;  (** The argument, with absolute names. *)
}
(** The type for constant arguments, which convert to the type of their
    parameter. *)

val run :
  Ast.translation_unit ->
  Ast.translation_unit * Check_env.diagnostic list * argument list
(** [run tu] is [tu] with each template expansion specifier replaced by the
    members that it expands to, the errors of its templates and expansions, and
    the constant arguments of its expansions. An expansion that names no
    template, or whose arguments do not match the parameters of its template,
    expands to nothing. Template definitions are kept. *)
