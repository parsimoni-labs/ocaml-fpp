(** Expansion of module templates.

    This module is internal to the [fpp] library. *)

(** The type for the arguments that are checked once the model is expanded, with
    absolute names: a constant converts to the type of its parameter, and an
    instance implements the interface of its parameter. [scope] is the module of
    the expansion, for diagnostics, and [name] the parameter. A type argument,
    as written, has the implied uses of its type name. *)
type argument =
  | Constant of {
      scope : Check_env.scope;
      name : string;
      type_ : Ast.type_name Ast.node;
      value : Ast.expr Ast.node;
    }
  | Instance of {
      scope : Check_env.scope;
      name : string;
      interface : Ast.qual_ident Ast.node;
      instance : Ast.qual_ident Ast.node;
    }
  | Type of Ast.type_name Ast.node

val run :
  Ast.translation_unit ->
  Ast.translation_unit * Check_env.diagnostic list * argument list
(** [run tu] is [tu] with each template expansion specifier replaced by the
    members that it expands to and the parts of each module merged, the errors
    of its templates and expansions, and the arguments of its expansions that
    are checked once it is expanded. An expansion that names no template, or
    whose arguments do not match the parameters of its template, expands to
    nothing. Template definitions are kept. *)
