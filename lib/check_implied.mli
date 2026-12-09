(** Implied uses of framework definitions.

    [Check_implied] checks the uses of F Prime framework definitions that the
    model makes without naming them: a string type name uses the type
    [FwSizeStoreType], and the constant [FW_FIXED_LENGTH_STRING_SIZE] when it
    has no size, and a special port instance uses the [Fw] port of its kind,
    such as [Fw.Time] for [time get]. An implied use names its definition from
    the top of the model, wherever it occurs. This module is internal to the
    [fpp] library. *)

type use = {
  kind : Check_tu_env.symbol_kind;  (** The kind of the definition. *)
  name : string list;  (** Its qualified name. *)
  why : string;  (** What makes the use, for diagnostics. *)
}
(** The type for implied uses. *)

val of_type_name : Ast.type_name -> use list
(** [of_type_name tn] is the implied uses of [tn], not counting those of its
    size. *)

val qual_ident : Ast.loc -> use -> Ast.qual_ident
(** [qual_ident loc u] is the absolute name of the definition that [u] uses, at
    [loc]. *)

val run :
  scope:Check_env.scope ->
  Check_tu_env.tu_env ->
  type_args:Ast.type_name Ast.node list ->
  Ast.module_member Ast.node Ast.annotated list ->
  Check_env.diagnostic list
(** [run ~scope env ~type_args members] is an error for each implied use of
    [members] and of the template type arguments [type_args] whose definition is
    not in [env]. *)
