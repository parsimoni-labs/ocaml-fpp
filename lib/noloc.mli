(** Location erasure.

    Each function rebuilds its argument with every {!Ast.loc} replaced by
    {!Ast.dummy_loc}, so that two trees parsed from different texts compare with
    [=] when they differ only in where their nodes were. Annotations are kept.
*)

(** [Map (L)] rebuilds trees with every location [l] replaced by [L.loc l]. *)
module Map (_ : sig
  val loc : Ast.loc -> Ast.loc
end) : sig
  val translation_unit : Ast.translation_unit -> Ast.translation_unit
  (** [translation_unit tu] is [tu] with every location [l] replaced by
      [L.loc l]. *)

  val module_member :
    Ast.module_member Ast.node Ast.annotated ->
    Ast.module_member Ast.node Ast.annotated
  (** [module_member m] is [m] with every location [l] replaced by [L.loc l]. *)
end

val translation_unit : Ast.translation_unit -> Ast.translation_unit
(** [translation_unit tu] is [tu] with every location set to {!Ast.dummy_loc}.
*)

val module_member :
  Ast.module_member Ast.node Ast.annotated ->
  Ast.module_member Ast.node Ast.annotated
(** [module_member m] is [m] with every location set to {!Ast.dummy_loc}. *)

val topology_members :
  Ast.topology_member Ast.node Ast.annotated list ->
  Ast.topology_member Ast.node Ast.annotated list
(** [topology_members ms] is [ms] with every location set to {!Ast.dummy_loc}.
*)

val expr : Ast.expr -> Ast.expr
(** [expr e] is [e] with every location set to {!Ast.dummy_loc}. *)
