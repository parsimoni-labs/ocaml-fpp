(** Location erasure.

    Each function rebuilds its argument with every {!Ast.loc} replaced by
    {!Ast.dummy_loc}, so that two trees parsed from different texts compare with
    [=] when they differ only in where their nodes were. Annotations are kept.
*)

val translation_unit : Ast.translation_unit -> Ast.translation_unit
(** [translation_unit tu] is [tu] with every location set to {!Ast.dummy_loc}.
*)

val topology_members :
  Ast.topology_member Ast.node Ast.annotated list ->
  Ast.topology_member Ast.node Ast.annotated list
(** [topology_members ms] is [ms] with every location set to {!Ast.dummy_loc}.
*)
