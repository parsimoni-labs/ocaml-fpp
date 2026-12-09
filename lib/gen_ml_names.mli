(** OCaml names for generated code.

    [Gen_ml_names] converts FPP identifiers and type names into the OCaml
    identifiers, module names and type expressions used by {!Gen_ml_sm} and
    {!Gen_ml_topology}. This module is internal to the [fpp] library. *)

val snake_of_camel : string -> string
(** [snake_of_camel s] is [s] in lowercase with an underscore before each
    uppercase letter except the first, e.g. ["DoorOpen"] becomes ["door_open"].
*)

val constructor_name : string -> string
(** [constructor_name s] is [s] with its first letter capitalised, for use as an
    OCaml constructor or module name. *)

(** {1:types Types} *)

val ocaml_type_of_fpp_type :
  ?type_env:(string * string) list -> Ast.type_name -> string
(** [ocaml_type_of_fpp_type ~type_env tn] is the OCaml type expression for [tn]:
    [int] for an integer type of at most 32 bits, as MirageOS takes them,
    [int64] for a 64-bit one, [float], [bool] and [string]. Qualified names
    found in [type_env] (default [[]]) map to the associated OCaml type; other
    qualified names map to a module path ending in the type name as
    {!sanitize_ident} spells it. *)

val cmdliner_conv : Ast.type_name -> string
(** [cmdliner_conv tn] is the name of the [Cmdliner.Arg] converter of the values
    of [tn]: that of its OCaml type, and [string] for a named type. *)

val literal : Ast.type_name -> Check_tu_env.eval_result -> string option
(** [literal tn v] is the OCaml literal of [v], a value of [tn], in the OCaml
    type of [tn], or a string literal for a named type. It is [None] when [v] is
    not a value of that OCaml type. *)

(** {1:idents Identifiers} *)

val sanitize_ident : string -> string
(** [sanitize_ident name] is the snake-case form of [name], prefixed with [_]
    when it starts with a digit and suffixed with [_] when it is an OCaml
    keyword. *)

(** {1:spellings Spellings} *)

val name_parts : string list -> string -> string list
(** [name_parts qs q] is the OCaml name of [q], one of the qualified names [qs],
    as a list of parts: [[n]] for its own name [n], or the parts of [q] when
    another of [qs] has an own name that is spelt the same in OCaml. *)

type spelling = string * Ast.ident Ast.node * string
(** The type for OCaml spellings: what is spelt, where it is defined, and its
    spelling. *)

val error :
  scope:Check.scope ->
  Ast.ident Ast.node ->
  ('a, Format.formatter, unit, Check.diagnostic) format4 ->
  'a
(** [error ~scope id fmt] is the error in [scope] at [id] whose message [fmt]
    formats. *)

val clashes :
  scope:Check.scope ->
  ?taken:string list ->
  string ->
  spelling list ->
  Check.diagnostic list
(** [clashes ~scope ~taken kind spellings] is an error in [scope] for each of
    [spellings] that is spelt as one before it, or as one of [taken] (default
    [[]]), which the generated code defines. [kind] says what the spellings are,
    e.g. ["type name"]. *)
