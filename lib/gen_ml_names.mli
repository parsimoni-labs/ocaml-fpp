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

val ocaml_type_of_fpp_type :
  ?type_env:(string * string) list -> Ast.type_name -> string
(** [ocaml_type_of_fpp_type ~type_env tn] is the OCaml type expression for [tn].
    Qualified names found in [type_env] (default [[]]) map to the associated
    OCaml type; other qualified names map to a module path ending in the
    snake-case type name. *)

val sanitize_ident : string -> string
(** [sanitize_ident name] is the snake-case form of [name], prefixed with [_]
    when it starts with a digit and suffixed with [_] when it is an OCaml
    keyword. *)
