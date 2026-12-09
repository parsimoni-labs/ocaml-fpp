(** OCaml names for generated code.

    [Gen_ml_names] converts FPP identifiers and type names into the OCaml
    identifiers, module names and type expressions used by {!Gen_ml_sm} and
    {!Gen_ml_topology}. This module is internal to the [fpp] library. *)

(** {1:idents Identifiers}

    Each OCaml name of the generated code is spelt from the parts of a name, FPP
    identifiers, by one of these rules. *)

val value : string list -> string
(** [value parts] is the OCaml value name of [parts]: each part in snake case,
    with an underscore before each uppercase letter but the first, joined by
    [_], prefixed with [_] when it starts with a digit and suffixed with [_]
    when it is an OCaml keyword, e.g. [["tlsPort"]] gives ["tls_port"] and
    [["open"]] gives ["open_"]. *)

val unused : string -> string
(** [unused v] is the value name [v] prefixed with [_], for a value that is not
    used. *)

val module_ : string list -> string
(** [module_ parts] is the OCaml module or constructor name of [parts]: joined
    by [_], with the first letter capitalised, e.g. [["M"; "ethernet"]] gives
    ["M_ethernet"]. *)

val flag : string list -> string
(** [flag parts] is the command-line flag of [parts]: each part in snake case,
    joined by [-] in place of each underscore, e.g. [["left"; "gain"]] gives
    ["left-gain"]. *)

val enum_constructor : string -> string
(** [enum_constructor c] is the OCaml constructor of the enum constant [c]: each
    part of [c] between underscores in lowercase with its first letter
    capitalised, joined by [_], e.g. ["FAST_MODE"] gives ["Fast_Mode"]. *)

(** {1:types Types} *)

val ocaml_type_of_fpp_type :
  ?named:(Ast.qual_ident -> string option) -> Ast.type_name -> string
(** [ocaml_type_of_fpp_type ~named tn] is the OCaml type expression for [tn]:
    [int] for an integer type of at most 32 bits, as MirageOS takes them,
    [int64] for a 64-bit one, [float], [bool] and [string]. A qualified name [q]
    is the OCaml type [named q], if any (by default none), or else a module path
    ending in the {!value} of the type name. *)

val cmdliner_conv : Ast.type_name -> string
(** [cmdliner_conv tn] is the name of the [Cmdliner.Arg] converter of the values
    of [tn]: that of its OCaml type, and [string] for a named type. *)

val literal : Ast.type_name -> Check_tu_env.eval_result -> string option
(** [literal tn v] is the OCaml literal of [v], a value of [tn], in the OCaml
    type of [tn], or a string literal for a named type. It is [None] when [v] is
    not a value of that OCaml type. *)

(** {1:spellings Spellings} *)

val name_parts : string list -> string -> string list
(** [name_parts qs q] is the OCaml name of [q], one of the qualified names [qs],
    as a list of parts: [[n]] for its own name [n], or the parts of [q] when
    another of [qs] has an own name that is spelt the same in OCaml. *)

val first_of : key:('a -> 'b) -> 'a list -> 'a list
(** [first_of ~key xs] is [xs] without each element whose [key] is that of one
    before it. *)

type spelling = string * Ast.ident Ast.node * string
(** The type for OCaml spellings: what is spelt, where it is defined, and its
    spelling. *)

val error :
  scope:Check.scope ->
  Ast.loc ->
  ('a, Format.formatter, unit, Check.diagnostic) format4 ->
  'a
(** [error ~scope loc fmt] is the error in [scope] at [loc] whose message [fmt]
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
