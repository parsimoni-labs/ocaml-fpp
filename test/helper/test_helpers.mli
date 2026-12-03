(** Shared test utilities for {!Fpp.Check} tests. *)

val parse : string -> Fpp.Ast.translation_unit
(** [parse s] is the translation unit [s] parses to. Fails the test on a parse
    error. *)

val diags : string -> Fpp.Check.diagnostic list
(** [diags s] is what {!Fpp.Check.run} reports on [s] with the default
    configuration. *)

val diags_with_config :
  warning_spec:Fpp.Check.directive list ->
  error_spec:Fpp.Check.directive list ->
  string ->
  Fpp.Check.diagnostic list
(** [diags_with_config ~warning_spec ~error_spec s] is {!diags} with the
    configuration [warning_spec] and [error_spec] give. *)

val errors : string -> Fpp.Check.diagnostic list
(** [errors s] is the errors among [diags s]. *)

val warnings : string -> Fpp.Check.diagnostic list
(** [warnings s] is the warnings among [diags s]. *)

val msg_contains : substr:string -> string -> bool
(** [msg_contains ~substr msg] is [true] iff [substr] occurs in [msg]. *)

val format_diags : Fpp.Check.diagnostic list -> string
(** [format_diags ds] is the messages of [ds], separated by ["; "]. *)

val expect_error : substr:string -> string -> unit
(** [expect_error ~substr s] fails unless an error on [s] contains [substr]. *)

val expect_no_errors : string -> unit
(** [expect_no_errors s] fails if [s] has an error. *)

val expect_warning : substr:string -> string -> unit
(** [expect_warning ~substr s] fails unless a warning on [s] contains [substr].
*)

val expect_no_warnings : string -> unit
(** [expect_no_warnings s] fails if [s] has a warning. *)
