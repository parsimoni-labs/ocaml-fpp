(** Shared test utilities. *)

val parse : ?filename:string -> string -> Fpp.Ast.translation_unit
(** [parse ~filename s] is the translation unit [s] parses to, with locations in
    [filename] (defaults to ["<string>"]). Fails the test on a parse error,
    printing [s]. *)

val parse_file : ?includes:bool -> string -> Fpp.Ast.translation_unit
(** [parse_file ~includes file] is {!Fpp.parse_file} of [file]. Fails the test
    on a parse error. *)

val render :
  (Fpp.Ast.translation_unit -> 'a Fmt.t) ->
  (Fpp.Ast.translation_unit -> 'a list) ->
  string ->
  string
(** [render pp items s] is what [pp tu] formats for each of [items tu], where
    [tu] is [parse s]. *)

val with_files : (string * string) list -> ((string -> string) -> 'a) -> 'a
(** [with_files files f] is [f path] with each [(name, content)] of [files]
    written to [path name], in a new temporary directory removed afterwards. *)

val check_output : msg:string -> string -> string -> unit
(** [check_output ~msg actual expected] fails unless [actual] is [expected],
    both trimmed and without trailing blanks on each line. *)

val framework : string
(** [framework] is the F Prime framework definitions that a model uses without
    naming them, on one line: the port type of each special port, the type that
    stores the length of a string, an alias of [U16], and the size of a string
    type with no size, [80], as {!Fpp.Check} names them. *)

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

val with_severity :
  [ `Error | `Warning ] ->
  Fpp.Check.diagnostic list ->
  Fpp.Check.diagnostic list
(** [with_severity severity ds] is the diagnostics of [ds] of [severity]. *)

val errors : string -> Fpp.Check.diagnostic list
(** [errors s] is the errors among [diags s]. *)

val line : Fpp.Check.diagnostic -> string
(** [line d] is [d] as [line:col: msg]. *)

val error_lines : string -> string list
(** [error_lines s] is the {!line} of each of [errors s], in the order of their
    locations. *)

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

val walk : string -> string list
(** [walk root] is every file and directory under the directory [root], at any
    depth, relative to [root]: the entries of each directory sorted by name,
    each directory before its own entries.

    @raise Sys_error if [root] cannot be read. *)

(** The upstream tests vendored under [upstream] by [scripts/sync_upstream.ml],
    and how a harness compares ofpp with their expected output. *)
module Upstream : sig
  val dir : string
  (** [dir] is the directory of the vendored tests. *)

  val read : string -> string
  (** [read path] is the content of [path]. *)

  val fpp_files : string -> string list
  (** [fpp_files sub] is the [.fpp] files under the directory [sub] of {!dir},
      at any depth and sorted by name, each relative to {!dir}. It is [[]] when
      there is no such directory. *)

  val tests : string -> string list
  (** [tests script] is the tests a shell [script] of upstream lists: the words
      between the quotes of its [tests="..."]. *)

  type position = { file : string; line : int; col : int option }
  (** The type for positions that the upstream tool prints: a file base name, a
      line and a column, both counted from 1. *)

  val ref_positions : string -> position list
  (** [ref_positions ref_txt] is the positions that the upstream tool reports
      its error at in [ref_txt]: the first location it prints before [error:],
      or, when it prints none there, the lines of every location of [ref_txt],
      without their columns. *)

  val at : position list -> Fpp.Ast.loc -> bool
  (** [at positions loc] is [true] iff the base name of the file of [loc], its
      line and its column are those of a position of [positions], whose column
      counts only if it has one. *)

  val cases :
    expected_failures:(string * string) list ->
    (string * string option Lazy.t) list ->
    unit Alcotest.test_case list
  (** [cases ~expected_failures verdicts] is a test case per [(test, why)] of
      [verdicts], where [why] is [None] when ofpp agrees with upstream on [test]
      and the reason it does not otherwise. A test case fails when ofpp
      disagrees on a test that [expected_failures] does not list, or agrees on
      one that it does. The first case, [expected_failures], fails when an entry
      names no test, or when tests disagree that are not listed, and prints
      those as entries to paste into the list. *)
end
