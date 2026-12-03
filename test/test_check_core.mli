(** Alcotest suite for {!Check_core} error-level state machine checks. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the name and the test cases this module adds to the run. *)
