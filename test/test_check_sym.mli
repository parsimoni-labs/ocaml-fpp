(** Alcotest suite for {!Check_sym} symbol dependency and cycle detection. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the name and the test cases this module adds to the run. *)
