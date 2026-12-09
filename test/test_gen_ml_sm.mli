(** Alcotest suite for the OCaml that {!Fpp.Gen_ml} generates from state
    machines. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the name and the test cases this module adds to the run. *)
