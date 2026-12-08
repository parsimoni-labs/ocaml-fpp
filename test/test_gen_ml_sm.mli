(** Alcotest suite for {!Fpp.Gen_ml.pp}, the OCaml generated from state
    machines. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the name and the test cases this module adds to the run. *)
