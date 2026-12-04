(** Alcotest suite for {!Fpp.Gen_ml} state machine to OCaml code generation. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the name and the test cases this module adds to the run. *)
