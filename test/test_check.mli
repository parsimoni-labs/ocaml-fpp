(** Conformance with the upstream fpp-check tests: ofpp must agree with the
    expected output of each test, unless the test is listed as an expected
    failure. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the name and the test cases this module adds to the run. *)
