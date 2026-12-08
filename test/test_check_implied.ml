(** Tests for {!Check_implied}: implied uses of framework definitions.

    Exercises the uses that string types and special ports imply through the
    public {!Fpp.Check} API. Derived from upstream [type/], [expr/], [template/]
    and [port_instance/] tests. *)

open Test_helpers

let test_string_defined () =
  expect_no_errors
    {|
    type FwSizeStoreType = U16
    constant FW_FIXED_LENGTH_STRING_SIZE = 80
    module M {
      type T = string
      port P(s: string size 10)
      passive component C { struct S { x: string } }
    }
  |}

let test_size_store_missing () =
  expect_error ~substr:"undefined type 'FwSizeStoreType'"
    {| type T = string size 10 |};
  expect_error ~substr:"undefined type 'FwSizeStoreType'"
    {| constant c = sizeof(string size 20) |};
  expect_error ~substr:"undefined type 'FwSizeStoreType'"
    {| port P(s: string size 10) |};
  expect_error ~substr:"undefined type 'FwSizeStoreType'"
    {|
    state machine S {
      signal s: string size 4
      initial enter A
      state A
    }
  |}

let test_default_size_missing () =
  expect_error ~substr:"undefined constant 'FW_FIXED_LENGTH_STRING_SIZE'"
    {|
    type FwSizeStoreType = U16
    type T = string
  |};
  expect_no_errors
    {|
    type FwSizeStoreType = U16
    type T = string size 4
  |}

(* An implied use names its definition from the top of the model. *)
let test_from_the_top () =
  expect_error ~substr:"undefined type 'FwSizeStoreType'"
    {| module M { type FwSizeStoreType = U16; type T = string size 100 } |};
  expect_error ~substr:"undefined port 'Fw.Time'"
    {|
    module M {
      module Fw { port Time }
      passive component C { time get port timeGetOut }
    }
  |};
  expect_no_errors
    {|
    module Fw { port Time }
    module M { passive component C { time get port timeGetOut } }
  |}

let test_template () =
  expect_error ~substr:"undefined type 'FwSizeStoreType'"
    {|
    module template T(type U) { constant c = 0 }
    expand T(type string size 256)
  |};
  expect_error ~substr:"undefined type 'FwSizeStoreType'"
    {|
    module template T(type FwSizeStoreType) {
      array A = [1] string size 256
    }
    expand T(type U32)
  |}

let test_cycle () =
  expect_error ~substr:"dependency cycle"
    {|
    type FwSizeStoreType = U16
    type T = string size sizeof(T)
  |};
  expect_error ~substr:"dependency cycle"
    {|
    type FwSizeStoreType = U16
    constant FW_FIXED_LENGTH_STRING_SIZE = sizeof(string)
  |}

let suite =
  ( "check_implied",
    [
      Alcotest.test_case "string_defined" `Quick test_string_defined;
      Alcotest.test_case "size_store_missing" `Quick test_size_store_missing;
      Alcotest.test_case "default_size_missing" `Quick test_default_size_missing;
      Alcotest.test_case "from_the_top" `Quick test_from_the_top;
      Alcotest.test_case "template" `Quick test_template;
      Alcotest.test_case "cycle" `Quick test_cycle;
    ] )
