(** Tests for {!Check_framework}: the rules on F Prime framework definitions.

    Exercises the type and constant rules and the module qualifiers through the
    public {!Fpp.Check} API. Derived from upstream [framework_defs/] tests. *)

open Test_helpers

let test_valid () =
  expect_no_errors
    {|
    type PlatformSizeType = U64
    type FwSizeType = PlatformSizeType
    type FwIndexType = I32
    constant FW_COM_BUFFER_MAX_SIZE = 512
    constant FW_CMD_ARG_BUFFER_MAX_SIZE = FW_COM_BUFFER_MAX_SIZE - 8
    constant FW_ASSERT_COUNT_MAX = 0
    module Fw {
      enum DpState { UNTRANSMITTED, TRANSMITTED }
      module DpCfg { constant CONTAINER_USER_DATA_SIZE = 32 }
    }
    type FwOther = F32
  |}

let test_type_rules () =
  expect_error ~substr:"must be an alias of an integer type"
    {| array FwEventIdType = [3] U32 |};
  expect_error ~substr:"must be an alias of an integer type"
    {| enum FwOpcodeType { X } |};
  expect_error ~substr:"must be an alias of an integer type"
    {| type FwChanIdType = F32 |};
  expect_error ~substr:"must be an alias of a signed integer type"
    {| type T = U32; type FwIndexType = T |};
  expect_error ~substr:"must be an alias of an unsigned integer type"
    {| type FwSizeType = I64 |};
  expect_error ~substr:"must be an enum" {| module Fw { struct DpState { } } |}

let test_constant_rules () =
  expect_error ~substr:"must have an integer type"
    {| constant FW_LOG_STRING_MAX_SIZE = 1.5 |};
  expect_error ~substr:"must have an integer type"
    {| enum E { A }; constant FW_ASSERT_COUNT_MAX = E.A |};
  expect_error ~substr:"must be a nonnegative integer constant"
    {| constant FW_ASSERT_COUNT_MAX = -1 |};
  expect_error ~substr:"must be a positive integer constant"
    {| constant FW_CMD_ARG_BUFFER_MAX_SIZE = 0 |};
  expect_error ~substr:"must be a string size constant"
    {| constant FW_FIXED_LENGTH_STRING_SIZE = -1 |};
  expect_error ~substr:"must be a positive integer constant"
    {| module Fw { module DpCfg { constant CONTAINER_USER_DATA_SIZE = 0 } } |}

let test_module_qualifiers () =
  expect_error ~substr:"must have module qualifiers"
    {| module Fw { passive component DpCfg { enum ProcType { X, Y } } } |};
  expect_error ~substr:"must have module qualifiers"
    {|
    module Fw {
      passive component DpCfg { constant CONTAINER_USER_DATA_SIZE = 10 }
    }
  |}

let suite =
  ( "check_framework",
    [
      Alcotest.test_case "valid" `Quick test_valid;
      Alcotest.test_case "type_rules" `Quick test_type_rules;
      Alcotest.test_case "constant_rules" `Quick test_constant_rules;
      Alcotest.test_case "module_qualifiers" `Quick test_module_qualifiers;
    ] )
