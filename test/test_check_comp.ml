(** Tests for {!Check_comp}: component definition validation.

    Exercises component member checks, port requirements, and import constraints
    through the public {!Fpp.Check} API. Derived from upstream [component/] and
    [component_instance_def/] tests. *)

open Test_helpers

(* ── Pass cases ──────────────────────────────────────────────────────── *)

let test_passive_component () = expect_no_errors {| passive component C { } |}

let test_passive_with_sync_port () =
  expect_no_errors
    {|
    port P
    passive component C {
      sync input port p: P
    }
  |}

let test_passive_with_members () =
  expect_no_errors
    {|
    passive component C {
      constant x = 42
      enum E { A, B }
      array A = [2] U32
      struct S { f: U32 }
    }
  |}

(* ── Async input requirement ─────────────────────────────────────────── *)

let test_active_requires_async () =
  expect_error ~substr:"must have at least one async input"
    {| active component C { } |}

let test_queued_requires_async () =
  expect_error ~substr:"must have at least one async input"
    {| queued component C { } |}

(* ── Passive restrictions ────────────────────────────────────────────── *)

let test_async_port_in_passive () =
  expect_error ~substr:"not allowed in passive"
    {|
    port P
    passive component C {
      async input port p: P
    }
  |}

let test_internal_port_in_passive () =
  expect_error ~substr:"not allowed in passive"
    {|
    passive component C {
      internal port ip
    }
  |}

let test_async_command_in_passive () =
  expect_error ~substr:"not allowed in passive"
    {|
    passive component C {
      async command c
    }
  |}

(* ── Command spec checks ────────────────────────────────────────────── *)

let test_command_negative_opcode () =
  expect_error ~substr:"non-negative"
    {|
    port P
    active component C {
      async input port p: P
      async command c opcode -1
    }
  |}

(* ── Event spec checks ──────────────────────────────────────────────── *)

let test_event_format_mismatch () =
  expect_error ~substr:"format string"
    {|
    port P
    active component C {
      async input port p: P
      event e(x: U32) severity activity high format "{} {}"
    }
  |}

(* ── Undefined type in component ─────────────────────────────────────── *)

let test_undefined_type () =
  expect_error ~substr:"undefined type"
    {|
    passive component C {
      array A = [3] Nonexistent
    }
  |}

(* ── Duplicate ID detection ──────────────────────────────────────────── *)

let test_duplicate_command_opcode () =
  expect_error ~substr:"duplicate command opcode"
    {|
    port P
    active component C {
      async input port p: P
      async command a opcode 0
      async command b opcode 0
    }
  |}

(* ── Data product ports (checked against fpp-check) ─────────────────── *)

let test_product_get_no_request () =
  expect_no_errors
    {|
    module Fw {
      port DpGet
      port DpSend
      port Time
    }
    passive component C {
      product get port productGetOut
      product send port productSendOut
      time get port timeGetOut
      product record R: U32
      product container K
    }
  |}

let test_product_request_needs_recv () =
  expect_error ~substr:"no product recv port"
    {|
    module Fw {
      port DpRequest
    }
    passive component C { product request port productRequestOut }
  |}

(* ── Ports that dictionary specifiers need (checked against fpp-check) ── *)

let fw =
  {|
    module Fw {
      port Cmd; port CmdReg; port CmdResponse
      port Log; port LogText; port Time
      port PrmGet; port PrmSet; port Tlm
      port DpGet; port DpSend
    }
  |}

let test_event_ports () =
  expect_error ~substr:"has events but no text event port"
    (fw
   ^ {|
    passive component C {
      event port eventOut
      time get port timeGetOut
      event E severity activity low format "e"
    }
  |}
    );
  expect_error ~substr:"has events but no time get port"
    (fw
   ^ {|
    passive component C {
      event port eventOut
      text event port textEventOut
      event E severity activity low format "e"
    }
  |}
    )

let test_param_ports () =
  expect_error ~substr:"has parameters but no command recv port"
    (fw
   ^ {|
    passive component C {
      param get port prmGetOut
      param set port prmSetOut
      param P: U32
    }
  |}
    )

let test_telemetry_ports () =
  expect_error ~substr:"has telemetry but no time get port"
    (fw
   ^ {|
    passive component C {
      telemetry port tlmOut
      telemetry T: U32
    }
  |}
    )

let test_product_time_port () =
  expect_error ~substr:"has data products but no time get port"
    (fw
   ^ {|
    passive component C {
      product get port productGetOut
      product send port productSendOut
      product record R: U32
      product container K
    }
  |}
    )

let test_all_ports () =
  expect_no_errors
    (fw
   ^ {|
    passive component C {
      command recv port cmdIn
      command reg port cmdRegOut
      command resp port cmdResponseOut
      event port eventOut
      text event port textEventOut
      time get port timeGetOut
      param get port prmGetOut
      param set port prmSetOut
      telemetry port tlmOut
      sync command C
      event E severity activity low format "e"
      param P: U32
      telemetry T: U32
    }
  |}
    )

(* ── Interface imports ─────────────────────────────────────────────── *)

let test_import_undefined_interface () =
  expect_error ~substr:"undefined interface 'Fw.Nope'"
    {| passive component C { import Fw.Nope } |}

let test_interface_import_undefined () =
  expect_error ~substr:"undefined interface 'Nope'"
    {| interface I { import Nope } |}

let test_import_port_as_interface () =
  expect_error ~substr:"'P' is a port, not an interface"
    {|
    port P
    passive component C { import P }
  |}

let test_import_interface_ok () =
  expect_no_errors
    {|
    port P
    module Fw { interface I { sync input port p: P } }
    interface J { import Fw.I }
    passive component C { import J }
  |}

let suite =
  ( "check_comp",
    [
      Alcotest.test_case "passive_component" `Quick test_passive_component;
      Alcotest.test_case "passive_with_sync_port" `Quick
        test_passive_with_sync_port;
      Alcotest.test_case "passive_with_members" `Quick test_passive_with_members;
      Alcotest.test_case "active_requires_async" `Quick
        test_active_requires_async;
      Alcotest.test_case "queued_requires_async" `Quick
        test_queued_requires_async;
      Alcotest.test_case "async_port_in_passive" `Quick
        test_async_port_in_passive;
      Alcotest.test_case "internal_port_in_passive" `Quick
        test_internal_port_in_passive;
      Alcotest.test_case "async_command_in_passive" `Quick
        test_async_command_in_passive;
      Alcotest.test_case "command_negative_opcode" `Quick
        test_command_negative_opcode;
      Alcotest.test_case "event_format_mismatch" `Quick
        test_event_format_mismatch;
      Alcotest.test_case "undefined_type" `Quick test_undefined_type;
      Alcotest.test_case "duplicate_command_opcode" `Quick
        test_duplicate_command_opcode;
      Alcotest.test_case "product_get_no_request" `Quick
        test_product_get_no_request;
      Alcotest.test_case "product_request_needs_recv" `Quick
        test_product_request_needs_recv;
      Alcotest.test_case "event_ports" `Quick test_event_ports;
      Alcotest.test_case "param_ports" `Quick test_param_ports;
      Alcotest.test_case "telemetry_ports" `Quick test_telemetry_ports;
      Alcotest.test_case "product_time_port" `Quick test_product_time_port;
      Alcotest.test_case "all_ports" `Quick test_all_ports;
      Alcotest.test_case "import_undefined_interface" `Quick
        test_import_undefined_interface;
      Alcotest.test_case "interface_import_undefined" `Quick
        test_interface_import_undefined;
      Alcotest.test_case "import_port_as_interface" `Quick
        test_import_port_as_interface;
      Alcotest.test_case "import_interface_ok" `Quick test_import_interface_ok;
    ] )
