(** Tests for {!Check_comp}: component definition validation.

    Exercises component member checks, port requirements, and import constraints
    through the public {!Fpp.Check} API. Derived from upstream [component/] and
    [component_instance_def/] tests. *)

open Test_helpers

(* {1 Pass cases} *)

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

(* {1 Async input requirement} *)

let test_active_requires_async () =
  expect_error ~substr:"must have at least one async input"
    {| active component C { } |}

let test_queued_requires_async () =
  expect_error ~substr:"must have at least one async input"
    {| queued component C { } |}

(* {1 Passive restrictions} *)

(* As fpp-check, a passive component has no async input, its own or imported:
   each is an error at its specifier. *)
let test_async_in_passive () =
  let passive body =
    List.filter
      (msg_contains ~substr:"passive component")
      (Fmt.kstr error_lines
         {|port P
state machine M
interface I {
  async input port i: P
  async input port j: P
}
passive component C {
  %s
}|}
         body)
  in
  let check body expected =
    Alcotest.(check (list string)) body expected (passive body)
  in
  let may_not at what = at ^ ": passive component 'C' may not have " ^ what in
  check "async input port p: P" [ may_not "8:3" "async input port 'p'" ];
  check "async product recv port r" [ may_not "8:3" "async input port 'r'" ];
  check "async command c" [ may_not "8:3" "async command 'c'" ];
  check "internal port ip" [ may_not "8:3" "internal port 'ip'" ];
  check "state machine instance s: M"
    [ may_not "8:3" "state machine instance 's'" ];
  check "import I"
    [
      may_not "4:3" "async input port 'i'"; may_not "5:3" "async input port 'j'";
    ]

(* {1 Command spec checks} *)

(* An opcode of -1.5 is -1 to fpp-check, which rejects it. *)
let test_command_negative_opcode () =
  let component opcode =
    Fmt.str
      {|
    port P
    active component C {
      async input port p: P
      async command c opcode %s
    }
  |}
      opcode
  in
  expect_error ~substr:"invalid integer value -1: value may not be negative"
    (component "-1");
  expect_error ~substr:"invalid integer value -1: value may not be negative"
    (component "-1.5")

(* {1 Event spec checks} *)

let test_event_format_mismatch () =
  expect_error ~substr:"format string"
    {|
    port P
    active component C {
      async input port p: P
      event e(x: U32) severity activity high format "{} {}"
    }
  |}

(* Each replacement field fits the type of its argument: an event parameter,
   or the value of a channel. *)
let test_event_format_types () =
  expect_error ~substr:"T is not an integer type"
    {|
    passive component C {
      type T = bool
      event E(a: U32, b: T) severity activity low format "{x} {x}"
    }
  |};
  expect_error ~substr:"missing replacement field"
    {| passive component C { telemetry T: U32 format "abc" } |};
  let errs =
    errors
      {| passive component C { event E(a: U) severity activity low format "{d}" } |}
  in
  List.iter
    (fun (d : Fpp.Check.diagnostic) ->
      if msg_contains ~substr:"format string" d.msg then
        Alcotest.failf "undefined type checked against a format: %s" d.msg)
    errs

(* A throttle count is in [1, 2^31), a floating-point count truncated toward
   zero as fpp-check converts it, and a throttle period converts to
   [{ seconds: U32, useconds: U32 }] with fewer than 10^6 microseconds. *)
let test_event_throttle_ranges () =
  let event throttle =
    Fmt.str
      {| passive component C { event E severity activity low format "" %s } |}
      throttle
  in
  expect_error ~substr:"invalid integer value 2147483648: value out of range"
    (event "throttle 0x80000000");
  let zero = "event throttle count must be greater than zero" in
  expect_error ~substr:zero (event "throttle 0.5");
  expect_error ~substr:zero (event "throttle -0.5");
  expect_error ~substr:"invalid integer value -1: value may not be negative"
    (event "throttle -1.5");
  expect_error ~substr:"invalid integer value -4294967296: value out of range"
    (event "throttle -0x100000000");
  expect_error ~substr:"cannot convert"
    (event "throttle 10 every { seconds = 1, minutes = 10 }");
  expect_error
    ~substr:
      "invalid integer value 1000000: useconds must be in the range [0, 999999]"
    (event "throttle 10 every { useconds = 1000000 }");
  expect_error
    ~substr:
      "invalid integer value -1: seconds must be in the range [0, 4294967295]"
    (event "throttle 10 every { seconds = -1 }")

(* Each level of limit appears once in a specifier, and each limit converts
   to the type of the channel. *)
let test_telemetry_limits () =
  let channel spec =
    Fmt.str {| passive component C { telemetry T: %s } |} spec
  in
  expect_error ~substr:"duplicate red limit"
    (channel "U32 high { red 10, red 11 }");
  expect_error ~substr:"cannot convert Integer to bool"
    (channel "bool low { red 0 }");
  expect_error ~substr:"cannot convert Integer to B"
    {|
    passive component C {
      type B = bool
      telemetry T: B low { yellow 1 }
    }
  |}

let test_ref_params () =
  expect_error ~substr:"command 'C' cannot have ref parameters"
    {| passive component C { sync command C(ref a: U32) } |};
  expect_error ~substr:"event 'E' cannot have ref parameters"
    {|
    passive component C {
      event E(ref a: U32) severity activity low format "{}"
    }
  |}

(* The types of event parameters and of parameters are displayable, wherever
   they are defined. *)
let test_displayable_members () =
  expect_error ~substr:"event parameter 'x' type is not displayable"
    {|
    type T
    passive component C {
      event E(x: T) severity activity low format "{}"
    }
  |};
  expect_error ~substr:"parameter 'P' type is not displayable"
    {|
    module M { type T }
    passive component C { param P: M.T }
  |}

let test_param_default () =
  (* fpp-check names an array, an enum or a struct by its kind and its name,
     another type by its name. *)
  expect_error ~substr:"cannot convert [2] Integer to array U32x3"
    {|
    module M { array U32x3 = [3] U32 }
    passive component C { param P: M.U32x3 default [ 0, 1 ] }
  |};
  expect_error ~substr:"cannot convert bool to struct S"
    {|
    struct S { x: U32 }
    passive component C { param P: S default true }
  |};
  expect_error ~substr:"cannot convert bool to T"
    {|
    module M { type T = U32 }
    passive component C { param P: M.T default true }
  |};
  expect_error ~substr:"cannot convert string to U32"
    {| passive component C { param P: U32 default "a" } |};
  (* fpp-check spells a string type without its size. *)
  Alcotest.(check (list string))
    "string type"
    [ "cannot convert Integer to string" ]
    (List.filter_map
       (fun (d : Fpp.Check.diagnostic) ->
         if msg_contains ~substr:"cannot convert" d.msg then Some d.msg
         else None)
       (errors {| passive component C { param P: string size 10 default 1 } |}))

let test_container_priority () =
  expect_error ~substr:"invalid integer value -1: value may not be negative"
    {| passive component C { product container K default priority -1 } |}

(* {1 Undefined type in component} *)

let test_undefined_type () =
  expect_error ~substr:"undefined type"
    {|
    passive component C {
      array A = [3] Nonexistent
    }
  |}

(* {1 Duplicate ID detection} *)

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

(* An implicit identifier is one more than the one before it. *)
let test_duplicate_implicit_id () =
  expect_error ~substr:"duplicate event ID 0x11"
    {|
    passive component C {
      event E1 severity activity low id 0x11 format ""
      event E2 severity activity low id 0x10 format ""
      event E3 severity activity low format ""
    }
  |}

(* The set and save commands of a parameter take opcodes after the commands
   before them. *)
let test_duplicate_param_opcode () =
  expect_error ~substr:"duplicate command opcode 0x1"
    {|
    passive component C {
      param P: U32
      sync command A opcode 1
    }
  |};
  expect_error ~substr:"duplicate command opcode 0x10"
    {|
    passive component C {
      param P: U32 save opcode 0x10
      sync command A opcode 0x10
    }
  |}

let test_duplicate_param_command_name () =
  expect_error ~substr:"duplicate command name 'P_PRM_SET'"
    {|
    passive component C {
      param p: U32
      sync command P_PRM_SET
    }
  |}

(* {1 Data product ports (checked against fpp-check)} *)

let test_product_get_no_request () =
  expect_no_errors
    (framework
   ^ {|
    passive component C {
      product get port productGetOut
      product send port productSendOut
      time get port timeGetOut
      product record R: U32
      product container K
    }
  |}
    )

let test_product_request_needs_recv () =
  expect_error ~substr:"no product recv port"
    (framework
   ^ {|
    passive component C { product request port productRequestOut }
  |}
    )

(* {1 Ports that dictionary specifiers need (checked against fpp-check)} *)

let test_event_ports () =
  expect_error ~substr:"has events but no text event port"
    (framework
   ^ {|
    passive component C {
      event port eventOut
      time get port timeGetOut
      event E severity activity low format "e"
    }
  |}
    );
  expect_error ~substr:"has events but no time get port"
    (framework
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
    (framework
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
    (framework
   ^ {|
    passive component C {
      telemetry port tlmOut
      telemetry T: U32
    }
  |}
    )

let test_product_time_port () =
  expect_error ~substr:"has data products but no time get port"
    (framework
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
    (framework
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

(* {1 Interface imports} *)

let test_import_undefined_interface () =
  expect_error ~substr:"undefined interface 'Fw'"
    {| passive component C { import Fw.Nope } |}

let test_interface_import_undefined () =
  expect_error ~substr:"undefined interface 'Nope'"
    {| interface I { import Nope } |}

let test_import_port_as_interface () =
  expect_error ~substr:"undefined interface 'P'"
    {|
    port P
    passive component C { import P }
  |}

(* As fpp-check, a port without a size has size 1, also when it is matched. *)
let test_matched_sizes () =
  Alcotest.(check (list string))
    "errors"
    [ "5:3: port matching: 'i' has size 2 but 'o' has size 1" ]
    (error_lines
       {|port P
passive component C {
  sync input port i: [2] P
  output port o: P
  match i with o
}
|})

(* As fpp-check, only an async input has a priority or a queue full
   behaviour: a command, a general port or a special port alike. *)
let test_async_only () =
  Alcotest.(check (list string))
    "errors"
    [
      "7:27: only async input may have a priority";
      "8:21: only async input may have queue full behavior";
      "9:33: only async input may have a priority";
      "10:20: only async input may have queue full behavior";
      "11:28: only async input may have a priority";
      "12:28: only async input may have queue full behavior";
    ]
    (error_lines
       ("port P\n" ^ framework
      ^ {|
active component C {
  async input port a: P
  command recv port cr
  command reg port cg
  sync command c priority 1
  guarded command g drop
  sync input port s: P priority 1
  output port o: P drop
  time get port t priority 1
  sync product recv port r drop
  command resp port cs
}
|}
       ))

let test_import_interface_ok () =
  expect_no_errors
    {|
    port P
    module Fw { interface I { sync input port p: P } }
    interface J { import Fw.I }
    passive component C { import J }
  |}

(* {1 Duplicates} *)

(* A repeat is an error at each later one, which names the first with the word
   of fpp-check. A component holds its own ports and those of its imports in
   their order, and imports an interface twice when its ports allow it; an
   interface imports one once. *)
(* As fpp-check, an import is of the interface that its name resolves to:
   two names of one interface import it twice. *)
let test_import_by_full_name () =
  Alcotest.(check (list string))
    "errors"
    [
      "6:5: duplicate interface import 'M.I' (previous occurrence at \
       <string>:5:5)";
    ]
    (error_lines
       {|module M {
  port P
  interface I { sync input port p: P }
  interface J {
    import I
    import .M.I
  }
}|})

let test_duplicates () =
  Alcotest.(check (list string))
    "errors"
    [
      "2:16: duplicate parameter 'a' (previous parameter at <string>:2:8)";
      "8:3: duplicate port instance 'j' (previous instance at <string>:7:3)";
      "9:3: duplicate port instance 'j' (previous instance at <string>:7:3)";
      "11:3: duplicate interface import 'I' (previous occurrence at \
       <string>:10:3)";
      "12:3: duplicate interface import 'I' (previous occurrence at \
       <string>:10:3)";
      "16:27: duplicate parameter 'b' (previous parameter at <string>:16:19)";
      "22:3: duplicate time get port (previous instance at <string>:21:3)";
      "23:3: duplicate time get port (previous instance at <string>:21:3)";
      "25:3: duplicate command opcode 0x1 (previous occurrence at \
       <string>:24:3)";
      "26:3: duplicate command opcode 0x1 (previous occurrence at \
       <string>:24:3)";
      "27:33: duplicate red limit (previous occurrence at <string>:27:26)";
      "27:40: duplicate red limit (previous occurrence at <string>:27:26)";
      "29:3: duplicate port instance 'i', imported from 'I' (previous instance \
       at <string>:28:3)";
      "30:3: duplicate port instance 'i', imported from 'I' (previous instance \
       at <string>:28:3)";
    ]
    (error_lines
       (framework
      ^ {|
port P(a: U32, a: U32)
port Q
interface I { sync input port i: Q }
interface E { }
interface J {
  sync input port j: Q
  sync input port j: Q
  sync input port j: Q
  import I
  import I
  import I
}
active component C {
  async input port p: Q
  internal port r(b: U32, b: U32)
  command recv port cmdIn
  command reg port cmdReg
  command resp port cmdResp
  telemetry port tlm
  time get port t1
  time get port t2
  time get port t3
  sync command A opcode 1
  sync command B opcode 1
  sync command D opcode 1
  telemetry T: U32 low { red 1, red 2, red 3 }
  import I
  import I
  import I
  import E
  import E
}
|}
       ))

(* As fpp-check, a port is a duplicate where it comes second, whether it is
   imported or not. *)
let test_imported_duplicates () =
  let src members =
    Fmt.str
      {|port Q
interface I { sync input port i: Q }
interface J {
  %s
}
passive component C {
  %s
}
|}
      members members
  in
  Alcotest.(check (list string))
    "own, then imported"
    [
      "5:3: duplicate port instance 'i', imported from 'I' (previous instance \
       at <string>:4:3)";
      "9:3: duplicate port instance 'i', imported from 'I' (previous instance \
       at <string>:8:3)";
    ]
    (error_lines (src "sync input port i: Q\n  import I"));
  Alcotest.(check (list string))
    "imported, then own"
    [
      "5:3: duplicate port instance 'i' (previous instance at <string>:4:3)";
      "9:3: duplicate port instance 'i' (previous instance at <string>:8:3)";
    ]
    (error_lines (src "import I\n  sync input port i: Q"))

(* A throttle period converts to [{ seconds: U32, useconds: U32 }] as any
   value converts to a type: each message is fpp-check's. *)
let test_throttle_period () =
  let period every =
    Fmt.kstr errors
      {| passive component C { event E severity activity low format "" throttle 1 every %s } |}
      every
    |> List.filter_map (fun (d : Fpp.Check.diagnostic) ->
        if msg_contains ~substr:"convert" d.msg then Some d.msg else None)
  in
  let check every msg =
    Alcotest.(check (list string))
      every
      [ Fmt.str "cannot convert %s to { seconds: U32, useconds: U32 }" msg ]
      (period every)
  in
  check "true" "bool";
  check {|"a"|} "string";
  check "[1, 2]" "[2] Integer";
  check "{ seconds = 1, x = 2 }" "{ seconds: Integer, x: Integer }";
  check "{ seconds = true }" "{ seconds: bool }"

let suite =
  ( "check_comp",
    [
      Alcotest.test_case "throttle_period" `Quick test_throttle_period;
      Alcotest.test_case "duplicates" `Quick test_duplicates;
      Alcotest.test_case "import by full name" `Quick test_import_by_full_name;
      Alcotest.test_case "imported_duplicates" `Quick test_imported_duplicates;
      Alcotest.test_case "passive_component" `Quick test_passive_component;
      Alcotest.test_case "passive_with_sync_port" `Quick
        test_passive_with_sync_port;
      Alcotest.test_case "passive_with_members" `Quick test_passive_with_members;
      Alcotest.test_case "active_requires_async" `Quick
        test_active_requires_async;
      Alcotest.test_case "queued_requires_async" `Quick
        test_queued_requires_async;
      Alcotest.test_case "async_in_passive" `Quick test_async_in_passive;
      Alcotest.test_case "command_negative_opcode" `Quick
        test_command_negative_opcode;
      Alcotest.test_case "event_format_mismatch" `Quick
        test_event_format_mismatch;
      Alcotest.test_case "event_format_types" `Quick test_event_format_types;
      Alcotest.test_case "event_throttle_ranges" `Quick
        test_event_throttle_ranges;
      Alcotest.test_case "telemetry_limits" `Quick test_telemetry_limits;
      Alcotest.test_case "ref_params" `Quick test_ref_params;
      Alcotest.test_case "displayable_members" `Quick test_displayable_members;
      Alcotest.test_case "param_default" `Quick test_param_default;
      Alcotest.test_case "container_priority" `Quick test_container_priority;
      Alcotest.test_case "async_only" `Quick test_async_only;
      Alcotest.test_case "undefined_type" `Quick test_undefined_type;
      Alcotest.test_case "duplicate_command_opcode" `Quick
        test_duplicate_command_opcode;
      Alcotest.test_case "duplicate_implicit_id" `Quick
        test_duplicate_implicit_id;
      Alcotest.test_case "duplicate_param_opcode" `Quick
        test_duplicate_param_opcode;
      Alcotest.test_case "duplicate_param_command_name" `Quick
        test_duplicate_param_command_name;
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
      Alcotest.test_case "matched_sizes" `Quick test_matched_sizes;
    ] )
