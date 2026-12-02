(** Tests for {!Check_topo}: component instance and topology validation.

    Exercises instance property checks, base ID validation, topology member
    references, and duplicate detection through the public {!Fpp.Check} API.
    Derived from upstream [component_instance_def/] and [top_import/] tests. *)

open Test_helpers

(* ── Instance pass cases ─────────────────────────────────────────────── *)

let test_passive_instance () =
  expect_no_errors
    {|
    passive component C { }
    instance c: C base id 0x100
  |}

let test_topology_with_instance () =
  expect_no_errors
    {|
    passive component C { }
    instance c: C base id 0x100
    topology T { instance c }
  |}

(* ── Instance property requirements ──────────────────────────────────── *)

let test_undefined_component () =
  expect_error ~substr:"undefined component"
    {| instance c: Nonexistent base id 0x100 |}

let test_passive_cannot_have_cpu () =
  expect_error ~substr:"cannot have cpu"
    {|
    passive component C { }
    instance c: C base id 0x100 \
      cpu 0
  |}

let test_passive_no_queue_size () =
  expect_error ~substr:"cannot have queue size"
    {|
    passive component C { }
    instance c: C base id 0x100 \
      queue size 10
  |}

let test_passive_no_stack_size () =
  expect_error ~substr:"cannot have stack size"
    {|
    passive component C { }
    instance c: C base id 0x100 \
      stack size 1024
  |}

let test_passive_cannot_have_priority () =
  expect_error ~substr:"cannot have priority"
    {|
    passive component C { }
    instance c: C base id 0x100 \
      priority 3
  |}

(* ── Base ID validation ──────────────────────────────────────────────── *)

let test_negative_base_id () =
  expect_error ~substr:"negative base ID"
    {|
    passive component C { }
    instance c: C base id -1
  |}

(* ── Topology duplicate detection ────────────────────────────────────── *)

let test_duplicate_instance_in_topology () =
  expect_error ~substr:"duplicate instance"
    {|
    passive component C { }
    instance c: C base id 0x100
    topology T {
      instance c
      instance c
    }
  |}

let test_duplicate_topology_import () =
  expect_error ~substr:"duplicate import"
    {|
    topology A { }
    topology B {
      import A
      import A
    }
  |}

let test_undefined_topology_import () =
  expect_error ~substr:"undefined"
    {|
    topology B {
      import Nonexistent
    }
  |}

(* ── Special ports and pattern sources (checked against fpp-check) ───── *)

let test_special_port_connection () =
  expect_no_errors
    {|
    module Fw {
      port DpGet
      port DpSend
      port Time
    }
    passive component Producer {
      product get port productGetOut
      product send port productSendOut
      time get port timeGetOut
      product record R: U32
      product container K
    }
    passive component Manager {
      sync input port productGetIn: Fw.DpGet
      sync input port productSendIn: Fw.DpSend
    }
    instance p: Producer base id 0x100
    instance m: Manager base id 0x200
    topology T {
      instance p
      instance m
      connections Dp {
        p.productGetOut -> m.productGetIn
        p.productSendOut -> m.productSendIn
      }
    }
  |}

let test_command_source_direction () =
  expect_no_errors
    {|
    module Fw {
      port Cmd
      port CmdReg
      port CmdResponse
    }
    passive component Dispatcher {
      output port cmdOut: Fw.Cmd
      sync input port regIn: Fw.CmdReg
      sync input port respIn: Fw.CmdResponse
      output port seqRespOut: Fw.CmdResponse
    }
    passive component C {
      command recv port cmdIn
      command reg port cmdRegOut
      command resp port cmdResponseOut
      sync command DO_IT
    }
    instance d: Dispatcher base id 0x100
    instance c: C base id 0x200
    topology T {
      instance d
      instance c
      command connections instance d
    }
  |}

let test_event_source_needs_input () =
  expect_error ~substr:"no Fw.Log input port"
    {|
    module Fw {
      port Log
      port LogText
      port Time
    }
    passive component S { output port logOut: Fw.Log }
    passive component C {
      event port eventOut
      text event port textEventOut
      time get port timeGetOut
      event E severity activity low format "x"
    }
    instance s: S base id 0x100
    instance c: C base id 0x200
    topology T {
      instance s
      instance c
      event connections instance s
    }
  |}

(* The inputs of a pattern source are connected by the pattern. *)
let test_pattern_inputs_connected () =
  expect_no_warnings
    {|
    module Fw {
      port Time
    }
    module Svc {
      port Ping
    }
    passive component Clock {
      sync input port timeGetPort: Fw.Time
    }
    passive component Health {
      sync input port pingIn: Svc.Ping
      output port pingOut: Svc.Ping
    }
    passive component C {
      time get port timeGetOut
      sync input port pingIn: Svc.Ping
      output port pingOut: Svc.Ping
    }
    instance clock: Clock base id 0x100
    instance monitor: Health base id 0x200
    instance c: C base id 0x300
    topology T {
      instance clock
      instance monitor
      instance c
      time connections instance clock
      health connections instance monitor
    }
  |}

let test_command_source_inputs_connected () =
  expect_no_warnings
    {|
    module Fw {
      port Cmd
      port CmdReg
      port CmdResponse
    }
    passive component Dispatcher {
      output port cmdOut: Fw.Cmd
      sync input port regIn: Fw.CmdReg
      sync input port respIn: Fw.CmdResponse
      output port seqRespOut: Fw.CmdResponse
    }
    passive component C {
      command recv port cmdIn
      command reg port cmdRegOut
      command resp port cmdResponseOut
      sync command DO_IT
    }
    instance d: Dispatcher base id 0x100
    instance c: C base id 0x200
    topology T {
      instance d
      instance c
      command connections instance d
    }
  |}

(* ── Expansion ────────────────────────────────────────────────────── *)

let component =
  {|
  port P
  passive component C {
    sync input port p: P
    output port q: P
  }
|}

let test_instance_full_names () =
  expect_no_errors
    (component
   ^ {|
    module A { instance c: C base id 0x100 }
    module B { instance c: C base id 0x200 }
    topology T {
      instance A.c
      instance B.c
      connections X { A.c.q -> B.c.p }
    }
  |}
    )

let subtopology =
  component
  ^ {|
  module S {
    instance a: C base id 0x100
    topology Sub {
      instance a
      port out = a.q
    }
  }
  instance b: C base id 0x200
  topology T {
    instance S.Sub
    instance b
    connections X { S.Sub.out -> b.p }
  }
|}

let test_topology_instance () = expect_no_errors subtopology

let test_flatten_topology_instance () =
  let conns =
    List.assoc "T" (Fpp.flatten (parse subtopology))
    |> List.map (fun (c : Fpp.connection) ->
        Fmt.str "%s %s.%s -> %s.%s" c.graph c.from.instance c.from.port
          c.to_.instance c.to_.port)
  in
  Alcotest.(check (list string)) "connections" [ "X S.a.q -> b.p" ] conns

let suite =
  ( "check_topo",
    [
      Alcotest.test_case "passive_instance" `Quick test_passive_instance;
      Alcotest.test_case "topology_with_instance" `Quick
        test_topology_with_instance;
      Alcotest.test_case "undefined_component" `Quick test_undefined_component;
      Alcotest.test_case "passive_cannot_have_cpu" `Quick
        test_passive_cannot_have_cpu;
      Alcotest.test_case "passive_cannot_have_queue_size" `Quick
        test_passive_no_queue_size;
      Alcotest.test_case "passive_cannot_have_stack_size" `Quick
        test_passive_no_stack_size;
      Alcotest.test_case "passive_cannot_have_priority" `Quick
        test_passive_cannot_have_priority;
      Alcotest.test_case "negative_base_id" `Quick test_negative_base_id;
      Alcotest.test_case "duplicate_instance_in_topology" `Quick
        test_duplicate_instance_in_topology;
      Alcotest.test_case "duplicate_topology_import" `Quick
        test_duplicate_topology_import;
      Alcotest.test_case "undefined_topology_import" `Quick
        test_undefined_topology_import;
      Alcotest.test_case "special_port_connection" `Quick
        test_special_port_connection;
      Alcotest.test_case "command_source_direction" `Quick
        test_command_source_direction;
      Alcotest.test_case "event_source_needs_input" `Quick
        test_event_source_needs_input;
      Alcotest.test_case "pattern_inputs_connected" `Quick
        test_pattern_inputs_connected;
      Alcotest.test_case "command_source_inputs_connected" `Quick
        test_command_source_inputs_connected;
      Alcotest.test_case "instance_full_names" `Quick test_instance_full_names;
      Alcotest.test_case "topology_instance" `Quick test_topology_instance;
      Alcotest.test_case "flatten_topology_instance" `Quick
        test_flatten_topology_instance;
    ] )
