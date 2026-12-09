(** Tests for {!Check_topo}: component instance and topology validation.

    Exercises instance property checks, base ID validation, topology member
    references, and duplicate detection through the public {!Fpp.Check} API.
    Derived from upstream [component_instance_def/] and [top_import/] tests. *)

open Test_helpers

(* {1 Instance pass cases} *)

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

(* {1 Instance property requirements} *)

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

let test_active_requires_queue_size () =
  expect_error ~substr:"active component instance 'c' requires queue size"
    {|
    port P
    active component C { async input port p: P }
    instance c: C base id 0x100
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

(* {1 Base ID validation} *)

let test_negative_base_id () =
  expect_error ~substr:"invalid integer value -1: value may not be negative"
    {|
    passive component C { }
    instance c: C base id -1
  |}

(* The ID range of an instance ends at its largest identifier, whatever its
   kind, not at its number of identifiers. *)
let test_id_range_largest_id () =
  let instances base =
    Fmt.str
      {|
    %s
    passive component C {
      command recv port cmdIn
      command reg port cmdRegOut
      command resp port cmdResponseOut
      sync command A opcode 0x10
    }
    instance c1: C base id 0x100
    instance c2: C base id %d
  |}
      framework base
  in
  expect_error ~substr:"conflicts with 'c1'" (instances 0x110);
  expect_no_errors (instances 0x111)

(* As fpp-check, the identifiers of every instance of the model are checked,
   in a module too. *)
let test_id_conflicts_in_module () =
  Alcotest.(check (list string))
    "errors"
    [
      "10:12: component instance 'c2' base ID 0x110 conflicts with 'c1' (at \
       <string>:9:12)";
    ]
    (Fmt.kstr error_lines
       {|%s
passive component C {
  command recv port cmdIn
  command reg port cmdRegOut
  command resp port cmdResponseOut
  sync command A opcode 0x10
}
module M {
  instance c1: C base id 0x100
  instance c2: C base id 0x110
}|}
       framework)

(* {1 Topology duplicate detection} *)

(* As fpp-check, an instance or a topology that a topology names twice, with
   [instance] or [import], is one error, at the second, that names it by its
   unqualified name. *)
let test_duplicate_topology_members () =
  let check name ~dup members =
    let src =
      Fmt.str
        {|passive component C { }
module M {
  instance a: C base id 0x100
}
topology A { instance M.a }
topology B {
  %s
  %s
}
|}
        (fst members) (snd members)
    in
    Alcotest.(check (list string))
      name
      [
        Fmt.str
          "8:3: duplicate instance '%s' in topology (first at <string>:7:3)" dup;
      ]
      (error_lines src)
  in
  check "instances" ~dup:"a" ("instance M.a", "instance M.a");
  check "topologies" ~dup:"A" ("instance A", "instance A");
  check "imports" ~dup:"A" ("import A", "import A");
  check "import and instance" ~dup:"A" ("import A", "instance A")

let test_undefined_topology_import () =
  expect_error ~substr:"undefined"
    {|
    topology B {
      import Nonexistent
    }
  |}

(* {1 Special ports and pattern sources (checked against fpp-check)} *)

let test_special_port_connection () =
  expect_no_errors
    (framework
   ^ {|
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
    )

let test_command_source_direction () =
  expect_no_errors
    (framework
   ^ {|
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
    )

let test_event_source_needs_input () =
  expect_error ~substr:"instance s has no event input port"
    (framework
   ^ {|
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
    )

(* The errors of the topology [members] over [defs], at their positions. *)
let pattern_errors defs members =
  error_lines (defs ^ "topology T {\n" ^ String.concat "\n" members ^ "\n}\n")

(* A port is serial by its specifier, not by the name of its type: a port
   type may be named [$serial]. fpp-check reports these ports as two types
   that do not match. *)
let test_port_type_named_serial () =
  Alcotest.(check (list string))
    "errors"
    [ "10:19: port type mismatch: 'a.o' has type serial but 'b.i' has type Q" ]
    (error_lines
       {|port $serial(x: U32) -> U32
port Q(x: U32) -> U32
passive component A { output port o: $serial }
passive component B { sync input port i: Q }
instance a: A base id 0x100
instance b: B base id 0x200
topology T {
  instance a
  instance b
  connections C { a.o -> b.i }
}
|})

let ping =
  {|module Svc {
  port Ping
}
passive component Health {
  sync input port pingIn: Svc.Ping
  output port pingOut: Svc.Ping
}
passive component In {
  sync input port pingIn: Svc.Ping
}
passive component Twice {
  sync input port pingIn: Svc.Ping
  sync input port pingIn2: Svc.Ping
  output port pingOut: Svc.Ping
}
instance h: Health base id 0x100
instance i: In base id 0x200
instance t: Twice base id 0x300
|}

(* As fpp-check, a health source and each health target have one ping input and
   one ping output. Implicit targets are the instances that have them. *)
let test_health_pattern_ports () =
  let check name expected members =
    Alcotest.(check (list string)) name expected (pattern_errors ping members)
  in
  check "source without output"
    [ "22:29: instance i has no ping output port" ]
    [ "instance h"; "instance i"; "health connections instance i" ];
  check "target without output"
    [ "22:33: instance i has no ping output port" ]
    [ "instance h"; "instance i"; "health connections instance h { i }" ];
  check "two inputs"
    [
      "22:29: ambiguous pattern: instance t has ping input ports pingIn, \
       pingIn2";
    ]
    [ "instance h"; "instance t"; "health connections instance t" ];
  check "implicit targets" []
    [
      "instance h"; "instance i"; "instance t"; "health connections instance h";
    ]

let dispatcher ~out =
  Fmt.str
    {|%s
passive component Dispatcher {
  sync input port regIn: Fw.CmdReg
  sync input port respIn: Fw.CmdResponse
  %s
}
passive component R {
  command recv port cmdIn
}
passive component C {
  command recv port cmdIn
  command reg port cmdRegOut
  command resp port cmdResponseOut
}
instance d: Dispatcher base id 0x100
instance r: R base id 0x200
instance c: C base id 0x300
|}
    framework out

(* As fpp-check, the error of a command pattern is the first port it lacks: of
   the source, then of each target in turn. *)
let test_command_pattern_ports () =
  let check name ~out expected members =
    Alcotest.(check (list string))
      name expected
      (pattern_errors (dispatcher ~out) members)
  in
  check "source" ~out:""
    [ "21:30: instance d has no command send output port" ]
    [ "instance d"; "instance c"; "command connections instance d" ];
  check "target" ~out:"output port cmdOut: Fw.Cmd"
    [ "21:34: instance r has no command reg port" ]
    [ "instance d"; "instance r"; "command connections instance d { r }" ]

(* As fpp-check, an implicit target of a command pattern has its three ports, or
   the pattern does not connect it. *)
let test_command_pattern_targets () =
  let src =
    dispatcher ~out:"output port cmdOut: Fw.Cmd"
    ^ "topology T {\n\
       instance d\n\
       instance r\n\
       instance c\n\
       command connections instance d\n\
       }\n"
  in
  let conns =
    List.assoc "T" (Fpp.flatten (parse src))
    |> List.map (fun (c : Fpp.connection) ->
        Fmt.str "%s %s.%s -> %s.%s" c.graph c.from.instance c.from.port
          c.to_.instance c.to_.port)
  in
  Alcotest.(check (list string))
    "connections"
    [
      "Command d.cmdOut -> c.cmdIn";
      "CommandRegistration c.cmdRegOut -> d.regIn";
      "CommandResponse c.cmdResponseOut -> d.respIn";
    ]
    conns

(* The warnings of [src] about its unconnected ports, with the other analyses
   off. *)
let unconnected_warnings src =
  diags_with_config
    ~warning_spec:[ Disable_all; Enable Unconnected ]
    ~error_spec:[] src
  |> with_severity `Warning
  |> List.map (fun (d : Fpp.Check.diagnostic) -> d.msg)

(* The inputs of a pattern source are connected by the pattern. *)
let test_pattern_inputs_connected () =
  Alcotest.(check (list string)) "no unconnected port" []
  @@ unconnected_warnings
       (framework
      ^ {|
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
       )

let test_command_source_inputs_connected () =
  Alcotest.(check (list string))
    "only the output port is not connected"
    [ "port 'd.seqRespOut' is not connected" ]
  @@ unconnected_warnings
       (framework
      ^ {|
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
       )

(* {1 Expansion} *)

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

(* A topology implements an interface when each port of the interface is a
   port of the topology, of the same kind, type and size. *)
let test_implements () =
  let src ?(implements = "I") ?(ports = "port r = c.q") iface =
    component
    ^ Fmt.str
        {|
        constant N = 1
        interface I { %s }
        instance c: C base id 0x100
        topology Sub { instance c
          port s = c.q }
        topology A implements %s { instance Sub
          %s }
        |}
        iface implements ports
  in
  expect_no_errors (src "output port r: P");
  expect_no_errors (src "output port r: [N] P");
  expect_no_errors (src ~ports:"port r = Sub.s" "output port r: P");
  expect_no_errors (src ~implements:"I, I" "");
  List.iter
    (fun (substr, implements, iface) ->
      expect_error ~substr (src ~implements iface))
    [
      ("port 'r' does not match", "I", "output port r: [2] P");
      ("port 'r' does not match", "I", "sync input port r: P");
      ("port 'r' does not match", "I", "output port r: serial");
      ("port 'x' is missing", "I", "output port r: P\n output port x: P");
      ("undefined interface 'J'", "J", "");
      ("undefined interface 'P'", "I, P", "");
    ]

(* An instance argument of a template implements the interface of its
   parameter with the same comparison of ports, sizes evaluated. *)
let test_template_instance_args () =
  let src ~n ~arg =
    Fmt.str
      {|
      port P
      constant N = %d
      interface I { output port pOut: [N] P }
      passive component C { output port pOut: [2] P }
      instance c: C base id 0x100
      topology Sub { instance c
        port pOut = c.pOut }
      module template T(instance i: I) { constant k = 0 }
      expand T(instance %s)
      |}
      n arg
  in
  expect_no_errors (src ~n:2 ~arg:"c");
  expect_no_errors (src ~n:2 ~arg:"Sub");
  expect_error ~substr:"port 'pOut' does not match" (src ~n:3 ~arg:"c");
  expect_error ~substr:"port 'pOut' does not match" (src ~n:3 ~arg:"Sub")

(* A model has at most one system, in any module. *)
let test_one_system () =
  let src systems = "deployment topology T {}\n" ^ systems in
  expect_no_errors (src "system S: T");
  expect_no_errors (src "module M { system S: T }");
  List.iter
    (fun systems ->
      expect_error ~substr:"duplicate system definition 'S2'" (src systems))
    [
      "system S1: T\nsystem S2: T";
      "system S1: T\nmodule M { system S2: T }";
      "module M { system S1: T }\nmodule M { system S2: T }";
    ]

let test_flatten_topology_instance () =
  let conns =
    List.assoc "T" (Fpp.flatten (parse subtopology))
    |> List.map (fun (c : Fpp.connection) ->
        Fmt.str "%s %s.%s -> %s.%s" c.graph c.from.instance c.from.port
          c.to_.instance c.to_.port)
  in
  Alcotest.(check (list string)) "connections" [ "X S.a.q -> b.p" ] conns

(* The instance of a topology port is a member of the topology, even when no
   other topology uses the port. *)
let test_port_instance_not_member () =
  expect_error ~substr:"instance 'b' not in topology"
    {|
    port P
    passive component C { sync input port p: P }
    instance a: C base id 0x100
    instance b: C base id 0x200
    topology T {
      instance a
      port q = b.p
    }
  |}

(* An internal port is not a port instance, so no topology port names it. *)
let test_port_internal () =
  expect_error ~substr:"topology port 'q' cannot point to internal port"
    {|
    active component C { internal port i }
    instance a: C base id 0x100 queue size 10
    topology T {
      instance a
      port q = a.i
    }
  |}

(* An undefined instance in a topology is reported once, as undefined. *)
let undefined_once members () =
  let src =
    Fmt.str
      {|
    port P
    passive component C {
      sync input port pIn: P
      output port pOut: P
    }
    instance a: C base id 0x100
    topology T {
      instance a
      %s
    }
  |}
      members
  in
  let about_u =
    List.filter
      (fun (d : Fpp.Check.diagnostic) -> msg_contains ~substr:"'u'" d.msg)
      (errors src)
  in
  Alcotest.(check (list string))
    "errors about u"
    [ "undefined component instance 'u'" ]
    (List.map (fun (d : Fpp.Check.diagnostic) -> d.msg) about_u)

(* An undefined instance in a telemetry packet set is reported once, as
   undefined. *)
let undefined_in_packets ~channel ~omit () =
  let src =
    Fmt.str
      {|
    %s
    passive component C {
      telemetry port tlmOut
      time get port timeGetOut
      telemetry T: U32
    }
    instance a: C base id 0x100
    deployment topology T {
      instance a
      telemetry packets P {
        packet K group 0 {
          a.T
          %s
        }
      } omit {
        %s
      }
    }
  |}
      framework channel omit
  in
  let about_u =
    List.filter
      (fun (d : Fpp.Check.diagnostic) -> msg_contains ~substr:"'u'" d.msg)
      (errors src)
  in
  Alcotest.(check (list string))
    "errors about u"
    [ "undefined component instance 'u'" ]
    (List.map (fun (d : Fpp.Check.diagnostic) -> d.msg) about_u)

(* {1 Port numbering (expected numbers from fpp-to-layout)} *)

let numbered src =
  List.concat_map
    (fun (topo, conns) ->
      List.map
        (fun (c : Fpp.connection) ->
          let e (x : Fpp.endpoint) =
            Fmt.str "%s.%s[%s]" x.instance x.port
              (match x.index with Some n -> string_of_int n | None -> "?")
          in
          Fmt.str "%s %s %s -> %s" topo c.graph (e c.from) (e c.to_))
        conns)
    (Fpp.flatten (parse src))
  |> List.sort String.compare

let check_numbered src expected =
  Alcotest.(check (list string))
    "numbered connections"
    (List.sort String.compare expected)
    (numbered src)

let test_numbering_general () =
  check_numbered
    {|
    port P
    passive component Src {
      output port p: [3] P
    }
    passive component Dst {
      sync input port p: P
    }
    instance a: Src base id 0x100
    instance b: Dst base id 0x200
    instance c: Dst base id 0x300
    topology T {
      instance a
      instance b
      instance c
      connections G {
        a.p -> c.p
        a.p -> b.p
      }
    }
  |}
    [ "T G a.p[0] -> b.p[0]"; "T G a.p[1] -> c.p[0]" ]

let test_numbering_import () =
  check_numbered
    {|
    port P
    passive component Src {
      output port p1: [2] P
      output port p2: P
      output port p3: P
    }
    passive component Dst {
      sync input port p: [2] P
    }
    passive component Other {
      output port p: P
    }
    instance a: Src base id 0x100
    instance b: Other base id 0x200
    instance c: Dst base id 0x300
    instance d: Dst base id 0x400
    instance e: Dst base id 0x500
    instance f: Dst base id 0x600
    topology A {
      instance a
      instance b
      instance c
      connections C1 {
        a.p1 -> c.p
      }
      connections C2 {
        b.p -> c.p
      }
    }
    topology B {
      import A
      instance d
      instance e
      instance f
      connections C1 {
        a.p1 -> d.p
      }
      connections C2 {
        a.p2 -> e.p
      }
      connections C3 {
        a.p3 -> f.p
      }
    }
  |}
    [
      "A C1 a.p1[0] -> c.p[0]";
      "A C2 b.p[0] -> c.p[0]";
      "B C1 a.p1[0] -> c.p[0]";
      "B C1 a.p1[1] -> d.p[0]";
      "B C2 a.p2[0] -> e.p[0]";
      "B C2 b.p[0] -> c.p[0]";
      "B C3 a.p3[0] -> f.p[0]";
    ]

(* A fact of an imported topology is reported there, once: fpp-check resolves a
   topology after those that it imports, so it checks the port numbers of T
   only once those of A pass. *)
let test_imported_errors () =
  Alcotest.(check (list string))
    "errors"
    [
      "10:40: duplicate output connection on a.out[0] (previous occurrence at \
       <string>:10:19)";
    ]
    (error_lines
       {|port P
passive component C {
  output port out: [2] P
  sync input port in: [2] P
}
instance a: C base id 0x100
instance b: C base id 0x200
topology A {
  instance a; instance b
  connections G { a.out[0] -> b.in[0], a.out[0] -> b.in[1] }
}
topology T {
  import A
  connections H { a.out[1] -> b.in[0], a.out[1] -> b.in[1] }
}
|})

(* A topology imports the connections of each topology that it contains, at
   any depth, once: those of its direct graphs and those that its own patterns
   make among its own instances, as fpp-check resolves them. The instances of
   the importing topology are no targets of the imported patterns: fpp-check
   -u reports b.eventOut unconnected in T. *)
let test_imported_connections () =
  let events =
    framework
    ^ {|
    passive component Events {
      sync input port eventIn: Fw.Log
    }
    passive component C {
      time get port timeGetOut
      event port eventOut
    }
    instance events: Events base id 0x100
    instance a: C base id 0x200
    instance b: C base id 0x300
    topology A {
      instance events
      instance a
      event connections instance events
    }
    topology T {
      import A
      instance b
    }
  |}
  in
  check_numbered events
    [
      "A Events a.eventOut[0] -> events.eventIn[0]";
      "T Events a.eventOut[0] -> events.eventIn[0]";
    ];
  Alcotest.(check (list (pair string (list string))))
    "unconnected"
    [
      ("A", [ "a.timeGetOut" ]);
      ("T", [ "a.timeGetOut"; "b.eventOut"; "b.timeGetOut" ]);
    ]
    (Fpp.Check.unconnected (parse events));
  let diamond =
    {|
    port P
    passive component C {
      output port out: P
      sync input port in: P
    }
    instance c1: C base id 0x100
    instance c2: C base id 0x200
    topology C { instance c1; instance c2; connections G { c1.out -> c2.in } }
    topology A { import C }
    topology B { import C }
    topology T { import A; import B }
  |}
  in
  expect_no_errors diamond;
  check_numbered diamond
    [
      "A G c1.out[0] -> c2.in[0]";
      "B G c1.out[0] -> c2.in[0]";
      "C G c1.out[0] -> c2.in[0]";
      "T G c1.out[0] -> c2.in[0]";
    ]

let test_numbering_matched () =
  check_numbered
    {|
    module Svc {
      port Ping
    }
    enum Slot : U8 {
      FIRST
      SECOND
    }
    passive component Health {
      output port pingOut: [3] Svc.Ping
      sync input port pingIn: [3] Svc.Ping
      match pingOut with pingIn
    }
    passive component C {
      sync input port pingIn: Svc.Ping
      output port pingOut: Svc.Ping
    }
    instance monitor: Health base id 0x100
    instance t1: C base id 0x200
    instance t2: C base id 0x300
    instance t3: C base id 0x400
    topology T {
      instance monitor
      instance t1
      instance t2
      instance t3
      connections Ping {
        monitor.pingOut[2] -> t2.pingIn
        t2.pingOut -> monitor.pingIn
        t3.pingOut -> monitor.pingIn[Slot.SECOND]
        monitor.pingOut -> t3.pingIn
        monitor.pingOut -> t1.pingIn
        t1.pingOut -> monitor.pingIn
      }
    }
  |}
    [
      "T Ping monitor.pingOut[0] -> t1.pingIn[0]";
      "T Ping monitor.pingOut[1] -> t3.pingIn[0]";
      "T Ping monitor.pingOut[2] -> t2.pingIn[0]";
      "T Ping t1.pingOut[0] -> monitor.pingIn[0]";
      "T Ping t2.pingOut[0] -> monitor.pingIn[2]";
      "T Ping t3.pingOut[0] -> monitor.pingIn[1]";
    ]

(* {1 Message queues} *)

let test_queues () =
  let src =
    {|
    port P
    port Cmd
    port CmdReg
    port CmdResponse
    module Cfg {
      constant DEPTH = 2 * 5
      constant HIGH = 3
    }
    interface I {
      async input port i: P priority Cfg.HIGH drop
    }
    queued component Q {
      import I
      async input port a: [Cfg.HIGH] P hook
      sync input port s: P
      command recv port cmdIn
      command reg port cmdRegOut
      command resp port cmdResponseOut
      async command GO block
      sync command NOW
      internal port tick priority 1
    }
    passive component Pass {
      sync input port s: P
    }
    module M {
      constant D = 4
      instance q: Q base id 0x100 queue size Cfg.DEPTH
      instance r: Q base id 0x200 queue size D
      instance p: Pass base id 0x300
      topology Sub {
        instance r
        instance p
      }
    }
    topology T {
      import M.Sub
      instance M.q
    }
  |}
  in
  let input (i : Fpp.async_input) =
    let o f = function Some n -> f n | None -> "-" in
    Fmt.str "%s:%s:%s:%s:%s"
      (match i.kind with
      | Port -> "port"
      | Command -> "command"
      | Internal -> "internal"
      | State_machine -> "sm")
      i.name (o Fun.id i.port) (o string_of_int i.size)
      (match i.queue_full with
      | Assert -> "assert"
      | Block -> "block"
      | Drop -> "drop"
      | Hook -> "hook")
    ^ Option.fold ~none:"" ~some:(fun p -> ":" ^ string_of_int p) i.priority
  in
  let got =
    List.concat_map
      (fun (topo, qs) ->
        List.map
          (fun (q : Fpp.queue) ->
            Fmt.str "%s %s %s %s %s" topo q.instance q.component
              (match q.queue_size with
              | Some n -> string_of_int n
              | None -> "-")
              (String.concat " " (List.map input q.inputs)))
          qs)
      (Fpp.queues (parse src))
  in
  let inputs =
    "port:i:i:1:drop:3 port:a:a:3:hook command:GO:cmdIn:1:block \
     internal:tick:-:1:assert:1"
  in
  Alcotest.(check (list string))
    "queues"
    [ "M.Sub M.r Q 4 " ^ inputs; "T M.r Q 4 " ^ inputs; "T M.q Q 10 " ^ inputs ]
    got;
  (* fpp-check: invalid integer value -1: value may not be negative. *)
  Alcotest.(check (list (option int)))
    "invalid queue size" [ None ]
    (List.map
       (fun (q : Fpp.queue) -> q.queue_size)
       (List.assoc "T"
          (Fpp.queues
             (parse
                {|
    port P
    queued component Q { async input port a: P }
    instance q: Q base id 0x100 queue size -1
    topology T { instance q }
  |}))))

(* The synchronous port cycles that [src] warns of, each at its line and
   column. *)
let sync_cycles src =
  List.filter (msg_contains ~substr:"cycle") (List.map line (warnings src))

(* The synchronous port cycles of the instances that a topology declares, at
   the declaration of the first: connections to other instances are errors,
   as in fpp-check, and take no part. *)
let test_sync_cycles () =
  let cycles declared =
    Fmt.kstr sync_cycles
      {|port P
passive component C {
  sync input port i: P
  output port o: P
}
instance a: C base id 0x100
instance b: C base id 0x200
instance c: C base id 0x300
topology T {
  %s
  connections X {
    a.o -> b.i
    b.o -> c.i
    c.o -> b.i
  }
}
|}
      declared
  in
  Alcotest.(check (list string))
    "declared"
    [ "11:12: synchronous port cycle: b -> c -> b" ]
    (cycles "instance a\n  instance b\n  instance c");
  Alcotest.(check (list string)) "undeclared" [] (cycles "instance a")

(* The cycles are searched from the instances in the order the topology
   declares them, as the other cycles of a model are, and each is reported. *)
let test_sync_cycle_order () =
  Alcotest.(check (list string))
    "cycles"
    [
      "10:12: synchronous port cycle: p -> q -> p";
      "10:12: synchronous port cycle: p -> r -> p";
    ]
    (sync_cycles
       {|port P
passive component C {
  sync input port i: P
  output port o: [2] P
}
instance p: C base id 0x100
instance q: C base id 0x200
instance r: C base id 0x300
topology T {
  instance p
  instance q
  instance r
  connections X {
    p.o[0] -> q.i
    p.o[1] -> r.i
    q.o -> p.i
    r.o -> p.i
  }
}
|})

(* The connections that a pattern makes are connections of the topology, and
   can close a synchronous cycle, as those of an imported topology and those
   through the ports of a topology do. *)
let test_sync_cycle_connections () =
  let c =
    {|port P
passive component C {
  sync input port i: P
  output port o: P
}
instance a: C base id 0x100
instance b: C base id 0x200
|}
  in
  Alcotest.(check (list string))
    "pattern"
    [ "14:12: synchronous port cycle: timer -> c -> timer" ]
    (sync_cycles
       (framework
      ^ {|
port P
passive component Timer {
  sync input port timeGetIn: Fw.Time
  output port out: P
}
passive component C {
  sync input port inp: P
  time get port timeGetOut
}
instance timer: Timer base id 0x100
instance c: C base id 0x200
topology T {
  instance timer
  instance c
  time connections instance timer
  connections G { timer.out -> c.inp }
}
|}
       ));
  Alcotest.(check (list string))
    "import"
    [ "9:12: synchronous port cycle: a -> b -> a" ]
    (sync_cycles
       (c
      ^ {|topology Sub {
  instance a
  instance b
  connections X { a.o -> b.i }
}
topology T {
  import Sub
  connections Y { b.o -> a.i }
}
|}
       ));
  Alcotest.(check (list string))
    "topology ports"
    [ "9:12: synchronous port cycle: a -> b -> a" ]
    (sync_cycles
       (c
      ^ {|topology Sub {
  instance a
  port pi = a.i
  port po = a.o
}
topology T {
  instance Sub
  instance b
  connections Y {
    b.o -> Sub.pi
    Sub.po -> b.i
  }
}
|}
       ));
  Alcotest.(check (list string))
    "cycles of the parts"
    [
      "14:12: synchronous port cycle: a -> hub -> a";
      "19:12: synchronous port cycle: b -> hub -> b";
    ]
    (sync_cycles
       {|port P
passive component C {
  sync input port i: P
  output port o: P
}
passive component Hub {
  sync input port i: [2] P
  output port o: [2] P
}
instance a: C base id 0x100
instance b: C base id 0x200
instance hub: Hub base id 0x300
topology A {
  instance a
  instance hub
  connections X { a.o -> hub.i[0], hub.o[0] -> a.i }
}
topology B {
  instance b
  instance hub
  connections X { b.o -> hub.i[1], hub.o[1] -> b.i }
}
topology T {
  import A
  import B
}
|})

(* As fpp-check, a value where an integer is expected stands for its integer
   part: a port size of 2.5 is 2, a queue size of 10.5 is 10. *)
let float_sizes =
  {|constant N = 2.5
constant Q = 10.5
port P
active component C {
  async input port i: P
  output port o: [N] P
}
instance a: C base id 0x100 queue size Q
instance b: C base id 0x200 queue size Q
instance c: C base id 0x300 queue size Q
instance d: C base id 0x400 queue size Q
topology T {
  instance a
  instance b
  instance c
  instance d
  connections X {
    a.o -> b.i
    a.o -> c.i
    a.o -> d.i
  }
}
|}

let test_float_sizes () =
  Alcotest.(check (list string))
    "errors"
    [
      "6:3: too many connections on output port a.o (3 connections, port size \
       2)";
    ]
    (error_lines float_sizes);
  Alcotest.(check (list (option int)))
    "queue sizes"
    [ Some 10; Some 10; Some 10; Some 10 ]
    (List.map
       (fun (q : Fpp.queue) -> q.queue_size)
       (List.assoc "T" (Fpp.queues (parse float_sizes))))

(* A value that fpp-check reads as an integer is evaluated, constants and
   floating-point values included: a float is truncated toward zero into the
   32-bit range, as a Java cast converts it. A port number, an init phase and a
   packet group are 32-bit integers, and an init phase may be negative. Each
   case is fpp-check's verdict. *)
let test_integer_values () =
  let ports =
    {|
    port P
    passive component C {
      output port out: [2] P
      sync input port in: [2] P
    }
  |}
  in
  let instance ?(init = "") base =
    Fmt.str "%s\ninstance a: C base id %s %s" ports base
      (if init = "" then "" else "{ " ^ init ^ " }")
  in
  let connections cs =
    Fmt.str
      {|%s
    instance a: C base id 0x100
    instance b: C base id 0x200
    topology T {
      instance a
      instance b
      connections G { %s }
    }
  |}
      ports cs
  in
  let packets ps =
    Fmt.str "deployment topology T { telemetry packets P { %s } }" ps
  in
  expect_no_errors (instance "1.5");
  expect_error ~substr:"invalid integer value -1: value may not be negative"
    (instance "-1.5");
  expect_error
    ~substr:"invalid integer value -2147483648: value may not be negative"
    (instance "-1e10");
  expect_no_errors (instance "0x100000000");
  expect_no_errors (connections "a.out[1.5] -> b.in[0]");
  expect_no_errors (connections "a.out[-0.5] -> b.in[0]");
  expect_error ~substr:"invalid integer value -1: value may not be negative"
    (connections "a.out[-1.5] -> b.in[0]");
  expect_error ~substr:"port index 2 on 'a.out'"
    (connections "a.out[2.5] -> b.in[0]");
  expect_error ~substr:"port index 2147483647 on 'a.out'"
    (connections "a.out[1e10] -> b.in[0]");
  expect_error ~substr:"invalid integer value 4294967296: value out of range"
    (connections "a.out[0x100000000] -> b.in[0]");
  expect_error ~substr:"duplicate output connection on a.out[1]"
    (connections "a.out[1] -> b.in[0]\n a.out[1.5] -> b.in[1]");
  expect_no_errors (instance ~init:{|phase -1 "a"|} "0x100");
  expect_error ~substr:"duplicate init phase 1"
    (instance ~init:{|phase 1 "a"
 phase 1.5 "b"|} "0x100");
  expect_error ~substr:"duplicate init phase 2147483647"
    (instance ~init:{|phase 1e10 "a"
 phase 0x7FFFFFFF "b"|} "0x100");
  expect_error ~substr:"invalid integer value 4294967296: value out of range"
    (instance ~init:{|phase 0x100000000 "a"|} "0x100");
  expect_no_errors (packets "packet P1 group 1e10 { }");
  expect_error ~substr:"invalid integer value -1: value may not be negative"
    (packets "packet P1 group -1.5 { }");
  expect_error ~substr:"invalid integer value 2147483648: value out of range"
    (packets "packet P1 group 0x80000000 { }");
  expect_error ~substr:"invalid integer value -4294967296: value out of range"
    (packets "packet P1 group -0x100000000 { }");
  expect_no_errors (packets "packet P1 id 0x100000000 group 0 { }");
  expect_error ~substr:"invalid integer value -1: value may not be negative"
    (packets "packet P1 id -1.5 group 0 { }");
  expect_error ~substr:"duplicate packet ID 1"
    (packets "packet P1 id 1 group 0 { }\n packet P2 id 1.5 group 0 { }")

(* A packet ID with an error has no value, and nor has the implied ID of the
   packet after it, as the identifiers of a component: fpp-check reports the
   negative ID alone. *)
let test_packet_id_after_error () =
  Alcotest.(check (list string))
    "errors"
    [ "4:17: invalid integer value -1: value may not be negative" ]
    (error_lines
       {|deployment topology T {
  telemetry packets P {
    packet A id 0 group 0 { }
    packet B id -1 group 0 { }
    packet C group 0 { }
    packet D id 1 group 0 { }
  }
}
|})

(* An unmatched connection goes from or to a matched port, at either end. *)
let test_unmatched_either_end () =
  let src connections =
    Fmt.str
      {|
      port P
      passive component CMatch {
        sync input port pIn: [2] P
        output port pOut: [2] P
        match pIn with pOut
      }
      passive component C {
        sync input port pIn: P
        output port pOut: P
      }
      instance cm: CMatch base id 0x100
      instance c: C base id 0x200
      topology Top {
        instance cm
        instance c
        connections P { %s }
      }
      |}
      connections
  in
  expect_no_errors
    (src "unmatched cm.pOut[1] -> c.pIn\n unmatched c.pOut -> cm.pIn[1]");
  expect_error ~substr:"'unmatched'" (src "unmatched c.pOut -> c.pIn")

(* A repeat is an error at each later one, which names the first with the word
   of fpp-check. *)
let test_duplicates () =
  Alcotest.(check (list string))
    "errors"
    [
      "3:3: too many connections on output port a.out (3 connections, port \
       size 2)";
      "8:3: duplicate init phase 1 (previous occurrence at <string>:7:3)";
      "9:3: duplicate init phase 1 (previous occurrence at <string>:7:3)";
      "17:5: duplicate output connection on a.out[1] (previous occurrence at \
       <string>:16:5)";
      "18:5: duplicate output connection on a.out[1] (previous occurrence at \
       <string>:16:5)";
      "21:3: duplicate telemetry packet set 'S' (previous set at <string>:20:3)";
      "22:3: duplicate telemetry packet set 'S' (previous set at <string>:20:3)";
      "25:5: duplicate packet name 'K' (previous occurrence at <string>:24:5)";
      "26:5: duplicate packet name 'K' (previous occurrence at <string>:24:5)";
      "27:5: duplicate packet ID 1 (previous occurrence at <string>:25:5)";
      "28:5: duplicate packet ID 1 (previous occurrence at <string>:25:5)";
      "29:5: duplicate implicit packet ID 2 (previous occurrence at \
       <string>:26:5)";
      "30:5: duplicate packet ID 2 (previous occurrence at <string>:26:5)";
      "31:5: duplicate packet ID 2 (previous occurrence at <string>:26:5)";
      "35:1: duplicate system definition 'S2': a model has at most one \
       (previous definition at <string>:34:1)";
      "36:1: duplicate system definition 'S3': a model has at most one \
       (previous definition at <string>:34:1)";
    ]
    (error_lines
       {|port P
passive component C {
  output port out: [2] P
  sync input port in: [2] P
}
instance a: C base id 0x100 {
  phase 1 "x"
  phase 1 "y"
  phase 1 "z"
}
instance b: C base id 0x200
deployment topology T {
  instance a
  instance b
  connections G {
    a.out[1] -> b.in[0]
    a.out[1] -> b.in[1]
    a.out[1] -> b.in[0]
  }
  telemetry packets S { }
  telemetry packets S { }
  telemetry packets S { }
  telemetry packets U {
    packet K group 0 { }
    packet K group 0 { }
    packet K group 0 { }
    packet L id 1 group 0 { }
    packet L1 id 1 group 0 { }
    packet L2 group 0 { }
    packet L3 id 2 group 0 { }
    packet L4 id 2 group 0 { }
  }
}
system S1: T
system S2: T
system S3: T
|})

(* The phase of an init specifier is evaluated once: an error in it is
   reported once. *)
let test_init_phase_once () =
  Alcotest.(check (list string))
    "errors"
    [ "3:11: division by zero in constant" ]
    (error_lines
       {|passive component C { }
instance c: C base id 0 {
  phase 1/0 "a"
}
|})

(* As fpp-check, the queue size, stack size, priority and CPU of an instance
   are numbers, and a size is non-negative. *)
let test_instance_attributes () =
  let check attrs want =
    Alcotest.(check (list string))
      attrs want
      (error_lines
         ("port P\n\
           active component C { async input port p: P }\n\
           instance c: C base id 0x100 " ^ attrs))
  in
  check "queue size 10 stack size 0 priority -1 cpu -1" [];
  check "queue size 1/0" [ "3:42: division by zero in constant" ];
  check "queue size 1 stack size 1/0" [ "3:55: division by zero in constant" ];
  check "queue size 1 priority 1/0" [ "3:53: division by zero in constant" ];
  check "queue size 1 cpu 1/0" [ "3:48: division by zero in constant" ];
  check "queue size -1"
    [ "3:40: invalid integer value -1: value may not be negative" ];
  check "queue size 1 stack size -1"
    [ "3:53: invalid integer value -1: value may not be negative" ];
  check "queue size true" [ "3:40: queue size must be a numeric expression" ];
  check "queue size 1 cpu \"a\"" [ "3:46: cpu must be a numeric expression" ]

let suite =
  ( "check_topo",
    [
      Alcotest.test_case "instance_attributes" `Quick test_instance_attributes;
      Alcotest.test_case "init_phase_once" `Quick test_init_phase_once;
      Alcotest.test_case "duplicates" `Quick test_duplicates;
      Alcotest.test_case "passive_instance" `Quick test_passive_instance;
      Alcotest.test_case "port_type_named_serial" `Quick
        test_port_type_named_serial;
      Alcotest.test_case "topology_with_instance" `Quick
        test_topology_with_instance;
      Alcotest.test_case "undefined_component" `Quick test_undefined_component;
      Alcotest.test_case "passive_cannot_have_cpu" `Quick
        test_passive_cannot_have_cpu;
      Alcotest.test_case "active_requires_queue_size" `Quick
        test_active_requires_queue_size;
      Alcotest.test_case "passive_cannot_have_queue_size" `Quick
        test_passive_no_queue_size;
      Alcotest.test_case "passive_cannot_have_stack_size" `Quick
        test_passive_no_stack_size;
      Alcotest.test_case "passive_cannot_have_priority" `Quick
        test_passive_cannot_have_priority;
      Alcotest.test_case "negative_base_id" `Quick test_negative_base_id;
      Alcotest.test_case "id_conflicts_in_module" `Quick
        test_id_conflicts_in_module;
      Alcotest.test_case "id_range_largest_id" `Quick test_id_range_largest_id;
      Alcotest.test_case "duplicate_topology_members" `Quick
        test_duplicate_topology_members;
      Alcotest.test_case "undefined_topology_import" `Quick
        test_undefined_topology_import;
      Alcotest.test_case "special_port_connection" `Quick
        test_special_port_connection;
      Alcotest.test_case "command_source_direction" `Quick
        test_command_source_direction;
      Alcotest.test_case "event_source_needs_input" `Quick
        test_event_source_needs_input;
      Alcotest.test_case "health_pattern_ports" `Quick test_health_pattern_ports;
      Alcotest.test_case "command_pattern_ports" `Quick
        test_command_pattern_ports;
      Alcotest.test_case "command_pattern_targets" `Quick
        test_command_pattern_targets;
      Alcotest.test_case "pattern_inputs_connected" `Quick
        test_pattern_inputs_connected;
      Alcotest.test_case "command_source_inputs_connected" `Quick
        test_command_source_inputs_connected;
      Alcotest.test_case "instance_full_names" `Quick test_instance_full_names;
      Alcotest.test_case "topology_instance" `Quick test_topology_instance;
      Alcotest.test_case "port_instance_not_member" `Quick
        test_port_instance_not_member;
      Alcotest.test_case "port_internal" `Quick test_port_internal;
      Alcotest.test_case "undefined_port_instance" `Quick
        (undefined_once "port q = u.pIn");
      Alcotest.test_case "undefined_connection_instance" `Quick
        (undefined_once "connections X { a.pOut -> u.pIn }");
      Alcotest.test_case "undefined_pattern_source" `Quick
        (undefined_once "time connections instance u");
      Alcotest.test_case "undefined_pattern_target" `Quick
        (undefined_once "command connections instance a { u }");
      Alcotest.test_case "undefined_packet_instance" `Quick
        (undefined_in_packets ~channel:"u.T" ~omit:"");
      Alcotest.test_case "undefined_omitted_instance" `Quick
        (undefined_in_packets ~channel:"" ~omit:"u.T");
      Alcotest.test_case "flatten_topology_instance" `Quick
        test_flatten_topology_instance;
      Alcotest.test_case "numbering_general" `Quick test_numbering_general;
      Alcotest.test_case "numbering_import" `Quick test_numbering_import;
      Alcotest.test_case "imported_errors" `Quick test_imported_errors;
      Alcotest.test_case "imported_connections" `Quick test_imported_connections;
      Alcotest.test_case "numbering_matched" `Quick test_numbering_matched;
      Alcotest.test_case "queues" `Quick test_queues;
      Alcotest.test_case "implements" `Quick test_implements;
      Alcotest.test_case "one_system" `Quick test_one_system;
      Alcotest.test_case "template_instance_args" `Quick
        test_template_instance_args;
      Alcotest.test_case "sync_cycles" `Quick test_sync_cycles;
      Alcotest.test_case "sync_cycle_order" `Quick test_sync_cycle_order;
      Alcotest.test_case "sync_cycle_connections" `Quick
        test_sync_cycle_connections;
      Alcotest.test_case "float_sizes" `Quick test_float_sizes;
      Alcotest.test_case "packet_id_after_error" `Quick
        test_packet_id_after_error;
      Alcotest.test_case "unmatched_either_end" `Quick test_unmatched_either_end;
      Alcotest.test_case "integer_values" `Quick test_integer_values;
    ] )
