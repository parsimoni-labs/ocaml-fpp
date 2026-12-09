(** Tests for {!Fpp.Model}.

    Identifiers and port numbers are checked against what the FPP compiler
    generates for the same models: the dictionaries of [fpp-to-dict] and the
    topology code of [fpp-to-cpp], from the test directories
    [compiler/tools/fpp-to-dict/test/top] and
    [compiler/tools/fpp-to-cpp/test/top] of nasa/fpp. *)

open Fpp

let parse ?(filename = "<string>") s =
  match parse_string ~filename s with
  | tu -> tu
  | exception Parse_error e -> Alcotest.failf "parse error: %a" pp_error e

let model ?filename src name =
  match Model.v (parse ?filename src) name with
  | Ok m -> m
  | Error e -> Alcotest.failf "%s: %s" name e

let error src name =
  match Model.v (parse src) name with
  | Ok _ -> Alcotest.failf "%s resolves" name
  | Error e -> e

let instance m name =
  match Model.instance m name with
  | Some i -> i
  | None -> Alcotest.failf "no instance %s" name

let ids = Alcotest.(list (pair string int))
let ty = Alcotest.testable Model.pp_ty ( = )
let contains ~substr s = Test_helpers.msg_contains ~substr s

let check_error ~substr src name =
  let e = error src name in
  if not (contains ~substr e) then
    Alcotest.failf "expected an error with %S, got %S" substr e

(* {1 Identifiers} *)

(* The components and the topology FirstTop of fpp-to-dict's multipleTops.fpp,
   with simpler types: identifiers depend on the order of the members and on
   the identifiers given, not on the types. *)
let first_top =
  {|
module Ports { port P }
module Module1 {
  active component Component1 {
    async command Command1(a: I32) priority 10 drop
    sync command Command2(a: string size 16)
    sync command Command3(a: U32, b: U32)
    sync command Command4
    param Param1: U32 id 0x01
    param Param2: U32 id 0x02 set opcode 0x82 save opcode 0x83
    param Param3: string size 20
    param Param4: F32
    param Param5: U32
    event Event1(arg1: F64) severity activity high format "{}"
    event Event2(arg1: U8) severity activity high format "{}"
    event Event3(arg1: F64) severity activity high format "{f}"
    event Event4(arg1: F64) severity activity high format "{}" throttle 10
    event Event5(arg1: F64) severity activity high format "{}" throttle 10
    telemetry TlmChannel1: F64
    telemetry TlmChannel2: F32
    telemetry TlmChannel3: U64
    command reg port cmdRegOut
    command recv port cmdIn
    command resp port cmdResponseOut
    output port pOut: Ports.P
    param get port prmGetOut
    param set port prmSetOut
    event port logOut
    text event port logTextOut
    telemetry port tlmOut
    time get port timeGetOut
  }
  passive component Component2 {
    sync command Command1(a: U32)
    sync command Command2(a: string, b: I32, c: bool)
    sync command SendScalars(s: U32)
    event Event1(arg1: U64) severity warning low format "Arg one is {}"
    telemetry TlmChannel1: U32
    telemetry TlmChannel2: F64
    telemetry TlmChannel3: F64
    command reg port cmdRegOut
    command recv port cmdIn
    command resp port cmdResponseOut
    sync input port pIn: Ports.P
    event port logOut
    text event port logTextOut
    time get port timeCaller
    telemetry port tlmOut
  }
  instance myFirstC1: Component1 base id 0x300 queue size 10
  instance myFirstC2: Component2 base id 0x400
  topology FirstTop {
    instance myFirstC1
    instance myFirstC2
    connections C { myFirstC1.pOut -> myFirstC2.pIn }
  }
}
|}

let commands (i : Model.instance) =
  List.map (fun (c : Model.command) -> (c.name, c.opcode)) i.commands

let events (i : Model.instance) =
  List.map (fun (e : Model.event) -> (e.name, e.id)) i.events

let channels (i : Model.instance) =
  List.map (fun (c : Model.channel) -> (c.name, c.id)) i.channels

let params (i : Model.instance) =
  List.map
    (fun (p : Model.parameter) -> (p.name, (p.id, p.set_opcode, p.save_opcode)))
    i.params

let prms = Alcotest.(list (pair string (triple int int int)))

(* FirstTopTopologyDictionary.ref.json *)
let test_dictionary_ids () =
  let m = model first_top "Module1.FirstTop" in
  let c1 = instance m "Module1.myFirstC1" in
  let c2 = instance m "Module1.myFirstC2" in
  Alcotest.check ids "c1 commands"
    [
      ("Command1", 768); ("Command2", 769); ("Command3", 770); ("Command4", 771);
    ]
    (commands c1);
  Alcotest.check prms "c1 params"
    [
      ("Param1", (769, 772, 773));
      ("Param2", (770, 898, 899));
      ("Param3", (771, 900, 901));
      ("Param4", (772, 902, 903));
      ("Param5", (773, 904, 905));
    ]
    (params c1);
  Alcotest.check ids "c1 events"
    [
      ("Event1", 768);
      ("Event2", 769);
      ("Event3", 770);
      ("Event4", 771);
      ("Event5", 772);
    ]
    (events c1);
  Alcotest.check ids "c1 channels"
    [ ("TlmChannel1", 768); ("TlmChannel2", 769); ("TlmChannel3", 770) ]
    (channels c1);
  Alcotest.check ids "c2 commands"
    [ ("Command1", 1024); ("Command2", 1025); ("SendScalars", 1026) ]
    (commands c2);
  Alcotest.check ids "c2 events" [ ("Event1", 1024) ] (events c2);
  Alcotest.check ids "c2 channels"
    [ ("TlmChannel1", 1024); ("TlmChannel2", 1025); ("TlmChannel3", 1026) ]
    (channels c2);
  Alcotest.(check (list string))
    "instances"
    [ "Module1.myFirstC1"; "Module1.myFirstC2" ]
    (List.map (fun (i : Model.instance) -> i.name) (Model.instances m));
  Alcotest.(check string) "name" "Module1.FirstTop" (Model.name m);
  match Model.connections m with
  | [ { graph = "C"; from; to_ } ] ->
      Alcotest.(check (pair string (option int)))
        "from"
        ("Module1.myFirstC1.pOut", Some 0)
        (from.instance ^ "." ^ from.port, from.index);
      Alcotest.(check (pair string (option int)))
        "to"
        ("Module1.myFirstC2.pIn", Some 0)
        (to_.instance ^ "." ^ to_.port, to_.index)
  | cs -> Alcotest.failf "expected one connection, got %d" (List.length cs)

(* Commands and the set and save opcodes of parameters share one sequence, in
   the order of the members, as the FPP compiler numbers them. *)
let test_opcode_sequence () =
  let m =
    model
      {|
passive component C {
  param A: U32
  sync command X
  param B: U32 set opcode 0x10
  sync command Y
  event E severity activity low id 5 format ""
  event F severity activity low format ""
  telemetry T: U32 id 0x20
  telemetry U: U32
}
instance c: C base id 0x1000
topology T { instance c }
|}
      "T"
  in
  let c = instance m "c" in
  Alcotest.check prms "params"
    [ ("A", (0x1000, 0x1000, 0x1001)); ("B", (0x1001, 0x1010, 0x1011)) ]
    (params c);
  Alcotest.check ids "commands" [ ("X", 0x1002); ("Y", 0x1012) ] (commands c);
  Alcotest.check ids "events" [ ("E", 0x1005); ("F", 0x1006) ] (events c);
  Alcotest.check ids "channels" [ ("T", 0x1020); ("U", 0x1021) ] (channels c)

(* {1 Instances} *)

(* The instances of fpp-to-cpp's top/basic test. *)
let basic =
  {|
module M {
  port P
  active component Active { async input port p: P }
  passive component Passive { output port p: P }
}
constant Q = 10
instance active1: M.Active base id 0x100 \
  at "Active.hpp" \
  queue size Q stack size 1024 priority 1 cpu 0
module M {
  instance active2: Active base id 0x200 queue size 10 {
    phase Phases.configConstants """
    enum { X = 0 };
    """
    phase Phases.configComponents """
    M::active2.config();
    """
  }
  instance passive1: Passive base id 0x300
  instance passive2: Passive base id 0x400 type "ConcretePassive"
  deployment topology Basic {
    instance active1
    instance active2
    instance passive1
    instance passive2
    connections C1 { passive1.p -> active1.p }
    connections C2 { passive2.p -> active2.p }
  }
}
|}

let test_instances () =
  let m = model ~filename:"top/basic.fpp" basic "M.Basic" in
  Alcotest.(check string) "file" "top/basic.fpp" (Model.file m);
  Alcotest.(check (list string))
    "sorted by name"
    [ "M.active2"; "M.passive1"; "M.passive2"; "active1" ]
    (List.map (fun (i : Model.instance) -> i.name) (Model.instances m));
  let a1 = instance m "active1" in
  Alcotest.(check string) "component" "M.Active" a1.component;
  Alcotest.(check bool) "active" true (a1.component_kind = Active);
  Alcotest.(check int) "base id" 0x100 a1.base_id;
  Alcotest.(check (option int)) "queue size" (Some 10) a1.queue_size;
  Alcotest.(check (option int)) "stack size" (Some 1024) a1.stack_size;
  Alcotest.(check (option int)) "priority" (Some 1) a1.priority;
  Alcotest.(check (option int)) "cpu" (Some 0) a1.cpu;
  Alcotest.(check (option string))
    "impl file" (Some "top/Active.hpp") a1.impl_file;
  Alcotest.(check (option string)) "no impl type" None a1.impl_type;
  Alcotest.(check string) "component file" "top/basic.fpp" a1.component_file;
  let a2 = instance m "M.active2" in
  Alcotest.(check (list string))
    "phases"
    [ "configConstants"; "configComponents" ]
    (List.map fst a2.phases);
  Alcotest.(check (option int)) "no cpu" None a2.cpu;
  let p2 = instance m "M.passive2" in
  Alcotest.(check (option string))
    "impl type" (Some "ConcretePassive") p2.impl_type;
  Alcotest.(check bool) "passive" true (p2.component_kind = Passive);
  Alcotest.(check (option int)) "passive queue" None p2.queue_size;
  Alcotest.(check bool) "unknown" true (Model.instance m "M.nope" = None)

(* As fpp-check, a value where an integer is expected stands for its integer
   part. *)
let test_float_sizes () =
  let m =
    model
      {|
constant N = 2.5
constant Q = 10.5
port P
active component C {
  async input port i: [N] P
}
instance c: C base id 0x100 queue size Q
topology T { instance c }
|}
      "T"
  in
  let c = instance m "c" in
  Alcotest.(check (option int)) "queue size" (Some 10) c.queue_size;
  Alcotest.(check (list int))
    "port size" [ 2 ]
    (List.map (fun (p : Model.port) -> p.size) c.ports)

(* {1 Ports} *)

let ports_src =
  {|
constant N = 2
module M {
  port P(x: U32, ref buf: U32) -> U32
  active component C {
    async input port a: [N + 1] P
    guarded input port g: P
    sync input port s: [N] P
    output port o: [2 * N] P
    output port ser: [3] serial
    command recv port cmdIn
    command reg port cmdRegOut
    event port logOut
    time get port timeGet
    sync command PING
  }
  instance c: C base id 0x10 queue size 3
  topology T { instance c }
}
|}

let port = Alcotest.(pair (option string) int)

let test_ports () =
  let m = model ports_src "M.T" in
  let c = instance m "M.c" in
  let find name =
    match List.find_opt (fun (p : Model.port) -> p.name = name) c.ports with
    | Some p -> p
    | None -> Alcotest.failf "no port %s" name
  in
  let check name ~kind ~special ~type_ ~size =
    let p = find name in
    Alcotest.(check bool) (name ^ " kind") true (p.kind = kind);
    Alcotest.(check bool) (name ^ " special") true (p.special = special);
    Alcotest.check port name (type_, size) (p.port_type, p.size)
  in
  check "a" ~kind:Async_input ~special:None ~type_:(Some "M.P") ~size:3;
  check "g" ~kind:Guarded_input ~special:None ~type_:(Some "M.P") ~size:1;
  check "s" ~kind:Sync_input ~special:None ~type_:(Some "M.P") ~size:2;
  check "o" ~kind:Output ~special:None ~type_:(Some "M.P") ~size:4;
  check "ser" ~kind:Output ~special:None ~type_:None ~size:3;
  check "cmdIn" ~kind:Sync_input ~special:(Some Command_recv)
    ~type_:(Some "Fw.Cmd") ~size:1;
  check "cmdRegOut" ~kind:Output ~special:(Some Command_reg)
    ~type_:(Some "Fw.CmdReg") ~size:1;
  check "logOut" ~kind:Output ~special:(Some Event) ~type_:(Some "Fw.Log")
    ~size:1;
  check "timeGet" ~kind:Output ~special:(Some Time_get) ~type_:(Some "Fw.Time")
    ~size:1;
  match Model.port_def m "M.P" with
  | None -> Alcotest.fail "no port M.P"
  | Some p ->
      Alcotest.(check (list (pair string bool)))
        "params"
        [ ("x", false); ("buf", true) ]
        (List.map (fun (q : Model.param) -> (q.name, q.ref_)) p.params);
      Alcotest.(check (option ty)) "return" (Some (Int U32)) p.return;
      Alcotest.(check bool) "unknown" true (Model.port_def m "M.Q" = None)

(* {1 Connections} *)

(* fpp-to-cpp's top/health test: matched numbering of the health pattern
   (HealthTopologyAc.ref.cpp). *)
let health =
  {|
module Svc {
  port Ping(key: U32)
  passive component Health {
    sync input port pingIn: [2] Svc.Ping
    output port pingOut: [2] Svc.Ping
    match pingOut with pingIn
  }
}
module M {
  passive component C {
    sync input port pingIn: Svc.Ping
    output port pingOut: Svc.Ping
  }
  instance $health: Svc.Health base id 0x100
  instance c1: C base id 0x200
  instance c2: C base id 0x300
  deployment topology Health {
    instance $health
    instance c1
    instance c2
    health connections instance $health
  }
}
|}

let endpoint (e : endpoint) =
  Fmt.str "%s.%s[%a]" e.instance e.port Fmt.(option ~none:(any "-") int) e.index

let edges m =
  Model.connections m
  |> List.map (fun (c : connection) ->
      Fmt.str "%s: %s -> %s" c.graph (endpoint c.from) (endpoint c.to_))
  |> List.sort String.compare

let test_matched_numbering () =
  let m = model health "M.Health" in
  Alcotest.(check (list string))
    "connections"
    [
      "Health: M.c1.pingOut[0] -> M.health.pingIn[0]";
      "Health: M.c2.pingOut[0] -> M.health.pingIn[1]";
      "Health: M.health.pingOut[0] -> M.c1.pingIn[0]";
      "Health: M.health.pingOut[1] -> M.c2.pingIn[0]";
    ]
    (edges m)

(* An imported topology brings its instances and its connections. *)
let test_import () =
  let m =
    model
      {|
module M {
  port P
  passive component C { sync input port i: [2] P; output port o: [2] P }
  instance a: C base id 0x100
  instance b: C base id 0x200
  instance c: C base id 0x300
  topology Sub { instance a; instance b; connections G { a.o -> b.i } }
  topology Top {
    import Sub
    instance c
    connections H { b.o -> c.i }
  }
}
|}
      "M.Top"
  in
  Alcotest.(check (list string))
    "instances" [ "M.a"; "M.b"; "M.c" ]
    (List.map (fun (i : Model.instance) -> i.name) (Model.instances m));
  Alcotest.(check (list string))
    "connections"
    [ "G: M.a.o[0] -> M.b.i[0]"; "H: M.b.o[0] -> M.c.i[0]" ]
    (edges m)

(* {1 Types} *)

let types_src =
  {|
constant L = 4
module M {
  type Buffer
  type Count = U32
  enum Mode: U8 { OFF, ON = 3, AUTO }
  enum Plain { A, B }
  array Pair = [L / 2] Count
  struct Cfg { mode: Mode, gains: [2] F32, label: string size L, pair: Pair }
  constant BASE = 0x100
  constant OFFSET = BASE + 0x20
  constant F = 1.5
  passive component C {
    struct Ticket { n: U32 }
    sync input port i: Svc.P
    sync command SET(cfg: Cfg, t: Ticket, name: string size L)
    telemetry Last: Ticket
  }
  instance c: C base id OFFSET
  topology T { instance c }
}
module Svc { port P(b: M.Buffer) }
|}

let test_types () =
  let m = model types_src "M.T" in
  let c = instance m "M.c" in
  Alcotest.(check int) "base id from a constant" 0x120 c.base_id;
  (match c.commands with
  | [ { params; _ } ] ->
      Alcotest.(check (list ty))
        "command params"
        [ Named "M.Cfg"; Named "M.C.Ticket"; String (Some 4) ]
        (List.map (fun (p : Model.param) -> p.type_) params)
  | _ -> Alcotest.fail "one command");
  (match c.channels with
  | [ ch ] -> Alcotest.check ty "local type" (Named "M.C.Ticket") ch.type_
  | _ -> Alcotest.fail "one channel");
  (match Model.typedef m "M.Mode" with
  | Some (Enum { rep; constants }) ->
      Alcotest.check ty "rep" (Int U8) rep;
      Alcotest.check ids "constants"
        [ ("OFF", 0); ("ON", 3); ("AUTO", 4) ]
        constants
  | _ -> Alcotest.fail "M.Mode is an enum");
  (match Model.typedef m "M.Plain" with
  | Some (Enum { rep; _ }) -> Alcotest.check ty "default rep" (Int I32) rep
  | _ -> Alcotest.fail "M.Plain is an enum");
  (match Model.typedef m "M.Pair" with
  | Some (Array { size; elt }) ->
      Alcotest.(check int) "size" 2 size;
      Alcotest.check ty "elt" (Named "M.Count") elt
  | _ -> Alcotest.fail "M.Pair is an array");
  (match Model.typedef m "M.Cfg" with
  | Some (Struct ms) ->
      Alcotest.(check (list (pair string (option int))))
        "members"
        [ ("mode", None); ("gains", Some 2); ("label", None); ("pair", None) ]
        (List.map (fun (mb : Model.member) -> (mb.name, mb.size)) ms)
  | _ -> Alcotest.fail "M.Cfg is a struct");
  Alcotest.(check bool)
    "abstract" true
    (Model.typedef m "M.Buffer" = Some Abstract);
  Alcotest.(check bool)
    "alias" true
    (Model.typedef m "M.Count" = Some (Alias (Int U32)));
  Alcotest.(check (list string))
    "typedefs, each once, in the order met"
    [ "M.Cfg"; "M.C.Ticket"; "M.Mode"; "M.Pair"; "M.Count" ]
    (List.map fst
       (Model.typedefs m [ Named "M.Cfg"; Named "M.C.Ticket"; Named "M.Cfg" ]));
  (match Model.port_def m "Svc.P" with
  | Some { params = [ p ]; _ } ->
      Alcotest.check ty "port param" (Named "M.Buffer") p.type_
  | _ -> Alcotest.fail "Svc.P has one param");
  Alcotest.(check (option int))
    "constant" (Some 0x120)
    (Model.constant m "M.OFFSET");
  Alcotest.(check (option int)) "top constant" (Some 4) (Model.constant m "L");
  Alcotest.(check (option int))
    "a constant around M is not in M" None (Model.constant m "M.L");
  Alcotest.(check bool)
    "a port of Svc is not in M" true
    (Model.port_def m "M.P" = None);
  Alcotest.(check (option int))
    "the integer part of a float" (Some 1) (Model.constant m "M.F");
  Alcotest.(check (option int)) "unknown" None (Model.constant m "M.NOPE");
  Alcotest.(check bool) "no typedef" true (Model.typedef m "M.Nope" = None);
  Alcotest.(check string)
    "pp" "string size 4"
    (Fmt.str "%a" Model.pp_ty (String (Some 4)))

(* A C-style exponent scales a float literal, with or without a fraction. *)
let test_float_exponents () =
  let m =
    model
      {|
constant K = 1e3
constant P = 25E-1 * 2
constant H = .5e1
constant D = 1.e+1
constant X = 1.5e-1
topology T { }
|}
      "T"
  in
  let check name v =
    Alcotest.(check (option int)) name v (Model.constant m name)
  in
  check "K" (Some 1000);
  check "P" (Some 5);
  check "H" (Some 5);
  check "D" (Some 10);
  check "X" (Some 0)

(* A type name is that of the innermost scope around its use that defines it:
   a state machine, a component, then each module out to the top. *)
let test_type_scopes () =
  let m =
    model
      {|
type T = U8
module M {
  type T = U16
  passive component D { struct Ticket { n: U32 } }
  state machine S {
    type T = U64
    signal s: T
    initial enter A
    state A
  }
  active component C {
    type T = U32
    async input port p: P
    sync command X(a: D.Ticket, b: M.D.Ticket, c: T, d: M.T)
    state machine instance s: S
  }
  port P(t: T)
  instance c: C base id 0 queue size 1
  topology Top { instance c }
}
|}
      "M.Top"
  in
  let c = instance m "M.c" in
  (match c.commands with
  | [ { params; _ } ] ->
      Alcotest.(check (list ty))
        "command params"
        [ Named "M.D.Ticket"; Named "M.D.Ticket"; Named "M.C.T"; Named "M.T" ]
        (List.map (fun (p : Model.param) -> p.type_) params)
  | _ -> Alcotest.fail "one command");
  (match c.state_machines with
  | [ { signals = Some [ { type_; _ } ]; _ } ] ->
      Alcotest.(check (option ty)) "signal" (Some (Named "M.S.T")) type_
  | _ -> Alcotest.fail "one state machine, one signal");
  (match Model.port_def m "M.P" with
  | Some { params = [ p ]; _ } ->
      Alcotest.check ty "port param" (Named "M.T") p.type_
  | _ -> Alcotest.fail "M.P has one param");
  Alcotest.(check bool)
    "top T" true
    (Model.typedef m "T" = Some (Alias (Int U8)))

(* A type name resolves as fpp-check resolves it: an absolute name at the top,
   and each qualifier in the definition that it names, with no fallback to an
   outer scope. *)
let test_type_resolution () =
  let m =
    model
      {|
type T = U8
module M {
  array T = [2] U8
  port P(x: .T)
  passive component C { sync input port p: P }
  instance c: C base id 0
  topology Top { instance c }
}
|}
      "M.Top"
  in
  (match Model.port_def m "M.P" with
  | Some { params = [ p ]; _ } ->
      Alcotest.check ty "absolute param" (Named "T") p.type_
  | _ -> Alcotest.fail "M.P has one param");
  check_error ~substr:"type A.B not found"
    {|
module M {
  module A { type B = U8 }
  port P
  passive component C {
    enum A { X }
    sync input port p: P
    sync command X(a: A.B)
  }
  instance c: C base id 0
  topology Top { instance c }
}
|}
    "M.Top"

(* {1 State machines} *)

let test_state_machines () =
  let m =
    model
      {|
module M {
  array Pair = [2] U16
  state machine Blink {
    signal $on
    signal $set: Pair
    initial enter Idle
    state Idle
  }
  state machine Ext
  active component Driver {
    async input port schedIn: P
    struct Ticket { n: U32 }
    state machine Gate {
      signal open: U32
      signal ticket: Ticket
      initial enter Shut
      state Shut
    }
    state machine instance gate: Gate priority 5 drop
    state machine instance blink: Blink
    state machine instance ext: Ext hook
  }
  port P
  instance driver: Driver base id 0x100 queue size 4
  topology T { instance driver }
}
|}
      "M.T"
  in
  let d = instance m "M.driver" in
  let sm name =
    match
      List.find_opt
        (fun (s : Model.state_machine) -> s.name = name)
        d.state_machines
    with
    | Some s -> s
    | None -> Alcotest.failf "no state machine %s" name
  in
  let signals (s : Model.state_machine) =
    Option.map
      (List.map (fun (g : Model.signal) ->
           (g.name, Option.map (Fmt.str "%a" Model.pp_ty) g.type_)))
      s.signals
  in
  let sigs = Alcotest.(option (list (pair string (option string)))) in
  let gate = sm "gate" in
  Alcotest.(check string) "local machine" "M.Driver.Gate" gate.machine;
  Alcotest.(check (option int)) "priority" (Some 5) gate.priority;
  Alcotest.(check bool) "drop" true (gate.queue_full = Drop);
  Alcotest.check sigs "local signals"
    (Some [ ("open", Some "U32"); ("ticket", Some "M.Driver.Ticket") ])
    (signals gate);
  let blink = sm "blink" in
  Alcotest.(check string) "machine" "M.Blink" blink.machine;
  Alcotest.(check bool) "assert" true (blink.queue_full = Assert);
  Alcotest.check sigs "signals"
    (Some [ ("on", None); ("set", Some "M.Pair") ])
    (signals blink);
  let ext = sm "ext" in
  Alcotest.(check bool) "hook" true (ext.queue_full = Hook);
  Alcotest.check sigs "external" None (signals ext)

(* The state enum that a state machine with a body implies, on the example of
   the FPP specification ("The State Enum"). *)
let test_state_enum () =
  let m =
    model
      {|
module M {
  state machine S {
    signal s
    initial enter S1
    state S1 { initial enter S2; state S2; on s enter S3 }
    state S3
  }
  state machine Ext
  state machine Z {
    initial enter Z
    state Z
    state A
  }
  passive component C {
    sync input port p: P
    telemetry State: S.State
  }
  port P
  instance c: C base id 0
  topology T { instance c }
}
|}
      "M.T"
  in
  (match (instance m "M.c").channels with
  | [ ch ] -> Alcotest.check ty "channel" (Named "M.S.State") ch.type_
  | _ -> Alcotest.fail "one channel");
  (match Model.typedef m "M.S.State" with
  | Some (Enum { rep; constants }) ->
      Alcotest.check ty "rep" (Int U8) rep;
      Alcotest.check ids "constants"
        [ ("__FPRIME_UNINITIALIZED", 0); ("S1_S2", 1); ("S3", 2) ]
        constants
  | _ -> Alcotest.fail "M.S.State is an enum");
  (match Model.typedef m "M.Z.State" with
  | Some (Enum { constants; _ }) ->
      Alcotest.check ids "constants in the order of their names"
        [ ("__FPRIME_UNINITIALIZED", 0); ("A", 1); ("Z", 2) ]
        constants
  | _ -> Alcotest.fail "M.Z.State is an enum");
  Alcotest.(check bool)
    "no state enum without a body" true
    (Model.typedef m "M.Ext.State" = None)

(* {1 Errors} *)

let comp =
  {|
port P
passive component C { sync input port i: P; output port o: P }
|}

let test_errors () =
  check_error ~substr:"no such topology" (comp ^ "topology T { }") "U";
  check_error ~substr:"no such topology" (comp ^ "topology T { }") "M.T";
  check_error ~substr:"no such topology"
    (comp ^ "module M { constant K = 0 }\ntopology T { }")
    "M.T";
  check_error ~substr:"Nope"
    (comp ^ "instance a: Nope base id 0\ntopology T { instance a }")
    "T";
  check_error ~substr:"undefined component instance 'nope'"
    (comp ^ "topology T { instance nope }")
    "T";
  check_error ~substr:"instance 'zz' not in topology"
    (comp
   ^ "instance a: C base id 0\n\
      instance zz: C base id 10\n\
      topology T { instance a; connections G { a.o -> zz.i } }")
    "T";
  check_error ~substr:"undefined component instance 'zz'"
    (comp
   ^ "instance a: C base id 0\n\
      topology T { instance a; connections G { a.o -> zz.i } }")
    "T";
  check_error ~substr:"base id is not an integer constant"
    (comp ^ "instance a: C base id X\ntopology T { instance a }")
    "T";
  (* A port definition is resolved when it is asked for. *)
  let m =
    model
      {|
passive component C { output port o: P }
port P(x: Nope)
instance a: C base id 0
topology T { instance a }
|}
      "T"
  in
  Alcotest.(check bool) "unresolved port" true (Model.port_def m "P" = None);
  check_error ~substr:"type M.Nope not found"
    {|
module M { }
port P
passive component C {
  sync input port i: P
  telemetry X: M.Nope
}
instance a: C base id 0
topology T { instance a }
|}
    "T";
  check_error ~substr:"port size is not an integer constant"
    {|
port P
passive component C { output port o: [K] P }
instance a: C base id 0
topology T { instance a }
|}
    "T";
  check_error ~substr:"too many connections on output port a.o"
    (comp
   ^ {|
instance a: C base id 0x100
instance b: C base id 0x200
topology T {
  instance a
  instance b
  connections G { a.o -> b.i, a.o -> b.i }
}
|}
    )
    "T"

let suite =
  ( "model",
    [
      Alcotest.test_case "dictionary_ids" `Quick test_dictionary_ids;
      Alcotest.test_case "opcode_sequence" `Quick test_opcode_sequence;
      Alcotest.test_case "instances" `Quick test_instances;
      Alcotest.test_case "float_sizes" `Quick test_float_sizes;
      Alcotest.test_case "ports" `Quick test_ports;
      Alcotest.test_case "matched_numbering" `Quick test_matched_numbering;
      Alcotest.test_case "import" `Quick test_import;
      Alcotest.test_case "types" `Quick test_types;
      Alcotest.test_case "float_exponents" `Quick test_float_exponents;
      Alcotest.test_case "type_scopes" `Quick test_type_scopes;
      Alcotest.test_case "type_resolution" `Quick test_type_resolution;
      Alcotest.test_case "state_machines" `Quick test_state_machines;
      Alcotest.test_case "state_enum" `Quick test_state_enum;
      Alcotest.test_case "errors" `Quick test_errors;
    ] )
