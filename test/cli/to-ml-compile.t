The OCaml generated from state machines and topologies compiles and runs.

Setup: compile helper using ocamlopt directly (avoids nested dune deadlock)
  $ compile() { local out; out=$(ocamlopt -w -23-32 sm.ml -o sm.exe 2>&1); local rc=$?; [ -n "$out" ] && printf '%s\n' "$out" | sed 's/Unbound module "\([^"]*\)"/Unbound module \1/g'; return $rc; }
  $ run() { ./sm.exe 2>&1; }

Simple state machines (no actions or guards)
  $ cat > t.fpp <<EOF
  > state machine M {
  >   state S
  >   initial enter S
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let m = Make.create () in
  >   let State _ = Make.state m in
  >   ignore m
  > IMPL
  $ compile && run && echo "state_ok: OK"
  state_ok: OK

  $ cat > t.fpp <<EOF
  > state machine M {
  >   initial enter S
  >   state S {
  >     initial enter T
  >     state T
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let m = Make.create () in
  >   assert (Make.state m = State T);
  >   ignore m
  > IMPL
  $ compile && run && echo "nested_state_ok: OK"
  nested_state_ok: OK

  $ cat > t.fpp <<EOF
  > state machine M {
  >   state S1 {
  >     initial enter S1
  >     state S1
  >   }
  >   initial enter S1
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let m = Make.create () in
  >   assert (Make.state m = State S1);
  >   ignore m
  > IMPL
  $ compile && run && echo "state_shadow_ok: OK"
  state_shadow_ok: OK

Signal dispatch
  $ cat > t.fpp <<EOF
  > state machine M {
  >   signal s
  >   initial enter S
  >   state S { on s enter S }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let m = Make.create () in
  >   let m = Make.step m S in
  >   assert (Make.state m = State S);
  >   ignore m
  > IMPL
  $ compile && run && echo "signal_ok: OK"
  signal_ok: OK

  $ cat > t.fpp <<EOF
  > state machine M {
  >   guard g
  >   signal s
  >   initial enter S
  >   state S {
  >     on s enter C
  >     choice C { if g enter S1 else enter S2 }
  >   }
  >   state S1 { on s enter S }
  >   state S2
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module G = struct
  >   type ctx = { mutable flag : bool }
  >   let g ctx = ctx.flag
  > end
  > module M = Make (G)
  > let () =
  >   let ctx = G.{ flag = true } in
  >   let m = M.create ctx in
  >   assert (M.state m = State S);
  >   let m = M.step m S in
  >   assert (M.state m = State S1);
  >   let m = M.step m S in
  >   assert (M.state m = State S);
  >   ctx.flag <- false;
  >   let m = M.step m S in
  >   assert (M.state m = State S2);
  >   ignore m
  > IMPL
  $ compile && run && echo "cycle_ok: OK"
  cycle_ok: OK

States and choices of one name in two states are named by their path
  $ cat > t.fpp <<EOF
  > state machine M {
  >   signal go
  >   signal back
  >   initial enter A
  >   state A {
  >     initial enter X
  >     state X { on go enter B }
  >   }
  >   state B {
  >     initial enter X
  >     state X { on back enter A }
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let m = Make.create () in
  >   assert (Make.state m = State A_X);
  >   let m = Make.step m Go in
  >   assert (Make.state m = State B_X);
  >   let m = Make.step m Back in
  >   assert (Make.state m = State A_X);
  >   ignore m
  > IMPL
  $ compile && run && echo "path_names_ok: OK"
  path_names_ok: OK

  $ cat > t.fpp <<EOF
  > state machine M {
  >   signal s
  >   guard g
  >   initial enter A
  >   state A {
  >     initial enter C
  >     choice C { if g enter X else enter Y }
  >     state X { on s enter B }
  >     state Y
  >   }
  >   state B {
  >     initial enter C
  >     choice C { if g enter X else enter Y }
  >     state X { on s enter A }
  >     state Y
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module G = struct
  >   type ctx = { mutable flag : bool }
  >   let g ctx = ctx.flag
  > end
  > module M = Make (G)
  > let () =
  >   let ctx = G.{ flag = true } in
  >   let m = M.create ctx in
  >   assert (M.state m = State A_X);
  >   let m = M.step m S in
  >   assert (M.state m = State B_X);
  >   let m = M.step m S in
  >   assert (M.state m = State A_X);
  >   ignore m
  > IMPL
  $ compile && run && echo "path_choices_ok: OK"
  path_choices_ok: OK

A leaf state named after an OCaml keyword has a phantom type that is not one
  $ cat > t.fpp <<EOF
  > state machine M {
  >   signal stop
  >   initial enter Run
  >   state Run { on stop enter End }
  >   state End
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let m = Make.create () in
  >   let m = Make.step m Stop in
  >   assert (Make.state m = State End)
  > IMPL
  $ compile && run && echo "keyword_ok: OK"
  keyword_ok: OK

A leaf inherits the transition of its innermost ancestor on a signal
  $ cat > t.fpp <<EOF
  > state machine M {
  >   signal s
  >   initial enter G
  >   state G {
  >     on s enter H
  >     initial enter P
  >     state P {
  >       on s enter K
  >       initial enter L
  >       state L
  >     }
  >   }
  >   state H
  >   state K
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let m = Make.create () in
  >   assert (Make.state m = State L);
  >   let m = Make.step m S in
  >   assert (Make.state m = State K);
  >   ignore m
  > IMPL
  $ compile && run && echo "inherit_ok: OK"
  inherit_ok: OK

Actions
  $ cat > t.fpp <<EOF
  > state machine M {
  >   action a
  >   state S
  >   initial do { a } enter S
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module A = struct
  >   type ctx = { mutable called : bool }
  >   let a ctx = ctx.called <- true
  > end
  > module M = Make (A)
  > let () =
  >   let ctx = A.{ called = false } in
  >   let m = M.create ctx in
  >   assert ctx.A.called;
  >   assert (M.state m = State S);
  >   ignore m
  > IMPL
  $ compile && run && echo "action_ok: OK"
  action_ok: OK

  $ cat > t.fpp <<EOF
  > state machine M {
  >   action a
  >   initial enter S
  >   state S {
  >     initial do { a } enter T
  >     state T
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module A = struct
  >   type ctx = { mutable called : bool }
  >   let a ctx = ctx.called <- true
  > end
  > module M = Make (A)
  > let () =
  >   let ctx = A.{ called = false } in
  >   let m = M.create ctx in
  >   assert ctx.A.called;
  >   assert (M.state m = State T);
  >   ignore m
  > IMPL
  $ compile && run && echo "nested_action_ok: OK"
  nested_action_ok: OK

Guards and choices
  $ cat > t.fpp <<EOF
  > state machine M {
  >   guard g
  >   state S
  >   initial enter C
  >   choice C { if g enter S else enter S }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module G = struct
  >   type ctx = unit
  >   let g () = true
  > end
  > module M = Make (G)
  > let () =
  >   let m = M.create () in
  >   assert (M.state m = State S);
  >   ignore m
  > IMPL
  $ compile && run && echo "choice_ok: OK"
  choice_ok: OK

  $ cat > t.fpp <<EOF
  > state machine M {
  >   guard g
  >   initial enter S
  >   state S {
  >     state T
  >     initial enter C
  >     choice C { if g enter T else enter T }
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module G = struct
  >   type ctx = unit
  >   let g () = true
  > end
  > module M = Make (G)
  > let () =
  >   let m = M.create () in
  >   assert (M.state m = State T);
  >   ignore m
  > IMPL
  $ compile && run && echo "nested_choice_ok: OK"
  nested_choice_ok: OK

  $ cat > t.fpp <<EOF
  > state machine M {
  >   guard g
  >   initial enter S
  >   state S {
  >     initial enter C
  >     choice C { if g enter T else enter T }
  >     state T
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module G = struct
  >   type ctx = unit
  >   let g () = false
  > end
  > module M = Make (G)
  > let () =
  >   let m = M.create () in
  >   assert (M.state m = State T);
  >   ignore m
  > IMPL
  $ compile && run && echo "nested_guard_ok: OK"
  nested_guard_ok: OK

Door (actions + guards + signals, full workflow)
  $ cat > t.fpp <<EOF
  > state machine Door {
  >   action lock
  >   guard locked
  >   signal open
  >   signal close
  >   initial enter Closed
  >   state Closed { on open enter Unlocked }
  >   choice Unlocked { if locked enter Closed else enter Opened }
  >   state Opened { on close do { lock } enter Closed }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module Actions = struct
  >   type ctx = { mutable is_locked : bool }
  >   let lock ctx = ctx.is_locked <- true
  > end
  > module Guards = struct
  >   type ctx = Actions.ctx
  >   let locked ctx = ctx.Actions.is_locked
  > end
  > module D = Make (Actions) (Guards)
  > let () =
  >   let ctx = { Actions.is_locked = false } in
  >   let d = D.create ctx in
  >   assert (D.state d = State Closed);
  >   let d = D.step d Open in
  >   assert (D.state d = State Opened);
  >   let d = D.step d Close in
  >   assert (D.state d = State Closed);
  >   assert ctx.Actions.is_locked;
  >   let d = D.step d Open in
  >   assert (D.state d = State Closed);
  >   ignore d
  > IMPL
  $ compile && run && echo "door: OK"
  door: OK

Enum + array types used by signals and actions
  $ cat > t.fpp <<EOF
  > state machine Motor {
  >   enum Direction { FORWARD, BACKWARD, STOPPED }
  >   array History = [4] Direction
  >   action apply: Direction
  >   signal cmd: Direction
  >   initial enter Idle
  >   state Idle    { on cmd do { apply } enter Running }
  >   state Running { on cmd do { apply } enter Idle }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module A = struct
  >   type ctx = { mutable dir : direction }
  >   let apply ctx d = ctx.dir <- d
  > end
  > module M = Make (A)
  > let () =
  >   let ctx = A.{ dir = Stopped } in
  >   let m = M.create ctx in
  >   assert (M.state m = State Idle);
  >   let m = M.step m (Cmd Forward) in
  >   assert (M.state m = State Running);
  >   assert (ctx.dir = Forward);
  >   let m = M.step m (Cmd Stopped) in
  >   assert (M.state m = State Idle);
  >   assert (ctx.dir = Stopped);
  >   let h : history = [| Forward; Backward; Stopped; Forward |] in
  >   assert (Array.length h = 4);
  >   ignore m
  > IMPL
  $ compile && run && echo "motor: OK"
  motor: OK

Struct types used by signals and actions
  $ cat > t.fpp <<EOF
  > state machine Sensor {
  >   struct Reading { temp: U32, pressure: U32 }
  >   action logReading: Reading
  >   signal sample: Reading
  >   initial enter Idle
  >   state Idle   { on sample do { logReading } enter Active }
  >   state Active { on sample do { logReading } enter Idle }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module A = struct
  >   type ctx = { mutable last : reading option }
  >   let log_reading ctx r = ctx.last <- Some r
  > end
  > module S = Make (A)
  > let () =
  >   let ctx = A.{ last = None } in
  >   let m = S.create ctx in
  >   assert (S.state m = State Idle);
  >   let r1 : reading = { temp = 25; pressure = 1013 } in
  >   let m = S.step m (Sample r1) in
  >   assert (S.state m = State Active);
  >   assert (ctx.last = Some r1);
  >   let r2 : reading = { temp = 200; pressure = 900 } in
  >   let m = S.step m (Sample r2) in
  >   assert (S.state m = State Idle);
  >   assert (ctx.last = Some r2);
  >   ignore m
  > IMPL
  $ compile && run && echo "sensor: OK"
  sensor: OK

Topologies: the generated code is a module, Main for a unikernel, that takes
the modules of its components, defined before it, and Lwt, here a stand-in
that runs each promise at once
  $ cat > lwt.ml <<'IMPL'
  > module Lwt = struct
  >   type 'a t = 'a
  >   let return x = x
  >   module Syntax = struct let ( let* ) x f = f x end
  > end
  > IMPL

Topology: simple 2-component wiring
  $ cat > t.fpp <<EOF
  > port P
  > passive component Sensor {
  >   output port dataOut: P
  > }
  > passive component Logger {
  >   sync input port dataIn: P
  > }
  > instance sensor: Sensor base id 0x100
  > instance logger: Logger base id 0x200
  > topology System {
  >   instance sensor
  >   instance logger
  >   connections Data {
  >     sensor.dataOut -> logger.dataIn
  >   }
  > }
  > EOF
  $ cat lwt.ml > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module Logger = struct
  >   type t = { mutable received : int }
  >   let data_in () = { received = 0 }
  >   let receive t = t.received <- t.received + 1
  > end
  > module Sensor = struct
  >   module Make (L : sig type t val receive : t -> unit end) = struct
  >     let connect logger = L.receive logger; logger
  >   end
  > end
  > IMPL
  $ echo 'module Main = struct' >> sm.ml
  $ ofpp to-ml t.fpp >> sm.ml
  $ echo 'end' >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let logger = Lazy.force Main.data in
  >   assert (logger.Logger.received = 1);
  >   print_endline "topo: OK"
  > IMPL
  $ compile && run && echo "topo_compile: OK"
  topo: OK
  topo_compile: OK

Topology: typed port wiring compiles and field access works
  $ cat > t.fpp <<EOF
  > port DataPort(value: U32) -> bool
  > passive component Producer {
  >   output port out: DataPort
  > }
  > passive component Consumer {
  >   sync input port in_: DataPort
  > }
  > instance producer: Producer base id 0x100
  > instance consumer: Consumer base id 0x200
  > topology App {
  >   instance producer
  >   instance consumer
  >   connections Main {
  >     producer.out -> consumer.in_
  >   }
  > }
  > EOF
  $ cat lwt.ml > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module Consumer = struct
  >   type t = { mutable last : int }
  >   let in_ () = { last = 0 }
  >   let put t v = t.last <- v; true
  > end
  > module Producer = struct
  >   module Make (C : sig type t val put : t -> int -> bool end) = struct
  >     let connect consumer = ignore (C.put consumer 42 : bool); consumer
  >   end
  > end
  > IMPL
  $ echo 'module Main = struct' >> sm.ml
  $ ofpp to-ml t.fpp >> sm.ml
  $ echo 'end' >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let consumer = Lazy.force Main.main in
  >   assert (consumer.Consumer.last = 42);
  >   print_endline "typed_topo: OK"
  > IMPL
  $ compile && run && echo "typed_topo_compile: OK"
  typed_topo: OK
  typed_topo_compile: OK

Topology + SM merged in one file compiles
  $ cat > t.fpp <<EOF
  > state machine Counter {
  >   signal tick
  >   initial enter Idle
  >   state Idle { on tick enter Active }
  >   state Active
  > }
  > port P
  > passive component Sensor { output port dataOut: P }
  > passive component Logger { sync input port dataIn: P }
  > instance sensor: Sensor base id 0x100
  > instance logger: Logger base id 0x200
  > topology System {
  >   instance sensor
  >   instance logger
  >   connections Data { sensor.dataOut -> logger.dataIn }
  > }
  > EOF
  $ cat lwt.ml > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module Logger = struct
  >   type t = unit
  >   let data_in () = ()
  > end
  > module Sensor = struct
  >   module Make (L : sig type t end) = struct
  >     let connect (logger : L.t) = logger
  >   end
  > end
  > IMPL
  $ ofpp to-ml t.fpp >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let () =
  >   let m = Counter.Make.create () in
  >   assert (Counter.Make.state m = Counter.State Counter.Idle);
  >   let m = Counter.Make.step m Counter.Tick in
  >   assert (Counter.Make.state m = Counter.State Counter.Active);
  >   let () = Lazy.force System.data in
  >   print_endline "merged: OK"
  > IMPL
  $ compile && run && echo "merged_compile: OK"
  merged: OK
  merged_compile: OK

Full pipeline: SM + topology wiring
  $ cat > t.fpp <<EOF
  > state machine SensorFsm {
  >   action sample
  >   signal tick
  >   signal shutdown
  >   initial enter Idle
  >   state Idle { on tick do { sample } enter Sampling }
  >   state Sampling {
  >     on tick do { sample } enter Sampling
  >     on shutdown enter Off
  >   }
  >   state Off
  > }
  > port DataPort(temp: U32, pressure: U32)
  > port AlertPort(msg: string)
  > passive component Logger {
  >   sync input port alert: AlertPort
  > }
  > passive component Filter {
  >   output port alert: AlertPort
  >   sync input port data: DataPort
  > }
  > passive component Sensor {
  >   output port data: DataPort
  > }
  > instance logger: Logger base id 0x100
  > instance filter: Filter base id 0x200
  > instance sensor: Sensor base id 0x300
  > topology Pipeline {
  >   instance logger
  >   instance filter
  >   instance sensor
  >   connections Data {
  >     sensor.data -> filter.data
  >     filter.alert -> logger.alert
  >   }
  > }
  > EOF
  $ cat lwt.ml > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > let send_data = ref (fun (_ : int) (_ : int) -> ())
  > module Logger = struct
  >   type t = { mutable count : int }
  >   let alert () = { count = 0 }
  >   let report t msg =
  >     t.count <- t.count + 1;
  >     Printf.printf "  ALERT #%d: %s\n" t.count msg
  > end
  > module Filter = struct
  >   module Make (L : sig type t val report : t -> string -> unit end) = struct
  >     type t = { logger : L.t }
  >     let data logger = { logger }
  >     let put t temp pressure =
  >       if temp > 100 then
  >         L.report t.logger (Printf.sprintf "Temp %d exceeds limit" temp);
  >       if pressure < 900 then
  >         L.report t.logger (Printf.sprintf "Pressure %d below min" pressure)
  >   end
  > end
  > module Sensor = struct
  >   module Make (F : sig type t val put : t -> int -> int -> unit end) = struct
  >     let connect filter = send_data := F.put filter; filter
  >   end
  > end
  > IMPL
  $ ofpp to-ml t.fpp >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module SensorActions = struct
  >   type ctx = {
  >     mutable idx : int;
  >     readings : (int * int) array;
  >   }
  >   let sample ctx =
  >     let temp, pressure = ctx.readings.(ctx.idx) in
  >     ctx.idx <- (ctx.idx + 1) mod Array.length ctx.readings;
  >     !send_data temp pressure
  > end
  > module Fsm = SensorFsm.Make (SensorActions)
  > let () =
  >   let filter = Lazy.force Pipeline.data in
  >   let ctx : SensorActions.ctx =
  >     { idx = 0;
  >       readings = [|
  >         (25, 1013);
  >         (150, 1000);
  >         (30, 850);
  >         (200, 800);
  >       |] }
  >   in
  >   let fsm = Fsm.create ctx in
  >   let fsm = Fsm.step fsm SensorFsm.Tick in
  >   let fsm = Fsm.step fsm SensorFsm.Tick in
  >   let fsm = Fsm.step fsm SensorFsm.Tick in
  >   let fsm = Fsm.step fsm SensorFsm.Tick in
  >   let fsm = Fsm.step fsm SensorFsm.Shutdown in
  >   assert (Fsm.state fsm = SensorFsm.State SensorFsm.Off);
  >   assert (filter.Pipeline.Filter.logger.Logger.count = 4);
  >   print_endline "pipeline: OK"
  > IMPL
  $ compile && run && echo "pipeline_compile: OK"
    ALERT #1: Temp 150 exceeds limit
    ALERT #2: Pressure 850 below min
    ALERT #3: Temp 200 exceeds limit
    ALERT #4: Pressure 800 below min
  pipeline: OK
  pipeline_compile: OK

The interface of a unikernel compiles on its own: it declares the type of
each value that a group binding returns, here that of b
  $ cat > exports.fpp <<EOF
  > port P
  > passive component A { async input port connect: P }
  > passive component B { output port a: P }
  > instance a: A base id 0x100
  > instance b: B base id 0x200
  > topology T {
  >   instance a
  >   instance b
  >   connections Start { b.a -> a.connect }
  > }
  > EOF
  $ ofpp to-ml --topologies T exports.fpp
  $ mkdir exports && cp main.mli exports/
  $ echo "type 'a t = 'a" > exports/lwt.ml
  $ ocamlopt -c exports/lwt.ml exports/main.mli -I exports
