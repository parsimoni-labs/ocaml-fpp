to-ml generates code for state machines that pass the checks of ofpp
check: one with an error is reported, and nothing is written, rather than
code with placeholders.

A typed action needs a value, which no signal gives here.

  $ cat > typed.fpp <<EOF
  > state machine Typed {
  >   action a: U32
  >   signal s
  >   initial enter A
  >   state A { on s enter B }
  >   state B { entry do { a } }
  > }
  > EOF
  $ ofpp to-ml -o typed.ml typed.fpp
  ✗ typed.fpp:6:24: error in SM 'Typed': typed action 'a' (U32) used in untyped context
  [1]
  $ test -e typed.ml
  [1]

A state machine with a body and no initial transition has no first state.

  $ cat > empty.fpp <<EOF
  > state machine Empty { signal s }
  > EOF
  $ ofpp to-ml empty.fpp
  ✗ empty.fpp:1:1: error in SM 'Empty': state machine must have initial transition
  [1]

A type that the enclosing module defines is in scope, as in ofpp check.

  $ cat > scoped.fpp <<EOF
  > module M {
  >   struct T { x: U32 }
  >   state machine S {
  >     action a: T
  >     signal s: T
  >     initial enter A
  >     state A { on s do { a } }
  >   }
  > }
  > EOF
  $ ofpp to-ml scoped.fpp | grep -c 'A.a t.ctx'
  1

A state machine of a component is generated with those of the modules.

  $ cat > component.fpp <<EOF
  > module M {
  >   state machine A { initial enter X; state X }
  > }
  > passive component C {
  >   state machine S { initial enter Y; state Y }
  > }
  > EOF
  $ ofpp to-ml component.fpp | grep '^module [A-Z]* = struct'
  module A = struct
  module S = struct

Only the selected state machine is checked.

  $ cat typed.fpp > both.fpp
  $ cat >> both.fpp <<EOF
  > state machine Fine { initial enter S; state S }
  > EOF
  $ ofpp to-ml --sm Fine both.fpp | grep -c 'State S'
  1
  $ ofpp to-ml both.fpp
  ✗ both.fpp:6:24: error in SM 'Typed': typed action 'a' (U32) used in untyped context
  [1]

The definitions of a state machine are checked as ofpp check checks them,
in its enclosing scopes: an undefined constant in a constant of the state
machine, and an undefined type in a struct that it defines.

  $ cat > constant.fpp <<EOF
  > state machine C {
  >   constant k = undefined_k
  >   initial enter A
  >   state A
  > }
  > EOF
  $ ofpp to-ml -o constant.ml constant.fpp
  ✗ constant.fpp:2:16: error in SM 'C': undefined constant 'undefined_k'
  [1]
  $ test -e constant.ml
  [1]
  $ cat > struct.fpp <<EOF
  > module M {
  >   state machine S {
  >     struct T { x: Missing }
  >     initial enter A
  >     state A
  >   }
  > }
  > EOF
  $ ofpp to-ml struct.fpp
  ✗ struct.fpp:3:19: error in SM 'S': undefined type 'Missing'
  [1]

Two leaf states, two choices, or a leaf state and a type, that are spelt the
same in OCaml are an error: A_X and the path A.X of the leaf X in A, Idle and
the enum Idle, State and the type of states, a_c and the path A.c of the
choice c in A
  $ cat > clash.fpp <<EOF
  > state machine M {
  >   enum Idle { ON, OFF }
  >   guard g
  >   signal s
  >   initial enter A
  >   state A {
  >     initial enter c
  >     choice c { if g enter X else enter Y }
  >     state X { on s enter A_X }
  >     state Y { on s enter a_c }
  >   }
  >   state B {
  >     initial enter c
  >     choice c { if g enter X else enter X }
  >     state X { on s enter Idle }
  >   }
  >   choice a_c { if g enter A_X else enter B }
  >   state A_X { on s enter State }
  >   state Idle { on s enter A }
  >   state State { on s enter Idle }
  > }
  > EOF
  $ ofpp to-ml -o clash.ml clash.fpp
  ✗ clash.fpp:18:9: error in SM 'M': state 'A.X' and state 'A_X' have the same OCaml constructor A_X
  ✗ clash.fpp:20:9: error in SM 'M': state 'State' has the OCaml type name state, which the generated module defines
  ✗ clash.fpp:2:8: error in SM 'M': state 'Idle' and type 'Idle' have the same OCaml type name idle
  ✗ clash.fpp:17:10: error in SM 'M': choice 'A.c' and choice 'a_c' have the same OCaml function enter_a_c
  [1]
  $ test -e clash.ml
  [1]

Two signals, two actions, two guards, two constants of an enum or two
fields of a struct that are spelt the same in OCaml are an error, as is a
signal or a constant whose name is not capitalised in OCaml, and a typed
signal whose value is spelt as the machine t that its transitions read:
S and s, do_it and doIt, G and g, A_B and a_b, x_y and xY, _s and _a, t
  $ cat > names.fpp <<EOF
  > state machine M {
  >   action doIt
  >   action do_it
  >   guard g
  >   guard G
  >   signal s
  >   signal S
  >   signal _s
  >   signal t: U32
  >   enum E { A_B, a_b, _a }
  >   struct P { xY: U32, x_y: U32 }
  >   initial enter A
  >   state A {
  >     on s if g do { doIt, do_it } enter A
  >     on S if G enter A
  >     on _s enter A
  >     on t enter A
  >   }
  > }
  > EOF
  $ ofpp to-ml -o names.ml names.fpp
  ✗ names.fpp:8:10: error in SM 'M': signal '_s' has no OCaml constructor: _s is not capitalised
  ✗ names.fpp:7:10: error in SM 'M': signal 's' and signal 'S' have the same OCaml constructor S
  ✗ names.fpp:9:10: error in SM 'M': signal 't' has the OCaml variable t, which the generated module defines
  ✗ names.fpp:10:22: error in SM 'M': constant 'E._a' has no OCaml constructor: _A is not capitalised
  ✗ names.fpp:10:17: error in SM 'M': constant 'E.A_B' and constant 'E.a_b' have the same OCaml constructor A_B
  ✗ names.fpp:11:23: error in SM 'M': field 'P.xY' and field 'P.x_y' have the same OCaml field x_y
  ✗ names.fpp:3:10: error in SM 'M': action 'doIt' and action 'do_it' have the same OCaml value do_it
  ✗ names.fpp:5:9: error in SM 'M': guard 'g' and guard 'G' have the same OCaml value g
  [1]
  $ test -e names.ml
  [1]
