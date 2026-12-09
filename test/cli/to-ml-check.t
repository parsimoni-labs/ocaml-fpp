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
