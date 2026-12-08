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
