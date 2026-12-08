The OCaml generated from a state machine runs the actions of each transition
in the order of the FPP specification: the exit actions of the states that it
leaves, innermost first, then its own actions, then the entry actions of the
states that it enters, outermost first, each state with substates followed by
the actions of its initial transition. Each action prints its name.

  $ compile() { local out; out=$(ocamlopt -w -23-32 sm.ml -o sm.exe 2>&1); local rc=$?; [ -n "$out" ] && printf '%s\n' "$out"; return $rc; }
  $ run() { ./sm.exe 2>&1; }
  $ actions() { echo 'module A = struct'; echo '  type ctx = unit'; for a in "$@"; do echo "  let $a () = print_endline \"$a\""; done; echo 'end'; }
  $ guards() { echo 'module G = struct'; echo '  type ctx = unit'; echo '  let flag = ref true'; for g in "$@"; do echo "  let $g () = !flag"; done; echo 'end'; }

Entering a state with substates runs its entry actions, then the actions of its
initial transition, at each level down to a leaf, from a transition and from
the initial transition of the state machine through a choice
  $ cat > t.fpp <<EOF
  > state machine M {
  >   action init
  >   action enter_a
  >   action init_a
  >   action enter_b
  >   action init_b
  >   action enter_c
  >   action go
  >   guard g
  >   signal s
  >   initial do { init } enter J
  >   choice J { if g enter X else enter A }
  >   state X { on s do { go } enter A }
  >   state A {
  >     entry do { enter_a }
  >     initial do { init_a } enter B
  >     state B {
  >       entry do { enter_b }
  >       initial do { init_b } enter C
  >       state C { entry do { enter_c } }
  >     }
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ actions init enter_a init_a enter_b init_b enter_c go >> sm.ml
  $ guards g >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module M = Make (A) (G)
  > let () =
  >   print_endline "-- create";
  >   let m = M.create () in
  >   assert (M.state m = State X);
  >   print_endline "-- s";
  >   let m = M.step m S in
  >   assert (M.state m = State C);
  >   G.flag := false;
  >   print_endline "-- create";
  >   let m = M.create () in
  >   assert (M.state m = State C)
  > IMPL
  $ compile && run
  -- create
  init
  -- s
  go
  enter_a
  init_a
  enter_b
  init_b
  enter_c
  -- create
  init
  enter_a
  init_a
  enter_b
  init_b
  enter_c

A transition exits the states below the lowest common ancestor of its source
and its target, and enters those down to its target; the ancestor O is neither
exited nor entered
  $ cat > t.fpp <<EOF
  > state machine M {
  >   action enter_o
  >   action exit_o
  >   action exit_a
  >   action exit_b
  >   action exit_c
  >   action enter_d
  >   action enter_e
  >   action enter_f
  >   action t
  >   signal s
  >   initial enter O
  >   state O {
  >     entry do { enter_o }
  >     exit do { exit_o }
  >     initial enter A
  >     state A {
  >       exit do { exit_a }
  >       initial enter B
  >       state B {
  >         exit do { exit_b }
  >         initial enter C
  >         state C {
  >           exit do { exit_c }
  >           on s do { t } enter D.E.F
  >         }
  >       }
  >     }
  >     state D {
  >       entry do { enter_d }
  >       initial enter E
  >       state E {
  >         entry do { enter_e }
  >         initial enter G
  >         state G
  >         state F { entry do { enter_f }; on s enter D }
  >       }
  >     }
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ actions enter_o exit_o exit_a exit_b exit_c enter_d enter_e enter_f t >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module M = Make (A)
  > let () =
  >   print_endline "-- create";
  >   let m = M.create () in
  >   assert (M.state m = State C);
  >   print_endline "-- s";
  >   let m = M.step m S in
  >   assert (M.state m = State F)
  > IMPL
  $ compile && run
  -- create
  enter_o
  -- s
  exit_c
  exit_b
  exit_a
  t
  enter_d
  enter_e
  enter_f

A transition from a state to itself exits and enters it, but not its parent; an
internal transition exits nothing; a transition whose guard is false does
nothing
  $ cat > t.fpp <<EOF
  > state machine M {
  >   action enter_p
  >   action exit_p
  >   action enter_s
  >   action exit_s
  >   action t
  >   guard g
  >   signal again
  >   signal stay
  >   signal blocked
  >   initial enter P
  >   state P {
  >     entry do { enter_p }
  >     exit do { exit_p }
  >     initial enter S
  >     state S {
  >       entry do { enter_s }
  >       exit do { exit_s }
  >       on again do { t } enter S
  >       on stay do { t }
  >       on blocked if g do { t } enter S
  >     }
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ actions enter_p exit_p enter_s exit_s t >> sm.ml
  $ guards g >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module M = Make (A) (G)
  > let () =
  >   G.flag := false;
  >   print_endline "-- create";
  >   let m = M.create () in
  >   print_endline "-- again";
  >   let m = M.step m Again in
  >   print_endline "-- stay";
  >   let m = M.step m Stay in
  >   print_endline "-- blocked";
  >   let m = M.step m Blocked in
  >   assert (M.state m = State S)
  > IMPL
  $ compile && run
  -- create
  enter_p
  enter_s
  -- again
  exit_s
  t
  enter_s
  -- stay
  t
  -- blocked

A transition to an ancestor exits it and enters it again, through its initial
transition
  $ cat > t.fpp <<EOF
  > state machine M {
  >   action enter_p
  >   action exit_p
  >   action init_p
  >   action enter_s
  >   action exit_s
  >   action t
  >   signal up
  >   initial enter P
  >   state P {
  >     entry do { enter_p }
  >     exit do { exit_p }
  >     initial do { init_p } enter S
  >     state S {
  >       entry do { enter_s }
  >       exit do { exit_s }
  >       on up do { t } enter P
  >     }
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ actions enter_p exit_p init_p enter_s exit_s t >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module M = Make (A)
  > let () =
  >   print_endline "-- create";
  >   let m = M.create () in
  >   print_endline "-- up";
  >   let m = M.step m Up in
  >   assert (M.state m = State S)
  > IMPL
  $ compile && run
  -- create
  enter_p
  init_p
  enter_s
  -- up
  exit_s
  exit_p
  t
  enter_p
  init_p
  enter_s

A transition of a state to one of its descendants exits the leaf that it
starts from, not the state that it is written in, and enters each state around
its target; from the target itself, it exits and enters the target only
  $ cat > t.fpp <<EOF
  > state machine M {
  >   action enter_p
  >   action exit_p
  >   action enter_s
  >   action exit_s
  >   action enter_q
  >   action exit_q
  >   action enter_r
  >   action exit_r
  >   action t
  >   signal down
  >   signal back
  >   initial enter P
  >   state P {
  >     entry do { enter_p }
  >     exit do { exit_p }
  >     on down do { t } enter Q.R
  >     initial enter S
  >     state S {
  >       entry do { enter_s }
  >       exit do { exit_s }
  >     }
  >     state Q {
  >       entry do { enter_q }
  >       exit do { exit_q }
  >       initial enter U
  >       state U
  >       state R {
  >         entry do { enter_r }
  >         exit do { exit_r }
  >         on back enter Q
  >       }
  >     }
  >   }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ actions enter_p exit_p enter_s exit_s enter_q exit_q enter_r exit_r t >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module M = Make (A)
  > let () =
  >   print_endline "-- create";
  >   let m = M.create () in
  >   print_endline "-- down";
  >   let m = M.step m Down in
  >   assert (M.state m = State R);
  >   print_endline "-- down";
  >   let m = M.step m Down in
  >   assert (M.state m = State R)
  > IMPL
  $ compile && run
  -- create
  enter_p
  enter_s
  -- down
  exit_s
  t
  enter_q
  enter_r
  -- down
  exit_r
  t
  enter_r

Through a choice, each transition is taken from where it starts: the leaf
state to the choice, then the choice to its target. A choice in P that enters a
state in P exits nothing; one that enters a state outside P exits P
  $ cat > t.fpp <<EOF
  > state machine M {
  >   action enter_p
  >   action exit_p
  >   action enter_s
  >   action exit_s
  >   action enter_t
  >   action enter_u
  >   action t1
  >   action t2
  >   action t3
  >   guard g
  >   signal c
  >   initial enter P
  >   state P {
  >     entry do { enter_p }
  >     exit do { exit_p }
  >     initial enter S
  >     state S {
  >       entry do { enter_s }
  >       exit do { exit_s }
  >       on c do { t1 } enter J
  >     }
  >     choice J { if g do { t2 } enter T else do { t3 } enter U }
  >     state T { entry do { enter_t }; on c enter S }
  >   }
  >   state U { entry do { enter_u } }
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ actions enter_p exit_p enter_s exit_s enter_t enter_u t1 t2 t3 >> sm.ml
  $ guards g >> sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module M = Make (A) (G)
  > let () =
  >   print_endline "-- create";
  >   let m = M.create () in
  >   print_endline "-- c";
  >   let m = M.step m C in
  >   assert (M.state m = State T);
  >   print_endline "-- c";
  >   let m = M.step m C in
  >   G.flag := false;
  >   print_endline "-- c";
  >   let m = M.step m C in
  >   assert (M.state m = State U)
  > IMPL
  $ compile && run
  -- create
  enter_p
  enter_s
  -- c
  exit_s
  t1
  t2
  enter_t
  -- c
  enter_s
  -- c
  exit_s
  t1
  exit_p
  t3
  enter_u

A choice that enters a choice which uses the value of the signal passes the
value on
  $ cat > t.fpp <<EOF
  > state machine M {
  >   action note : U32
  >   guard ready
  >   guard small : U32
  >   signal s : U32
  >   initial enter S
  >   state S { on s enter C1 }
  >   choice C1 { if ready enter C2 else enter S }
  >   choice C2 { if small do { note } enter T else enter S }
  >   state T
  > }
  > EOF
  $ ofpp to-ml t.fpp > sm.ml
  $ cat >> sm.ml <<'IMPL'
  > module A = struct
  >   type ctx = unit
  >   let note () v = Printf.printf "note %ld\n" v
  > end
  > module G = struct
  >   type ctx = unit
  >   let ready () = true
  >   let small () v = v < 10l
  > end
  > module M = Make (A) (G)
  > let () =
  >   let m = M.create () in
  >   let m = M.step m (S 3l) in
  >   assert (M.state m = State T)
  > IMPL
  $ compile && run
  note 3
