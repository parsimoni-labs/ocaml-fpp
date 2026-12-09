(** Tests for {!Check_core}: error-level checks.

    Name redefinition, initial transitions, undefined references, duplicate
    signal transitions, reachability, choice cycles, and contextual hints. *)

open Test_helpers

(* {1 Name redefinition} *)

let test_dup_action () =
  expect_error ~substr:"redefinition of symbol"
    {|
    state machine M { action a; action a }
  |}

let test_dup_guard () =
  expect_error ~substr:"redefinition of symbol"
    {|
    state machine M { guard g; guard g }
  |}

let test_dup_signal () =
  expect_error ~substr:"redefinition of symbol"
    {|
    state machine M { signal s; signal s }
  |}

let test_dup_state () =
  expect_error ~substr:"redefinition of symbol"
    {|
    state machine M { state S; state S }
  |}

let test_dup_choice () =
  expect_error ~substr:"redefinition of symbol"
    {|
    state machine M {
      guard g
      state S
      choice C { if g enter S else enter S }
      choice C { if g enter S else enter S }
    }
  |}

(* Spec: states and choices reside in the same name group. *)
let test_dup_state_choice () =
  expect_error ~substr:"redefinition of symbol 'S'"
    {|
    state machine M {
      guard g
      initial enter S
      state S
      choice S { if g enter S else enter S }
    }
  |};
  expect_error ~substr:"redefinition of symbol 'T'"
    {|
    state machine M {
      guard g
      initial enter S
      state S {
        initial enter T
        choice T { if g enter T else enter T }
        state T
      }
    }
  |}

let test_dup_constant () =
  expect_error ~substr:"redefinition of symbol"
    {|
    state machine SM { constant c = 0; constant c = 1 }
  |}

(* A state machine defines the enum State of its states. *)
let test_dup_state_enum () =
  expect_error ~substr:"redefinition of symbol 'State'"
    {|
    state machine M { initial enter S; state S; type State = U32 }
  |};
  expect_error ~substr:"redefinition of symbol 'State'"
    {|
    state machine M { initial enter S; state S; constant State = 0 }
  |};
  expect_no_errors
    {|
    state machine M { initial enter State; state State }
  |}

let test_no_dup_ok () =
  expect_no_errors
    {|
    state machine M {
      action a
      guard g
      signal s
      state S
      initial enter S
    }
  |}

(* {1 Initial transitions} *)

let test_sm_no_initial () =
  expect_error ~substr:"state machine must have initial transition"
    {|
    state machine M { state S }
  |}

let test_sm_multiple_initial () =
  expect_error
    ~substr:"state machine has 2 initial transitions; only one is allowed"
    {|
    state machine M {
      initial enter S
      initial enter T
      state S
      state T
    }
  |}

let test_sm_empty_ok () =
  expect_error ~substr:"state machine must have initial transition"
    {| state machine M { } |}

let test_state_no_initial () =
  expect_error ~substr:"state 'S' with substates must have initial transition"
    {|
    state machine M {
      initial enter S
      state S { state T }
    }
  |}

let test_state_multiple_initial () =
  expect_error ~substr:"initial transitions; only one is allowed"
    {|
    state machine M {
      initial enter S
      state S {
        initial enter T
        initial enter U
        state T
        state U
      }
    }
  |}

let test_state_initial_ok () =
  expect_no_errors
    {|
    state machine M {
      initial enter S
      state S {
        initial enter T
        state T
      }
    }
  |}

(* {1 Undefined references} *)

let test_undef_action () =
  expect_error ~substr:"undefined action 'a'"
    {|
    state machine M {
      state S
      initial do { a } enter S
    }
  |}

let test_undef_guard () =
  expect_error ~substr:"undefined guard 'g'"
    {|
    state machine M {
      state S
      initial enter C
      choice C { if g enter S else enter S }
    }
  |}

let test_undef_signal () =
  expect_error ~substr:"undefined signal 's'"
    {|
    state machine M {
      initial enter S
      state S { on s enter S }
    }
  |}

let test_undef_state () =
  expect_error ~substr:"undefined state or choice 'S'"
    {|
    state machine M { initial enter S }
  |}

let test_undef_choice () =
  expect_error ~substr:"undefined state or choice 'C'"
    {|
    state machine M {
      state S
      initial enter C
    }
  |}

let test_undef_qualified_state () =
  expect_error ~substr:"undefined state or choice 'Z'"
    {|
    state machine M {
      signal go
      initial enter A
      state A {
        initial enter X
        state X { on go enter A.Z }
      }
    }
  |}

(* The first name of a qualified target is the innermost state of that name:
   [A.B] is looked up in [S.A], which has no [B]. *)
(* An undefined target is reported at its first name that names no state or
   choice, as fpp-check reports it, and by that name. *)
let test_undef_target_at () =
  let at target =
    List.map
      (fun (d : Fpp.Check.diagnostic) -> (d.loc.line, d.loc.col, d.msg))
      (Fmt.kstr errors
         "state machine M {\n\
         \  signal go\n\
         \  initial enter A\n\
         \  state A {\n\
         \    initial enter X\n\
         \    state X { on go enter %s }\n\
         \  }\n\
          }"
         target)
  in
  let check target expected =
    Alcotest.(check (list (triple int int string))) target expected (at target)
  in
  check "A.Z" [ (6, 29, "undefined state or choice 'Z'") ];
  check "Q.Z" [ (6, 27, "undefined state or choice 'Q'") ];
  check ".Q" [ (6, 27, "undefined state or choice 'Q'") ]

let test_undef_qualified_inner () =
  expect_error ~substr:"undefined state or choice 'B'"
    {|
    state machine M {
      signal go
      initial enter S
      state S {
        initial enter A
        state A { on go enter A.B }
      }
      state A {
        initial enter B
        state B
      }
    }
  |}

let test_nested_undef_action () =
  expect_error ~substr:"undefined action 'a'"
    {|
    state machine M {
      initial enter S
      state S {
        initial do { a } enter T
        state T
      }
    }
  |}

let test_nested_undef_guard () =
  expect_error ~substr:"undefined guard 'g'"
    {|
    state machine M {
      initial enter S
      state S {
        initial enter C
        choice C { if g enter S else enter S }
      }
    }
  |}

let test_refs_ok () =
  expect_no_errors
    {|
    state machine M {
      action a
      guard g
      signal s
      state S { on s enter S }
      initial enter S
    }
  |}

(* {1 Duplicate signal transitions} *)

let test_dup_signal_trans () =
  expect_error ~substr:"duplicate transition on signal"
    {|
    state machine M {
      signal s
      initial enter S
      state S {
        on s enter S
        on s enter S
      }
    }
  |}

let test_dup_signal_nested () =
  expect_error ~substr:"duplicate transition on signal"
    {|
    state machine M {
      signal s
      initial enter S
      state S {
        initial enter T
        state T {
          on s enter T
          on s enter T
        }
      }
    }
  |}

(* {1 Reachability} *)

let test_unreachable_state () =
  expect_error ~substr:"unreachable state 'T'"
    {|
    state machine M {
      signal s
      initial enter S
      state S
      state T
    }
  |}

let test_unreachable_choice () =
  expect_error ~substr:"unreachable choice 'C'"
    {|
    state machine M {
      guard g
      signal s
      initial enter S
      state S
      choice C { if g enter S else enter S }
    }
  |}

(* A choice reached through the state that holds it, as in FppTest's
   ChoiceToChoice *)
let test_reachable_qualified_choice () =
  expect_no_errors
    {|
    state machine M {
      signal s
      guard g
      initial enter S1
      state S1 {
        choice C1 { if g enter S2 else enter S2.C2 }
        on s enter C1
      }
      state S2 {
        initial enter S3
        choice C2 { if g enter S3 else enter S4 }
        state S3
        state S4
      }
    }
  |}

(* The inner [T] is reached, not the outer one *)
let test_unreachable_shadowed_state () =
  expect_error ~substr:"unreachable state 'T'"
    {|
    state machine M {
      initial enter S
      state S {
        initial enter T
        state T
      }
      state T
    }
  |}

let test_reachable_ok () =
  expect_no_errors
    {|
    state machine M {
      guard g
      signal s
      initial enter S
      state S {
        on s enter C
        choice C { if g enter S1 else enter S2 }
      }
      state S1 { on s enter S }
      state S2
    }
  |}

(* {1 Choice cycles} *)

let test_choice_cycle () =
  expect_error ~substr:"part of a cycle"
    {|
    state machine M {
      guard g
      initial enter C1
      choice C1 { if g enter S else enter C2 }
      choice C2 { if g enter S else enter C1 }
      state S
    }
  |}

(* A cycle is reported once, however many of its transitions close it. *)
let test_choice_cycle_once () =
  let cycles =
    errors
      {|
      state machine M {
        guard g
        initial enter C
        choice C { if g enter C else enter C }
      }
    |}
    |> List.filter (fun (d : Fpp.Check.diagnostic) ->
        msg_contains ~substr:"part of a cycle" d.msg)
  in
  Alcotest.(check int) "one cycle" 1 (List.length cycles)

let test_cycle_ok () =
  expect_no_errors
    {|
    state machine M {
      guard g
      signal s
      initial enter S
      state S {
        on s enter C
        choice C { if g enter S1 else enter S2 }
      }
      state S1 { on s enter S }
      state S2
    }
  |}

(* {1 Contextual hints} *)

let test_undef_action_hint_guard () =
  expect_error ~substr:"a guard 'g' exists"
    {|
    state machine M {
      guard g
      state S
      initial do { g } enter S
    }
  |}

let test_undef_guard_hint_action () =
  expect_error ~substr:"an action 'a' exists"
    {|
    state machine M {
      action a
      state S
      initial enter C
      choice C { if a enter S else enter S }
    }
  |}

let test_undef_signal_hint_state () =
  expect_error ~substr:"a state 's' exists"
    {|
    state machine M {
      initial enter S
      state S { on s enter S }
      state s
    }
  |}

(* {1 Suite} *)

let test_typed_action () =
  expect_no_errors
    {|
    module M {
      type T
      state machine S {
        action a: T
        guard g: T
        signal s: T
        initial enter A
        state A { on s if g do { a } enter C }
        state B { on s enter C }
        choice C { if g enter A else enter B }
      }
    }
  |}

(* Any string type converts to any other, as in FppTest's BasicString and
   BasicGuardString *)
let test_string_conversion () =
  expect_no_errors
    {|
    type FwSizeStoreType = U16
    constant FW_FIXED_LENGTH_STRING_SIZE = 80
    state machine M {
      type S = string size 10
      action a: string
      action b: string size 20
      action c: S
      guard g: string
      signal s: string size 200
      initial enter A
      state A { on s if g do { a, b, c } enter A }
    }
  |}

let test_component_state_machine () =
  expect_error ~substr:"undefined action"
    {|
    module M { struct T { x: U32 } }
    module M {
      passive component C {
        type U
        state machine S {
          signal s: T
          signal u: U
          initial enter A
          state A { on s do { missing } }
        }
      }
    }
  |}

let test_component_state_machine_types () =
  expect_no_errors
    {|
    module M { struct T { x: U32 } }
    module M {
      passive component C {
        type U
        state machine S {
          action a: T
          action b: U
          signal s: T
          signal u: U
          initial enter A
          state A {
            on s do { a }
            on u do { b }
          }
        }
      }
    }
  |}

let test_module_alias_action () =
  expect_no_errors
    {|
    module M {
      type T = U32
      state machine S {
        action a: T
        signal s: U32
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

let test_module_alias_nested () =
  expect_no_errors
    {|
    module M {
      type T = U32
      type V = T
      module N {
        passive component C {
          type W = V
          state machine S {
            action a: W
            guard g: V
            signal s: U32
            initial enter A
            state A { on s if g do { a } }
          }
        }
      }
    }
  |}

let test_alias_of_alias () =
  expect_no_errors
    {|
    state machine S {
      type T = U32
      type V = T
      action a: V
      signal s: U32
      initial enter A
      state A { on s do { a } }
    }
  |}

let test_module_alias_mismatch () =
  expect_error ~substr:"does not match context type"
    {|
    module M {
      type T = U32
      state machine S {
        action a: T
        signal s: F32
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

let test_module_alias_shadowed () =
  expect_error ~substr:"does not match context type"
    {|
    module M {
      type T = U32
      passive component C {
        struct T { x: U32 }
        state machine S {
          action a: T
          signal s: U32
          initial enter A
          state A { on s do { a } }
        }
      }
    }
  |}

let test_module_alias_shadowed_in_sm () =
  expect_error ~substr:"does not match context type"
    {|
    module M {
      type T = U32
      state machine S {
        struct T { x: U32 }
        action a: T
        signal s: U32
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

let test_qualified_alias () =
  expect_no_errors
    {|
    module M {
      type T = U32
      state machine S {
        action a: M.T
        signal s: U32
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

let test_qualified_alias_nested () =
  expect_no_errors
    {|
    module M {
      type T = U32
      module N {
        type V = M.T
        passive component C {
          state machine S {
            action a: M.T
            guard g: V
            signal s: U32
            initial enter A
            state A { on s if g do { a } }
          }
        }
      }
    }
  |}

let test_qualified_undefined () =
  expect_error ~substr:"M.X"
    {|
    module M {
      type T = U32
      state machine S {
        action a: M.X
        signal s: U32
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

let test_qualified_mismatch () =
  expect_error ~substr:"does not match context type"
    {|
    module M {
      type T = U32
      state machine S {
        action a: M.T
        signal s: F32
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

let test_qualified_not_a_type () =
  expect_error ~substr:"undefined type 'K'"
    {|
    module M {
      constant K = 1
      state machine S {
        action a: M.K
        signal s: M.K
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

(* A component is a scope of its types, as a module is. *)
let test_component_qualified_alias () =
  expect_no_errors
    {|
    passive component C {
      type T = U32
      state machine S {
        action a: C.T
        signal s: U32
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

let test_component_qualified_alias_in_module () =
  expect_no_errors
    {|
    module M {
      passive component C {
        type T = U32
      }
      state machine S {
        action a: M.C.T
        signal s: C.T
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

(* One type spelled in two ways, from the state machine, is one type. *)
let sm_with ~defs ~action ~signal =
  Fmt.str
    {|
    module M {
      %s
      state machine Sm {
        action a: %s
        signal s: %s
        initial enter A
        state A { on s do { a } }
      }
    }
  |}
    defs action signal

(* The data of a signal reaches an action of a compatible type, by the rule of
   fpp-check for state machines, not by the conversion of values: the same
   type, or once aliases are followed a wider integer type of the same
   signedness, a wider float type or a string type. An alias of an enum, a
   struct or bool is another type than the one it names. *)
let test_compatible_types () =
  let defs =
    "type T = U8\n\
    \ enum E { X }\n\
    \ type F = E\n\
    \ struct S { x: U8 }\n\
    \ type R = S\n\
    \ type B = bool"
  in
  let sm signal action = sm_with ~defs ~action ~signal in
  List.iter
    (fun (signal, action) -> expect_no_errors (sm signal action))
    [
      ("U8", "U16");
      ("I8", "I64");
      ("F32", "F64");
      ("T", "U16");
      ("U8", "T");
      ("E", "E");
      ("F", "F");
      ("S", "S");
    ];
  List.iter
    (fun (signal, action) ->
      expect_error ~substr:"does not match context type" (sm signal action))
    [
      ("U8", "I16");
      ("U16", "U8");
      ("U32", "F32");
      ("E", "U32");
      ("F", "E");
      ("E", "F");
      ("R", "S");
      ("B", "bool");
      ("bool", "B");
    ];
  expect_error ~substr:"incompatible types at choice 'C'"
    {|
    enum E { X }
    type F = E
    state machine Sm {
      signal s: E
      signal t: F
      guard g
      choice C { if g enter A else enter A }
      initial enter A
      state A { on s enter C
                on t enter C }
    }
  |}

let test_type_spelled_two_ways () =
  let struct_p = "struct P { x: U32 }" in
  expect_no_errors (sm_with ~defs:struct_p ~action:"M.P" ~signal:"P");
  expect_no_errors (sm_with ~defs:struct_p ~action:"P" ~signal:"M.P");
  expect_no_errors
    (sm_with ~defs:"passive component C { struct P { x: U32 } }" ~action:"C.P"
       ~signal:"M.C.P")

let test_sm_type_spelled_two_ways () =
  expect_no_errors
    {|
    module M {
      state machine Sm {
        struct P { y: U32 }
        action a: Sm.P
        guard g: M.Sm.P
        signal s: P
        initial enter A
        state A { on s if g do { a } }
      }
    }
  |}

let test_types_with_one_name () =
  expect_error ~substr:"does not match context type"
    (sm_with ~defs:"struct P { x: U32 }\n module N { struct P { x: U32 } }"
       ~action:"N.P" ~signal:"P");
  expect_error ~substr:"does not match context type"
    {|
    module M {
      struct P { x: U32 }
      state machine Sm {
        struct P { y: U32 }
        action a: M.P
        signal s: P
        initial enter A
        state A { on s do { a } }
      }
    }
  |}

(* [Fpp.Check.state_machines] reports an error about the whole of a state
   machine at its definition, as [Fpp.Check.run] does. *)
let test_state_machine_at_definition () =
  let tu = parse "@ doc\nstate machine M {\n  state S\n}\n" in
  let at ds =
    List.filter_map
      (fun (d : Fpp.Check.diagnostic) ->
        if msg_contains ~substr:"initial transition" d.msg then
          Some (d.loc.line, d.loc.col)
        else None)
      ds
  in
  Alcotest.(check (list (pair int int)))
    "at the definition"
    [ (2, 1) ]
    (at (Fpp.Check.state_machines Fpp.Check.default tu [ "M" ]))

(* [Fpp.Check.state_machines] resolves the names of a state machine in its
   enclosing module, as [Fpp.Check.run] does. *)
let test_state_machine_in_scope () =
  let src =
    {|
    module M {
      struct T { x: U32 }
      state machine S {
        signal s: T
        initial enter A
        state A { on s enter A }
      }
    }
  |}
  in
  let errors =
    List.filter_map
      (fun (d : Fpp.Check.diagnostic) ->
        if d.severity = `Error then Some d.msg else None)
      (Fpp.Check.state_machines Fpp.Check.default (parse src) [ "S" ])
  in
  Alcotest.(check (list string)) "no errors" [] errors

(* [Fpp.Check.state_machines] reports the errors of the definitions of a state
   machine, in source order, and none of its enclosing scopes, as
   [Fpp.Check.run] does. *)
let test_state_machine_definitions () =
  let src =
    {|
    constant outside = undefined_outside
    module M {
      state machine S {
        constant k = undefined_k
        struct T { x: Missing }
        initial enter A
        state A
      }
    }
  |}
  in
  let errors =
    List.filter_map
      (fun (d : Fpp.Check.diagnostic) ->
        if d.severity = `Error then Some d.msg else None)
      (Fpp.Check.state_machines Fpp.Check.default (parse src) [ "S" ])
  in
  Alcotest.(check (list string))
    "its definitions"
    [ "undefined constant 'undefined_k'"; "undefined type 'Missing'" ]
    errors

(* A repeat is an error at each later one, which names the first with the word
   of fpp-check. *)
let test_duplicates () =
  Alcotest.(check (list string))
    "errors"
    [
      "3:3: redefinition of symbol 'a' (previous definition at <string>:2:3)";
      "4:3: redefinition of symbol 'a' (previous definition at <string>:2:3)";
      "9:8: duplicate transition on signal 's' in state 'S' (previous use at \
       <string>:8:8)";
      "10:8: duplicate transition on signal 's' in state 'S' (previous use at \
       <string>:8:8)";
    ]
    (error_lines
       {|state machine M {
  action a
  action a
  action a
  signal s
  initial enter S
  state S {
    on s enter S
    on s enter S
    on s enter S
  }
}
|})

let suite =
  ( "check_core",
    [
      Alcotest.test_case "duplicates" `Quick test_duplicates;
      Alcotest.test_case "dup_action" `Quick test_dup_action;
      Alcotest.test_case "dup_guard" `Quick test_dup_guard;
      Alcotest.test_case "dup_signal" `Quick test_dup_signal;
      Alcotest.test_case "dup_state" `Quick test_dup_state;
      Alcotest.test_case "dup_choice" `Quick test_dup_choice;
      Alcotest.test_case "dup_state_choice" `Quick test_dup_state_choice;
      Alcotest.test_case "dup_state_enum" `Quick test_dup_state_enum;
      Alcotest.test_case "dup_constant" `Quick test_dup_constant;
      Alcotest.test_case "no_dup_ok" `Quick test_no_dup_ok;
      Alcotest.test_case "sm_no_initial" `Quick test_sm_no_initial;
      Alcotest.test_case "sm_multiple_initial" `Quick test_sm_multiple_initial;
      Alcotest.test_case "sm_empty_ok" `Quick test_sm_empty_ok;
      Alcotest.test_case "state_no_initial" `Quick test_state_no_initial;
      Alcotest.test_case "state_multiple_initial" `Quick
        test_state_multiple_initial;
      Alcotest.test_case "state_initial_ok" `Quick test_state_initial_ok;
      Alcotest.test_case "undef_action" `Quick test_undef_action;
      Alcotest.test_case "undef_guard" `Quick test_undef_guard;
      Alcotest.test_case "undef_signal" `Quick test_undef_signal;
      Alcotest.test_case "undef_state" `Quick test_undef_state;
      Alcotest.test_case "undef_choice" `Quick test_undef_choice;
      Alcotest.test_case "undef_qualified_state" `Quick
        test_undef_qualified_state;
      Alcotest.test_case "undef_qualified_inner" `Quick
        test_undef_qualified_inner;
      Alcotest.test_case "undef_target_at" `Quick test_undef_target_at;
      Alcotest.test_case "nested_undef_action" `Quick test_nested_undef_action;
      Alcotest.test_case "nested_undef_guard" `Quick test_nested_undef_guard;
      Alcotest.test_case "refs_ok" `Quick test_refs_ok;
      Alcotest.test_case "dup_signal_trans" `Quick test_dup_signal_trans;
      Alcotest.test_case "dup_signal_nested" `Quick test_dup_signal_nested;
      Alcotest.test_case "unreachable_state" `Quick test_unreachable_state;
      Alcotest.test_case "unreachable_choice" `Quick test_unreachable_choice;
      Alcotest.test_case "reachable_ok" `Quick test_reachable_ok;
      Alcotest.test_case "reachable_qualified_choice" `Quick
        test_reachable_qualified_choice;
      Alcotest.test_case "unreachable_shadowed_state" `Quick
        test_unreachable_shadowed_state;
      Alcotest.test_case "choice_cycle" `Quick test_choice_cycle;
      Alcotest.test_case "choice_cycle_once" `Quick test_choice_cycle_once;
      Alcotest.test_case "cycle_ok" `Quick test_cycle_ok;
      Alcotest.test_case "undef_action_hint_guard" `Quick
        test_undef_action_hint_guard;
      Alcotest.test_case "undef_guard_hint_action" `Quick
        test_undef_guard_hint_action;
      Alcotest.test_case "undef_signal_hint_state" `Quick
        test_undef_signal_hint_state;
      Alcotest.test_case "typed_action" `Quick test_typed_action;
      Alcotest.test_case "string_conversion" `Quick test_string_conversion;
      Alcotest.test_case "component_state_machine" `Quick
        test_component_state_machine;
      Alcotest.test_case "component_state_machine_types" `Quick
        test_component_state_machine_types;
      Alcotest.test_case "module_alias_action" `Quick test_module_alias_action;
      Alcotest.test_case "module_alias_nested" `Quick test_module_alias_nested;
      Alcotest.test_case "alias_of_alias" `Quick test_alias_of_alias;
      Alcotest.test_case "module_alias_mismatch" `Quick
        test_module_alias_mismatch;
      Alcotest.test_case "module_alias_shadowed" `Quick
        test_module_alias_shadowed;
      Alcotest.test_case "module_alias_shadowed_in_sm" `Quick
        test_module_alias_shadowed_in_sm;
      Alcotest.test_case "qualified_alias" `Quick test_qualified_alias;
      Alcotest.test_case "qualified_alias_nested" `Quick
        test_qualified_alias_nested;
      Alcotest.test_case "qualified_undefined" `Quick test_qualified_undefined;
      Alcotest.test_case "qualified_mismatch" `Quick test_qualified_mismatch;
      Alcotest.test_case "qualified_not_a_type" `Quick test_qualified_not_a_type;
      Alcotest.test_case "component_qualified_alias" `Quick
        test_component_qualified_alias;
      Alcotest.test_case "component_qualified_alias_in_module" `Quick
        test_component_qualified_alias_in_module;
      Alcotest.test_case "compatible_types" `Quick test_compatible_types;
      Alcotest.test_case "type_spelled_two_ways" `Quick
        test_type_spelled_two_ways;
      Alcotest.test_case "sm_type_spelled_two_ways" `Quick
        test_sm_type_spelled_two_ways;
      Alcotest.test_case "types_with_one_name" `Quick test_types_with_one_name;
      Alcotest.test_case "state_machine_at_definition" `Quick
        test_state_machine_at_definition;
      Alcotest.test_case "state_machine_in_scope" `Quick
        test_state_machine_in_scope;
      Alcotest.test_case "state_machine_definitions" `Quick
        test_state_machine_definitions;
    ] )
