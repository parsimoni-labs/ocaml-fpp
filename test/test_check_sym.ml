(** Tests for {!Check_sym}: symbol dependency and cycle detection.

    Validates that circular constant/type dependencies are detected and that the
    dependency graph is built correctly. Derived from upstream [cycle/] tests.
*)

open Test_helpers

(* {1 Pass cases} *)

let test_linear_constant_chain () =
  expect_no_errors
    {|
    constant a = 1
    constant b = a
    constant c = b + 1
  |}

let test_module_qualified_constant () =
  expect_no_errors
    {|
    module M {
      constant a = 1
    }
    constant b = M.a
  |}

(* {1 Fail cases} *)

let test_two_constant_cycle () =
  expect_error ~substr:"cycle" {|
    constant a = b
    constant b = a
  |}

let test_three_constant_cycle () =
  expect_error ~substr:"cycle"
    {|
    constant a = b
    constant b = c
    constant c = a
  |}

let test_self_referencing_constant () =
  expect_error ~substr:"cycle" {|
    constant a = a
  |}

(* A name in a scope is the definition of that scope that shadows the one
   outside, and a cycle through it is a cycle. *)
let test_scoped_cycles () =
  List.iter
    (expect_error ~substr:"cycle")
    [
      "module M { constant a = b\n constant b = a }";
      "constant a = 0\n module M { constant a = a }";
      "struct S { x: U32 }\n module M { struct S { x: S } }";
      "passive component C { struct S { x: S } }";
      "state machine M { struct S { x: S }\n initial enter S1\n state S1 }";
    ]

(* The definition outside a scope that a name of it does not shadow. *)
let test_scoped_no_cycle () =
  expect_no_errors
    {|
    constant a = 0
    module M { constant b = a }
    struct S { x: U32 }
    passive component C { struct T { x: S } }
  |}

(* {1 Undefined type names} *)

(* [expect_undefined names s] checks that the errors of [s] report each name of
   [names] as undefined, once: the first name of a type that names nothing, as
   fpp-check reports it. *)
let expect_undefined names s =
  let msgs = List.map (fun (d : Fpp.Check.diagnostic) -> d.msg) (errors s) in
  let expected = List.map (Fmt.str "undefined type '%s'") names in
  Alcotest.(check (list string)) "errors" expected msgs

let test_undefined_type () =
  expect_undefined [ "X" ] {| struct S { x: X } |};
  expect_undefined [ "M" ] {| struct S { x: M.X } |};
  expect_undefined [ "X" ] {| module M { }; struct S { x: M.X } |};
  expect_undefined [ "X" ] {| module M { }; array A = [2] M.X |};
  expect_undefined [ "X" ] {| module M { }; type T = M.X |};
  expect_undefined [ "X" ] {| module M { }; module N { struct S { x: M.X } } |};
  expect_undefined [ "X"; "Y" ] {| module M { }; port P(a: M.X) -> M.Y |}

let test_undefined_sm_type () =
  let sm =
    {|
    state machine Sm {
      action a: M.X
      signal s: M.X
      initial enter A
      state A { on s do { a } }
    }
  |}
  in
  expect_undefined [ "X"; "X" ] ("module M { }\n" ^ sm);
  expect_undefined [ "X"; "X" ]
    (Fmt.str "module M { }\npassive component C { %s }" sm)

let fw =
  {|
  module Fw {
    port Cmd; port CmdReg; port CmdResponse; port Log; port LogText
    port Time; port PrmGet; port PrmSet; port Tlm; port DpGet; port DpSend
  }
  module M { }
|}

let component member =
  Fmt.str
    {|%s
    passive component C {
      command recv port cmdIn; command reg port cmdRegOut
      command resp port cmdResponseOut; event port eventOut
      text event port textEventOut; time get port timeGetOut
      param get port prmGetOut; param set port prmSetOut
      telemetry port tlmOut; product get port productGetOut
      product send port productSendOut
      %s
    }
  |}
    fw member

let test_sm_state_type () =
  let sm = "state machine Sm {\n initial enter A\n state A\n}\n" in
  expect_undefined [] (sm ^ "struct S { x: Sm.State }");
  expect_undefined [] (Fmt.str "module M { %s }\narray A = [2] M.Sm.State" sm);
  expect_undefined [] (component (sm ^ "telemetry T: Sm.State"));
  expect_undefined [ "Signal" ] (sm ^ "struct S { x: Sm.Signal }");
  expect_undefined [ "State" ] "state machine E\nstruct S { x: E.State }"

let test_undefined_component_type () =
  List.iter
    (fun member -> expect_undefined [ "X" ] (component member))
    [
      "sync command K(a: M.X)";
      {|event E(a: M.X) severity diagnostic format "{}"|};
      "telemetry T: M.X";
      "param P: M.X";
      "product container Cn; product record R: M.X";
      "struct S { x: M.X }";
      "array A = [2] M.X";
      "type T = M.X";
    ]

(* The errors of [src], each at its line and column. *)
let at src =
  List.map
    (fun (d : Fpp.Check.diagnostic) -> (d.loc.line, d.loc.col, d.msg))
    (errors src)

(* A name is looked up in the name group of its use, wherever the use is, as
   fpp-check does: a symbol of that group but of another kind is misused, at
   the name, and a symbol of another group is not found, at the first name that
   is not defined, which the error names. *)
let test_symbol_kinds () =
  let check name expected src =
    Alcotest.(check (list (triple int int string))) name expected (at src)
  in
  check "array size"
    [ (2, 12, "'C' is a component, not a constant") ]
    "passive component C { }\narray A = [C] U32";
  check "init phase"
    [ (3, 9, "'C' is a component, not a constant") ]
    "passive component C { }\n\
     instance c: C base id 0x100 {\n\
    \  phase C \"\"\"code\"\"\"\n\
     }";
  check "type as a constant"
    [ (2, 16, "undefined constant 'T'") ]
    "module M { struct T { x: U8 } }\nconstant z = M.T";
  check "absolute name" [ (1, 14, "undefined constant 'a'") ] "constant z = .a";
  check "absolute qualifier"
    [ (1, 14, "undefined constant 'e5'") ]
    "constant z = .e5.x";
  check "member of a module"
    [ (2, 17, "undefined constant 'y'") ]
    "module M { constant x = 1 }\nconstant z = .M.y";
  check "escaped keyword"
    [ (1, 38, "undefined port 'serial'") ]
    "passive component C { output port p: $serial }";
  check "port as an interface"
    [ (2, 30, "undefined interface 'P'") ]
    "port P\npassive component C { import P }"

(* The names of a member are checked in source order, so that its first error
   is the one that fpp-check reports: the size of a struct member is before its
   type. *)
let test_source_order () =
  Alcotest.(check (list (triple int int string)))
    "struct member"
    [ (1, 16, "undefined constant 'N'"); (1, 19, "undefined type 'T'") ]
    (at "struct S { x: [N] T }")

(* A cycle is reported once, at the definition in source order that leads to
   it, as fpp-check does. *)
let cycle_at line src () =
  let lines =
    List.filter_map
      (fun (d : Fpp.Check.diagnostic) ->
        if msg_contains ~substr:"cycle" d.msg then Some d.loc.line else None)
      (errors src)
  in
  Alcotest.(check (list int)) "lines of cycle errors" [ line ] lines

(* As in fpp-check, each name of an expression or of a type name is checked
   where it occurs: in a specifier of a component, of an instance or of a
   topology, in an interface, a port, a state machine or a template
   parameter. *)
let test_specifier_names () =
  let src ?(member = "") ?(instance = "") ?(topology = "") ?(top = "") () =
    Fmt.str
      "type FwSizeStoreType = U16\n\
       state machine S\n\
       port P\n\
       active component C {\n\
      \  async input port p: P\n\
      \  output port o: [2] P\n\
      \  %s\n\
       }\n\
       instance c: C base id 0x100%s\n\
       topology T {\n\
      \  instance c\n\
      \  %s\n\
       }\n\
       %s"
      member instance topology top
  in
  let undefined src =
    List.filter_map
      (fun (d : Fpp.Check.diagnostic) ->
        if msg_contains ~substr:"undefined" d.msg then
          Some (d.loc.line, d.loc.col, d.msg)
        else None)
      (errors src)
  in
  let check src (line, col) =
    Alcotest.(check (list (triple int int string)))
      src
      [ (line, col, "undefined constant 'V'") ]
      (undefined src)
  in
  let member text col = check (src ~member:text ()) (7, col) in
  member "async input port q: P priority V" 34;
  member "async input port q: [V] P" 24;
  member "async command c opcode V" 26;
  member "async command c priority V" 28;
  member "sync command c(a: string size V)" 33;
  member {|event E severity activity low id V format ""|} 36;
  member {|event E severity activity low format "" throttle V|} 52;
  member
    {|event E severity activity low format "" throttle 3 every { seconds = V }|}
    72;
  member "telemetry T: U32 id V" 23;
  member "telemetry T: U32 low { yellow V }" 33;
  member "telemetry T: U32 high { red V }" 31;
  member "telemetry T: string size V" 28;
  member "param Q: U32 id V" 19;
  member "param Q: U32 default V" 24;
  member "param Q: U32 set opcode V" 27;
  member "param Q: U32 save opcode V" 28;
  member "param Q: string size V" 24;
  member "internal port i(a: string size V) priority 1" 34;
  member "internal port i priority V" 28;
  member "product container K id V" 26;
  member "product container K default priority V" 40;
  member "product record R: U32 id V" 28;
  member "state machine instance m: S priority V" 40;
  let instance text col = check (src ~instance:text ()) (9, col) in
  instance " queue size V" 40;
  instance " stack size V" 40;
  instance " priority V" 38;
  instance " cpu V" 33;
  let topology text col = check (src ~topology:text ()) (12, col) in
  topology "connections X { c.o[V] -> c.p }" 23;
  topology "connections X { c.o -> c.p[V] }" 30;
  let top text col = check (src ~top:text ()) (14, col) in
  top "interface I { sync input port i: [V] P }" 35;
  top "interface I { sync input port i: P priority V }" 45;
  top "port Q(a: string size V)" 23;
  top "port Q -> string size V" 23;
  top "state machine M { signal s: string size V\n initial enter A\n state A }"
    41;
  top "module template M(constant c: string size V) { }" 43;
  Alcotest.(check (list (triple int int string)))
    "template parameter type"
    [ (2, 33, "undefined type 'X'") ]
    (undefined "module N { }\nmodule template M(constant c: N.X) { }")

(* As in fpp-check, the constants of an enum are in scope in its default. *)
let test_enum_default_scope () =
  Alcotest.(check (list (pair int int)))
    "errors"
    [ (1, 39) ]
    (List.map
       (fun (d : Fpp.Check.diagnostic) -> (d.loc.line, d.loc.col))
       (errors "enum E { A = 1, B = A + 1 } default A + 1"))

let suite =
  ( "check_sym",
    [
      Alcotest.test_case "linear_constant_chain" `Quick
        test_linear_constant_chain;
      Alcotest.test_case "module_qualified_constant" `Quick
        test_module_qualified_constant;
      Alcotest.test_case "two_constant_cycle" `Quick test_two_constant_cycle;
      Alcotest.test_case "three_constant_cycle" `Quick test_three_constant_cycle;
      Alcotest.test_case "undefined_type" `Quick test_undefined_type;
      Alcotest.test_case "undefined_sm_type" `Quick test_undefined_sm_type;
      Alcotest.test_case "symbol_kinds" `Quick test_symbol_kinds;
      Alcotest.test_case "source_order" `Quick test_source_order;
      Alcotest.test_case "undefined_component_type" `Quick
        test_undefined_component_type;
      Alcotest.test_case "sm_state_type" `Quick test_sm_state_type;
      Alcotest.test_case "specifier_names" `Quick test_specifier_names;
      Alcotest.test_case "enum_default_scope" `Quick test_enum_default_scope;
      Alcotest.test_case "self_referencing_constant" `Quick
        test_self_referencing_constant;
      Alcotest.test_case "scoped_cycles" `Quick test_scoped_cycles;
      Alcotest.test_case "scoped_no_cycle" `Quick test_scoped_no_cycle;
      Alcotest.test_case "array_cycle_at_first" `Quick
        (cycle_at 1 "array A = [3] B\narray B = [3] C\narray C = [3] A");
      Alcotest.test_case "interface_cycle" `Quick
        (cycle_at 1 "interface I {\n  import J\n}\ninterface J {\n  import I\n}");
      Alcotest.test_case "topology_cycle" `Quick
        (cycle_at 1 "topology A {\n  import B\n}\ntopology B {\n  import A\n}");
    ] )
