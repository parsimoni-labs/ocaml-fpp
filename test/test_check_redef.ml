(** Tests for {!Check_redef}: redefinition detection.

    Validates that duplicate definitions within the same scope are flagged.
    Derived from upstream [redef/] tests (constant, enum, component, module name
    collisions, struct members, enum constants). *)

open Test_helpers

(* {1 Pass cases} *)

let test_distinct_constants () =
  expect_no_errors {| constant a = 1; constant b = 2 |}

let test_same_name_different_modules () =
  expect_no_errors
    {|
    module M1 { constant x = 0 }
    module M2 { constant x = 1 }
  |}

let test_reopened_module () =
  expect_no_errors
    {|
    module M { port P; module N { constant x = 0 } }
    module M { passive component C { sync input port p: P } }
    module M { module N { constant y = x } }
  |}

let test_kinds_share_name () =
  expect_no_errors
    {|
    module M {
      constant S = 1
      struct S { x: U32 }
      port S
    }
  |}

(* {1 Fail cases: top-level redefinitions} *)

let test_duplicate_in_reopened_module () =
  expect_error ~substr:"redefinition of symbol"
    {|
    module M { constant x = 0 }
    module M { constant x = 1 }
  |}

let test_duplicate_constant () =
  expect_error ~substr:"redefinition of symbol"
    {|
    constant x = 0
    constant x = 1
  |}

let test_duplicate_enum () =
  expect_error ~substr:"redefinition of symbol"
    {|
    enum E { X }
    enum E { Y }
  |}

let test_duplicate_struct () =
  expect_error ~substr:"redefinition of symbol"
    {|
    struct S { x: U32 }
    struct S { y: F64 }
  |}

let test_duplicate_component () =
  expect_error ~substr:"redefinition of symbol"
    {|
    passive component C { }
    passive component C { }
  |}

let test_duplicate_array () =
  expect_error ~substr:"redefinition of symbol"
    {|
    array A = [3] U32
    array A = [4] F64
  |}

(* {1 Fail cases: cross-kind collisions} *)

let test_constant_module_collision () =
  expect_error ~substr:"redefinition of symbol"
    {|
    constant c = 0
    module c { }
  |}

(* As in fpp-check, a module template is in the template name group, which a
   module is in too, but not a system; a component and a state machine share
   the value, type and state machine name groups. *)
let test_name_groups () =
  expect_error ~substr:"redefinition of symbol 'T'"
    "module T { }\nmodule template T { }";
  expect_error ~substr:"redefinition of symbol 'T'"
    "module template T { }\nmodule template T { }";
  expect_error ~substr:"redefinition of symbol 'C'"
    "passive component C { }\nstate machine C { initial enter S\nstate S }";
  expect_no_errors "deployment topology A { }\nmodule S { }\nsystem S: A"

(* {1 Fail cases: member-level redefinitions} *)

let test_duplicate_struct_member () =
  expect_error ~substr:"duplicate struct member"
    {|
    struct S { x: F32, x: U16 }
  |}

let test_duplicate_enum_constant () =
  expect_error ~substr:"redefinition of symbol" {|
    enum E { X, X }
  |}

(* Components and state machines are scopes in the name groups of modules,
   and their enums and structs are checked as those of a module. *)
let test_nested_scopes () =
  let sm body =
    Fmt.str "state machine S {\n  initial enter A\n  state A\n%s\n}" body
  in
  let component body = Fmt.str "passive component C {\n%s\n}" body in
  expect_error ~substr:"redefinition of symbol 'E'"
    (sm "constant E = 1\nenum E { X }");
  expect_error ~substr:"redefinition of symbol 'X'" (sm "enum E { X, X }");
  expect_error ~substr:"duplicate struct member 'x'"
    (sm "struct T { x: U8, x: U8 }");
  expect_error ~substr:"redefinition of symbol 'X'"
    (component "enum E { X, X }");
  expect_error ~substr:"duplicate struct member 'x'"
    (component "struct T { x: U8, x: U8 }");
  expect_error ~substr:"redefinition of symbol 'X'"
    (component (sm "enum E { X, X }"));
  expect_no_errors (sm "constant T = 1\ntype T")

(* The definitions of an expansion come after those of its module, so the
   redefinition is the one of the expansion, as in fpp-check. *)
let test_redefinition_in_expansion () =
  let src =
    "module template T {\n  constant c = 1\n}\nexpand T\nconstant c = 0\n"
  in
  let lines =
    List.filter_map
      (fun (d : Fpp.Check.diagnostic) ->
        if msg_contains ~substr:"redefinition of symbol" d.msg then
          Some d.loc.line
        else None)
      (errors src)
  in
  Alcotest.(check (list int)) "lines of redefinitions" [ 2 ] lines

(* A repeat is an error at each later one, which names the first with the word
   of fpp-check. *)
let test_duplicates () =
  Alcotest.(check (list string))
    "errors"
    [
      "2:1: redefinition of symbol 'c' (previous definition at <string>:1:1)";
      "3:1: redefinition of symbol 'c' (previous definition at <string>:1:1)";
      "4:20: duplicate struct member 'x' (previous member at <string>:4:12)";
      "4:28: duplicate struct member 'x' (previous member at <string>:4:12)";
      "5:13: redefinition of symbol 'X' (previous definition at <string>:5:10)";
      "5:16: redefinition of symbol 'X' (previous definition at <string>:5:10)";
      "9:3: duplicate port instance 'p' (previous instance at <string>:8:3)";
      "10:3: duplicate port instance 'p' (previous instance at <string>:8:3)";
      "10:3: passive component 'C' may not have internal port 'p'";
    ]
    (error_lines
       {|constant c = 1
constant c = 2
constant c = 3
struct S { x: U32, x: U32, x: U32 }
enum E { X, X, X }
port Q
passive component C {
  sync input port p: Q
  sync input port p: Q
  internal port p
}
|})

let suite =
  ( "check_redef",
    [
      Alcotest.test_case "duplicates" `Quick test_duplicates;
      Alcotest.test_case "distinct_constants" `Quick test_distinct_constants;
      Alcotest.test_case "redefinition_in_expansion" `Quick
        test_redefinition_in_expansion;
      Alcotest.test_case "same_name_different_modules" `Quick
        test_same_name_different_modules;
      Alcotest.test_case "reopened_module" `Quick test_reopened_module;
      Alcotest.test_case "kinds_share_name" `Quick test_kinds_share_name;
      Alcotest.test_case "duplicate_in_reopened_module" `Quick
        test_duplicate_in_reopened_module;
      Alcotest.test_case "duplicate_constant" `Quick test_duplicate_constant;
      Alcotest.test_case "duplicate_enum" `Quick test_duplicate_enum;
      Alcotest.test_case "duplicate_struct" `Quick test_duplicate_struct;
      Alcotest.test_case "duplicate_component" `Quick test_duplicate_component;
      Alcotest.test_case "duplicate_array" `Quick test_duplicate_array;
      Alcotest.test_case "constant_module_collision" `Quick
        test_constant_module_collision;
      Alcotest.test_case "name_groups" `Quick test_name_groups;
      Alcotest.test_case "duplicate_struct_member" `Quick
        test_duplicate_struct_member;
      Alcotest.test_case "duplicate_enum_constant" `Quick
        test_duplicate_enum_constant;
      Alcotest.test_case "nested_scopes" `Quick test_nested_scopes;
    ] )
