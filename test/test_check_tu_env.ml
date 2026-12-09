(** Tests for {!Check_tu_env}: translation unit environment and expression
    evaluation.

    Exercises constant resolution, expression evaluation, module-qualified
    access, and component lookup through the public {!Fpp.Check} API. Derived
    from upstream [constant/] tests. *)

open Test_helpers

(* {1 Constant resolution pass cases} *)

let test_constant_chain () =
  expect_no_errors
    {|
    constant a = 1
    constant b = a + 2
    constant c = b * 3
  |}

let test_negative_constant () = expect_no_errors {| constant a = -1 |}
let test_hex_constant () = expect_no_errors {| constant a = 0xFF |}

let test_module_qualified_constant () =
  expect_no_errors {|
    module M { constant a = 1 }
    constant b = M.a
  |}

let test_nested_module_constant () =
  expect_no_errors
    {|
    module M {
      module N { constant a = 42 }
    }
    constant b = M.N.a
  |}

let test_array_literal () = expect_no_errors {| constant a = [ 1, 2, 3 ] |}

let test_struct_literal () =
  expect_no_errors {| constant a = { x = 1, y = 2 } |}

(* {1 Constant resolution fail cases} *)

let test_undefined_constant () =
  expect_error ~substr:"undefined" {| constant b = a |}

let test_undefined_in_expression () =
  expect_error ~substr:"undefined"
    {|
    constant a = 1
    constant b = a + x
  |}

(* {1 Arithmetic expressions} *)

let test_binary_ops () =
  expect_no_errors
    {|
    constant a = 10
    constant b = a + 1
    constant c = a - 1
    constant d = a * 2
    constant e = a / 2
  |}

(* fpp-check's reason that an index is not one of an array of [n + 1]
   elements. *)
let outside n = Fmt.str "index value is not in the range [0, %d]" n

(* A shift takes integer or enum operands and an amount in [0, 255], and
   binds less tightly than [+]; the out-of-bounds subscripts show the values.
*)
let test_shifts () =
  expect_no_errors
    {|
    enum E { X = 2 }
    constant a = 4 << E.X
    constant b = E.X >> 1
    constant c = 1 << 255
    constant d = -1 >> 255
  |};
  List.iter
    (fun (e, substr) -> expect_error ~substr ("constant c = " ^ e))
    [
      ("[0][1 + 2 >> 1]", "invalid integer value 1: " ^ outside 0);
      ("[0][64 >> 2 >> 1]", "invalid integer value 8: " ^ outside 0);
      ("[0][3 << 2]", "invalid integer value 12: " ^ outside 0);
      ("[0][-8 >> 1]", "invalid integer value -4: value may not be negative");
      ("[0][-7 >> 1]", "invalid integer value -4: value may not be negative");
      ("2 << -1", "invalid shift amount");
      ("2 >> 256", "invalid shift amount");
      ("1.5 << 2", "F64 is not an integer or enum type");
      ("2 << 1.5", "F64 is not an integer or enum type");
      ("true >> 1", "bool is not an integer or enum type");
      ({|"x" << 2|}, "string is not an integer or enum type");
      ("[1, 2] << 2", "[2] Integer is not an integer or enum type");
    ]

let test_parenthesised_expr () = expect_no_errors {| constant a = (1 + 2) * 3 |}

let test_neighbour_module () =
  expect_no_errors
    {|
    module M {
      module A { constant x = 1 }
      module B { constant y = A.x }
    }
  |}

let test_enum_constant_value () =
  expect_error ~substr:"invalid array size"
    {|
    enum E { A, B, C }
    constant c = E.C
    array X = [c - 2] U8
  |}

let test_explicit_enum_constant_value () =
  expect_no_errors
    {|
    enum E { A = 1, B = 5 }
    array X = [E.B - 4] U8
  |}

(* A component is a scope of its types, as a module is. *)
let test_component_qualified_type () =
  expect_no_errors
    {|
    passive component C {
      type T = U32
      struct S { x: C.T }
    }
  |}

let test_component_qualified_alias_format () =
  expect_no_errors
    {|
    passive component C { type T = U32 }
    array A = [2] C.T format "{x}"
  |}

(* A qualifier names the innermost definition of its name group, which must
   have members: one that shadows a module of the same name is not a
   qualifier, one of another name group does not shadow it. *)
let test_shadowed_qualifier () =
  let instances other =
    Fmt.str
      {|
      module T {
        passive component C { }
        instance c: C base id 0x100
        %s
        topology U { instance T.c }
      }
    |}
      other
  in
  let types other =
    Fmt.str
      {|
      module M { struct S { } }
      module N {
        %s
        array A = [1] M.S
      }
    |}
      other
  in
  expect_no_errors (instances "struct T { }");
  expect_no_errors (types "constant M = 0");
  expect_error ~substr:"not a qualifier"
    (instances "instance T: C base id 0x200");
  expect_error ~substr:"not a qualifier" (types "array M = [1] U32")

(* As in fpp-check, a constant that shadows a module is the qualifier of a
   value, whose member it selects; and a definition of the name group of a use
   shadows those around it, whatever its kind: an enum is in the value name
   group, a component in the state machine one. *)
let test_shadowing_kinds () =
  let constant value use =
    Fmt.str
      {|
      module A { constant x = 1 }
      module M {
        constant A = %s
        %s
      }
    |}
      value use
  in
  expect_no_errors (constant "{ x = 2 }" "array X = [A.x] U32");
  expect_error ~substr:"no member x in value of type Integer"
    (constant "3" "constant z = A.x");
  expect_error ~substr:"'E' is a type, not a constant"
    {|
    constant E = 1
    module M {
      enum E { A }
      constant c = E
    }
  |};
  expect_error ~substr:"'S' is a component, not a state machine"
    {|
    state machine S
    port P
    module M {
      passive component S { }
      active component X {
        async input port p: P
        state machine instance s: S
      }
    }
  |}

(* The elements of an array expression have a common type, as fpp-check
   computes it. *)
let test_array_common_type () =
  let constant e = Fmt.str "enum E { A }\nconstant c = %s" e in
  List.iter
    (fun (e, types) ->
      expect_error
        ~substr:("cannot compute common type of " ^ types)
        (constant e))
    [
      ("[ true, 1 ]", "bool and Integer");
      ({|[ "a", 1 ]|}, "string and Integer");
      ("[ [ 1, 2 ], [ 1, 2, 3 ] ]", "[2] Integer and [3] Integer");
      ("[ 1, 2.0, true ]", "F64 and bool");
      ("[ { x = 1 }, { x = true } ]", "{ x: Integer } and { x: bool }");
      ("[ [ true ], [ 1 ] ]", "[1] bool and [1] Integer");
      ( "[ { x = 1, y = 2.0 }, [ 3, 4.0 ] ]",
        "{ x: Integer, y: F64 } and [2] F64" );
    ];
  List.iter
    (fun e -> expect_no_errors (constant e))
    [
      "[ { x = 1 }, 2 ]";
      "[ E.A, 1 ]";
      "[ 0, [ 1, 2.0 ] ]";
      "[ { x = 1, y = 2 }, { z = 3 } ]";
      "[ [ 1, 2 ], [ [ 3, 4, 5 ], [ 6, 7, 8 ] ] ]";
      "[ { x = 1 }, { x = { y = 1 } } ]";
    ]

(* {1 Binary expressions} *)

let test_string_concat () =
  expect_no_errors {| constant s = "abc" + "cdef" + "g" |};
  expect_error ~substr:"cannot convert string to array A"
    {|
    constant s = "a" + "b"
    array A = [3] U32 default s
  |};
  expect_error ~substr:"invalid arithmetic operation on string type"
    {| constant s = "a" - "b" |};
  expect_error ~substr:"invalid arithmetic operation on string type"
    {| constant s = "a" + 1 |}

(* fpp-check names the type of the value that does not convert. *)
let test_binop_not_numeric () =
  expect_error
    ~substr:"cannot convert { x: Integer } to a numeric or string type"
    {| constant a = { x = 1 } + { x = 2 } |};
  expect_error ~substr:"cannot convert [2] Integer to a numeric or string type"
    {| constant a = [ 1, 2 ] + [ 3, 4 ] |};
  expect_error ~substr:"cannot convert bool to a numeric or string type"
    {| constant a = true + false |}

(* As fpp-check, an expression where a number is expected is not a Boolean, a
   string, an array or a struct, whatever it numbers. *)
let test_not_numeric () =
  let component = Fmt.str "passive component C { %s }" in
  let topology =
    Fmt.str
      {|port P
passive component C {
  output port o: P
  sync input port i: P
}
instance c: C base id %s
topology T {
  instance c
  connections G { c.o[%s] -> c.i }
}|}
  in
  let sites =
    [
      ("array size", Fmt.str "array A = [%s] U32");
      ("struct member array size", Fmt.str "struct S { a: [%s] U32 }");
      ("string size", Fmt.str "type T = string size %s");
      ("array index", Fmt.str "constant a = [1, 2]\nconstant b = a[%s]");
      ("enum constant 'X' value", Fmt.str "enum E { X = %s }");
      ("command opcode", Fmt.kstr component "sync command K opcode %s");
      ( "event ID",
        Fmt.kstr component "event E severity activity low id %s format \"x\"" );
      ( "port priority",
        Fmt.str
          "port P\nactive component C { async input port p: P priority %s }" );
      ("base ID", fun v -> topology v "0");
      ("port number", topology "0");
    ]
  in
  List.iter
    (fun (what, src) ->
      List.iter
        (fun v ->
          expect_error ~substr:(what ^ " must be a numeric expression") (src v))
        [ "true"; "\"s\""; "[1]"; "{ a = 1 }" ])
    sites

(* {1 Sizeof expressions} *)

let test_sizeof_displayable () =
  expect_no_errors
    {|
    array A = [3] U16
    type B = A
    struct S { x: B, y: bool }
    constant c = sizeof(S) + sizeof(U32)
  |};
  expect_error ~substr:"size of type 'T' is not known"
    {|
    type T
    constant c = sizeof(T)
  |};
  expect_error ~substr:"size of type 'S' is not known"
    {|
    type T
    type U = T
    array A = [2] U
    struct S { x: A }
    constant c = sizeof(S)
  |}

(* FPP spec "Serialized Sizes": [sizeof] of a type that is not numeric is the
   serialized size of its storage, which fpp-check computes, so an enum constant
   given by one can have the same value as another. *)
let test_sizeof_values () =
  let same_value body =
    expect_error ~substr:"same value" (framework ^ "\n" ^ body)
  in
  same_value "enum E { A = sizeof(string size 3), B = 5 }";
  same_value "enum E { A = sizeof(string), B = 82 }";
  same_value "type T = U32\nenum E { A = sizeof(T), B = 4 }";
  same_value "array A = [3] U16\nenum E { A = sizeof(A), B = 6 }";
  same_value "enum R: U8 { X, Y }\nenum E { A = sizeof(R), B = 1 }";
  same_value "enum R { X, Y }\nenum E { A = sizeof(R), B = 4 }";
  same_value "struct S { x: U32, y: [2] bool }\nenum E { A = sizeof(S), B = 6 }";
  same_value
    {|
    array A = [3] U16
    enum R: U8 { X, Y }
    type T = U32
    struct S { a: A, b: R, c: T, d: string size 2 }
    enum E { A = sizeof(S), B = 15 }
    |};
  expect_no_errors
    (framework
   ^ "\nstruct S { x: U32, y: [2] bool }\nenum E { A = sizeof(S), B = 5 }")

(* An integer literal has its value however large, and fpp-check reports a
   value out of the range of its use, at the literal: here an array size. *)
let test_large_literals () =
  let size literal value =
    Alcotest.(check (list string))
      literal
      [ Fmt.str "1:12: invalid integer value %s: value out of range" value ]
      (Fmt.kstr error_lines "array A = [%s] U32" literal)
  in
  size "4611686018427387904" "4611686018427387904";
  size "0x4000000000000000" "4611686018427387904";
  size "0x7FFFFFFFFFFFFFFF" "9223372036854775807";
  size "0xFFFFFFFFFFFFFFFF" "18446744073709551615"

(* {1 Array promotion} *)

(* A scalar element of an array expression is promoted to the array type of
   the other elements. *)
let test_array_promotion () =
  expect_error
    ~substr:("invalid integer value 3: " ^ outside 2)
    {|
    constant c = [ 1, [ 2, 3, 5 ] ]
    constant e = c[0][3]
  |};
  expect_error ~substr:"cannot convert [2] Integer to array A"
    {|
    constant c = [ 1, [ 2, 3, 5 ] ]
    array A = [c[0][2]] U8 default [ 1, 2 ]
  |}

let test_enum_conversion () =
  let enums = "enum E { A, B }\nenum F { X, Y }\n" in
  expect_error ~substr:"cannot convert [2] Integer to array A"
    (enums ^ "array A = [2] E default [ 1, 2 ]");
  expect_error ~substr:"cannot convert [2] Integer to array A"
    (enums ^ "array A = [2] E default [ F.X, E.A ]");
  expect_error ~substr:"cannot convert { x: Integer } to struct S"
    (enums ^ "struct S { x: E } default { x = 1 }");
  expect_error ~substr:"cannot convert enum F to enum E"
    (enums ^ "passive component C { param P: E default F.X }");
  expect_error ~substr:"cannot convert [1] Integer to array B"
    (enums ^ "type T = E\narray B = [1] T default [ 1 ]");
  expect_error ~substr:"cannot convert { x: enum E } to struct S"
    (enums
   ^ "constant c = E.A\nconstant d = c\nstruct S { x: F } default { x = d }");
  expect_error ~substr:"cannot convert Integer to enum E"
    (enums
   ^ "module template T(constant c: E) { constant d = c }\nexpand T(constant 1)"
    )

let test_enum_as_number () =
  let enums = "enum E { A, B }\n" in
  expect_no_errors
    (enums
   ^ {|
    constant c = E.A
    array A = [2] E default [ c, E.B ]
    array B = [2] U8 default [ E.A, E.B ]
    array C = [E.B << 1] F32 default [ E.A, 1.5 ]
    struct S { x: E, y: U8 } default { x = E.B, y = E.A }
    constant e = -E.B + E.A * 2
    enum G : U8 { P = E.B }
    module template T(constant c: E) { constant d = c }
    expand T(constant E.B)
  |}
    )

(* Every expression position computes the common type of its array
   expressions, not only constant definitions. *)
let test_default_common_type () =
  List.iter
    (expect_error ~substr:"cannot compute common type of Integer and bool")
    [
      "array A = [2] U8 default [ 1, true ]";
      "module M { array A = [2] U8 default [ 1, true ] }";
      "passive component C { array A = [2] U8 default [ 1, true ] }";
      "struct S { x: [2] U8 } default { x = [ 1, true ] }";
      "array A = [3] U8\n\
       array B = [2] A default [ [ 1, 2, 3 ], [ 1, true, 3 ] ]";
      "array A = [2] U8\npassive component C { param P: A default [ 1, true ] }";
      "enum E { A = [ 1, true ][0] }";
      "array A = [[ 1, true ][0]] U8";
      "passive component C { output port p: [[ 1, true ][0]] serial }";
    ];
  expect_error ~substr:"cannot compute common type of [2] Integer and bool"
    "array A = [2] U8 default [ [ 1, 2 ], true ]";
  expect_no_errors "array A = [2] F32 default [ 1, 2.5 ]"

(* Only an array is subscripted, and its type is checked before the index. *)
let test_subscript_non_array () =
  let prelude = "enum E { A }\nconstant k = 1\nconstant s = { x = 1 }\n" in
  List.iter
    (fun (stem, ty) ->
      expect_error
        ~substr:(ty ^ " is not an array type")
        (prelude ^ "constant c = " ^ stem ^ "[0]"))
    [
      ("k", "Integer");
      ("(1.5)", "F64");
      ("(true)", "bool");
      ("(\"a\")", "string");
      ("E.A", "enum E");
      ("s", "{ x: Integer }");
    ];
  expect_error ~substr:"Integer is not an array type"
    (prelude ^ "constant c = k[true]")

(* A member selection [e.x] on a value with no member [x] is an error at [x],
   which names the type of the value as fpp-check does. *)
let test_member_selection () =
  let check value select col expected =
    Alcotest.(check (list string))
      value
      [ Fmt.str "2:%d: %s" col expected ]
      (Fmt.kstr error_lines "enum E { X }\nconstant b = a%s\nconstant a = %s"
         select value)
  in
  check "3" ".x" 16 "no member x in value of type Integer";
  check "1.e5" ".e5" 16 "no member e5 in value of type F64";
  check {|"s"|} ".x" 16 "no member x in value of type string";
  check "true" ".x" 16 "no member x in value of type bool";
  check "E.X" ".x" 16 "no member x in value of type enum E";
  check "[1, 2.5]" ".x" 16 "no member x in value of type [2] F64";
  check "{ x = [1, 2] }" ".x.y" 18 "no member y in value of type [2] Integer";
  check "{ x = 1 }" ".y" 16 "no member y in anonymous struct value"

(* As fpp-check, the errors of a constant are those of its definition: a use
   of it, qualified or not, does not report them again. *)
let test_qualified_constant () =
  Alcotest.(check (list string))
    "errors"
    [ "1:27: division by zero in constant" ]
    (error_lines
       "module M { constant k = 1/0 }\n\
        constant d = M.k\n\
        constant e = .M.k\n\
        module M { constant f = k }")

let suite =
  ( "check_tu_env",
    [
      Alcotest.test_case "qualified_constant" `Quick test_qualified_constant;
      Alcotest.test_case "constant_chain" `Quick test_constant_chain;
      Alcotest.test_case "negative_constant" `Quick test_negative_constant;
      Alcotest.test_case "hex_constant" `Quick test_hex_constant;
      Alcotest.test_case "module_qualified_constant" `Quick
        test_module_qualified_constant;
      Alcotest.test_case "nested_module_constant" `Quick
        test_nested_module_constant;
      Alcotest.test_case "array_literal" `Quick test_array_literal;
      Alcotest.test_case "struct_literal" `Quick test_struct_literal;
      Alcotest.test_case "undefined_constant" `Quick test_undefined_constant;
      Alcotest.test_case "undefined_in_expression" `Quick
        test_undefined_in_expression;
      Alcotest.test_case "binary_ops" `Quick test_binary_ops;
      Alcotest.test_case "shifts" `Quick test_shifts;
      Alcotest.test_case "parenthesised_expr" `Quick test_parenthesised_expr;
      Alcotest.test_case "neighbour_module" `Quick test_neighbour_module;
      Alcotest.test_case "enum_constant_value" `Quick test_enum_constant_value;
      Alcotest.test_case "explicit_enum_constant_value" `Quick
        test_explicit_enum_constant_value;
      Alcotest.test_case "component_qualified_type" `Quick
        test_component_qualified_type;
      Alcotest.test_case "component_qualified_alias_format" `Quick
        test_component_qualified_alias_format;
      Alcotest.test_case "shadowed_qualifier" `Quick test_shadowed_qualifier;
      Alcotest.test_case "shadowing_kinds" `Quick test_shadowing_kinds;
      Alcotest.test_case "member_selection" `Quick test_member_selection;
      Alcotest.test_case "array_common_type" `Quick test_array_common_type;
      Alcotest.test_case "string_concat" `Quick test_string_concat;
      Alcotest.test_case "binop_not_numeric" `Quick test_binop_not_numeric;
      Alcotest.test_case "not_numeric" `Quick test_not_numeric;
      Alcotest.test_case "sizeof_displayable" `Quick test_sizeof_displayable;
      Alcotest.test_case "sizeof_values" `Quick test_sizeof_values;
      Alcotest.test_case "large_literals" `Quick test_large_literals;
      Alcotest.test_case "array_promotion" `Quick test_array_promotion;
      Alcotest.test_case "enum_conversion" `Quick test_enum_conversion;
      Alcotest.test_case "enum_as_number" `Quick test_enum_as_number;
      Alcotest.test_case "default_common_type" `Quick test_default_common_type;
      Alcotest.test_case "subscript_non_array" `Quick test_subscript_non_array;
    ] )
