(** Tests for {!Check_def}: type definition validation.

    Exercises array, enum, struct, constant, and type alias checks through the
    public {!Fpp.Check} API. Derived from upstream [array/], [enum/], [struct/],
    [constant/], and [type/] tests. *)

open Test_helpers

(* {1 Location specifiers} *)

(* The path of a system location specifier names the file of the system, as
   the specifier resolves it. *)
let test_locate_system () =
  let src locate =
    Fmt.str "deployment topology T {}\nmodule M { system S: T }\n%s\n" locate
  in
  expect_no_errors (src {|locate system M.S at "<string>"|});
  expect_no_errors (src {|module M { locate system S at "<string>" }|});
  expect_no_errors (src {|locate system S at "other.fpp"|});
  expect_error ~substr:"location path 'other.fpp'"
    (src {|locate system M.S at "other.fpp"|});
  expect_error ~substr:"location path 'other.fpp'"
    (src {|module M { locate system S at "other.fpp" }|})

(* The path of a located definition is checked at its first location
   specifier; the others must give the same path. *)
let test_locate_once () =
  Alcotest.(check (list string))
    "two specifiers"
    [
      "1:22: location path 'wrong.fpp' does not name the file of the \
       definition at <string>:3:10";
    ]
    (error_lines
       "locate constant c at \"wrong.fpp\"\n\
        locate constant c at \"wrong.fpp\"\n\
        constant c = 0\n");
  Alcotest.(check (list string))
    "a template and its expansion"
    [
      "2:24: location path 'wrong.fpp' does not name the file of the \
       definition at <string>:5:1";
    ]
    (error_lines
       "module template T {\n\
       \  locate constant c at \"wrong.fpp\"\n\
       \  constant c = 0\n\
        }\n\
        expand T\n")

(* The path of a location specifier, relative to the specifier, names the file
   of the definition, or of the expansion that the definition is in. *)
let test_locate_file () =
  let errors files =
    let tu =
      Fpp.merge (List.map (fun (filename, s) -> parse ~filename s) files)
    in
    with_severity `Error (Fpp.Check.run Fpp.Check.default tu)
  in
  let check name n files =
    Alcotest.(check int) name n (List.length (errors files))
  in
  let defs = ("defs.fpp", "constant c = 0\n") in
  check "other file" 0
    [ ("locs.fpp", {|locate constant c at "defs.fpp"|}); defs ];
  check "parent directory" 0
    [ ("sub/locs.fpp", {|locate constant c at "../defs.fpp"|}); defs ];
  check "other directory" 1
    [ ("sub/locs.fpp", {|locate constant c at "defs.fpp"|}); defs ];
  let template path =
    ( "t.fpp",
      Fmt.str
        "module template T {\n  locate constant c at %S\n  constant c = 0\n}\n"
        path )
  in
  check "file of the expansion" 0 [ template "e.fpp"; ("e.fpp", "expand T\n") ];
  check "file of the template" 1 [ template "t.fpp"; ("e.fpp", "expand T\n") ]

(* A definition in an included file is in the file that includes it, and so
   is a location specifier, whose path is relative to its own file. *)
let test_locate_included () =
  let check name want locate =
    with_files
      [ ("m.fpp", "include \"l.fppi\"\nconstant c = 0\n"); ("l.fppi", locate) ]
      (fun path ->
        let tu = parse_file ~includes:true (path "m.fpp") in
        Alcotest.(check (list string))
          name (want path)
          (List.map
             (Fmt.str "%a" Fpp.Check.pp_diagnostic)
             (with_severity `Error (Fpp.Check.run Fpp.Check.default tu))))
  in
  check "file of the include" (fun _ -> []) {|locate constant c at "m.fpp"|};
  check "included file"
    (fun path ->
      [
        Fmt.str
          "%s:1:22, included at %s:1:9: error: location path 'l.fppi' does not \
           name the file of the definition at %s:2:10"
          (path "l.fppi") (path "m.fpp") (path "m.fpp");
      ])
    {|locate constant c at "l.fppi"|}

(* A location specifier names the definition of its kind with its name in its
   module: it is not resolved in the enclosing modules. *)
let test_locate_own_module () =
  List.iter expect_no_errors
    [
      {|constant c = 0
        module M { locate constant c at "wrong.fpp" }|};
      {|module N { constant c = 0 }
        module M { locate constant N.c at "wrong.fpp" }|};
      {|module template T { }
        module M { locate template T at "wrong.fpp" }|};
      {|module M { }
        locate constant M at "wrong.fpp"|};
      {|constant c = 0
        locate type c at "wrong.fpp"|};
    ];
  List.iter
    (expect_error ~substr:"location path 'wrong.fpp'")
    [
      {|module M { constant c = 0
        locate constant c at "wrong.fpp" }|};
      {|constant c = 0
        module M { locate constant .c at "wrong.fpp" }|};
      {|module M { constant c = 0 }
        module M { locate constant c at "wrong.fpp" }|};
      {|module N { module M { constant c = 0 } }
        module N { locate constant M.c at "wrong.fpp" }|};
    ]

(* A specifier is a dictionary one exactly when the module-level definition
   that it names, if any, is a dictionary definition, and the specifiers of a
   name agree on that and on their path. *)
let test_locate_dictionary () =
  List.iter expect_no_errors
    [
      {|module M { dictionary type T = U32 }
        locate dictionary type M.T at "<string>"|};
      {|module M { dictionary constant c = 1 }
        module N { locate dictionary constant M.c at "<string>" }|};
      {|locate dictionary type T at "other.fpp"|};
      {|module M { dictionary constant c = 1 }
        module N { locate dictionary constant c at "other.fpp" }|};
      {|passive component C { dictionary type T = U32 }
        locate type C.T at "<string>"|};
    ];
  expect_error ~substr:"is a dictionary type"
    {|module M { dictionary type T = U32 }
      locate type M.T at "<string>"|};
  expect_error ~substr:"is a dictionary constant"
    {|module M { dictionary constant c = 1 }
      module M { locate constant c at "<string>" }|};
  expect_error ~substr:"does not match a dictionary definition"
    {|module M { type T = U32 }
      locate dictionary type M.T at "<string>"|};
  expect_error ~substr:"one specifies dictionary and one does not"
    {|locate type T at "other.fpp"
      locate dictionary type T at "other.fpp"|};
  expect_error ~substr:"inconsistent location path"
    {|locate constant c at "a.fpp"
      locate constant c at "b.fpp"|}

(* {1 Array pass cases} *)

let test_array_valid () = expect_no_errors {| array A = [3] U32 |}

let test_array_with_default () =
  expect_no_errors {| array A = [3] U32 default [ 1, 2, 3 ] |}

(* {1 Array fail cases} *)

let test_array_negative_size () =
  expect_error ~substr:"invalid array size -1" {| array A = [-1] U32 |}

(* As fpp-check, the size of an array, of a struct member or of a port array
   is a positive 32-bit integer, by one rule. *)
let test_array_sizes () =
  let check name expected src =
    Alcotest.(check (list string)) name expected (error_lines src)
  in
  check "array zero" [ "1:12: invalid array size 0" ] "array A = [0] U32";
  check "array too large"
    [ "1:12: invalid integer value 2147483648: value out of range" ]
    "array A = [0x80000000] U32";
  check "member zero" [ "1:16: invalid array size 0" ] "struct S { x: [0] U32 }";
  check "member too large"
    [ "1:16: invalid integer value 2147483648: value out of range" ]
    "struct S { x: [0x80000000] U32 }";
  let port size =
    Fmt.str "port P\npassive component C { output port p: [%s] P }" size
  in
  check "port zero" [ "2:39: invalid array size 0" ] (port "0");
  check "port negative" [ "2:39: invalid array size -1" ] (port "-1");
  check "port too large"
    [ "2:39: invalid integer value 2147483648: value out of range" ]
    (port "0x80000000")

let test_array_format_not_integer () =
  expect_error ~substr:"string is not an integer type"
    {| array A = [3] string format "{x}" |}

(* [{{] and [}}] are braces, not replacement fields. *)
let test_array_format_escapes () =
  expect_error ~substr:"too many replacement fields"
    {| array A = [3] U32 format "{{}} {c} {}" |};
  expect_error ~substr:"invalid replacement field"
    {| array A = [3] U32 format "{.3d}" |}

let test_array_default_count_mismatch () =
  expect_error ~substr:"cannot convert [2] Integer to array A"
    {| array A = [3] U32 default [ 1, 2 ] |}

let test_array_string_default () =
  expect_error ~substr:"cannot convert string to array A"
    {| array A = [3] U32 default "hello" |}

(* {1 Dictionary definitions} *)

let test_dictionary_in_component () =
  expect_error ~substr:"aliases a non-displayable type"
    {| passive component C { type T1; dictionary type T2 = T1 } |};
  expect_error ~substr:"dictionary constant 'c' must have a numeric"
    {| passive component C { dictionary constant c = { x = 1 } } |}

(* The types that a dictionary definition names are found in its scope, and a
   dictionary constant has a value of a numeric, Boolean, string or enum
   type. *)
let test_dictionary_displayable () =
  expect_error ~substr:"dictionary array 'X' element type is not displayable"
    {|
    module M { type A }
    dictionary array X = [2] M.A
  |};
  expect_error ~substr:"dictionary array 'X' element type is not displayable"
    {|
    type A
    module N { dictionary array X = [2] A }
  |};
  expect_error
    ~substr:"dictionary struct 'S' member 'x' type is not displayable"
    {|
    module M { type A }
    dictionary struct S { x: M.A }
  |};
  expect_error ~substr:"dictionary type 'T' aliases a non-displayable type"
    {|
    type A
    module N { array B = [2] A
      dictionary type T = B }
  |};
  expect_error ~substr:"dictionary constant 'c' must have a numeric"
    {| dictionary constant c = [1, 2] |};
  expect_error ~substr:"dictionary constant 'c' must have a numeric"
    {|
    constant s = { x = 1 }
    dictionary constant c = s
  |};
  expect_no_errors
    {|
    module M { array A = [2] U8 }
    type A
    module M { dictionary type T = A }
    enum E { X }
    dictionary constant c = E.X
    dictionary constant d = "a"
  |}

(* {1 Enum pass cases} *)

let test_enum_valid () = expect_no_errors {| enum E { A, B, C } |}

let test_enum_with_default () =
  expect_no_errors {| enum Status { YES, NO, MAYBE } default MAYBE |}

let test_enum_explicit_values () =
  expect_no_errors {| enum E { X = 0, Y = 1, Z = 2 } |}

(* {1 Enum fail cases} *)

(* The constants of an enum all have a value or none does, whichever comes
   first, and fpp-check reports the enum once. *)
let test_enum_mixed_values () =
  let check src =
    Alcotest.(check (list string))
      src
      [ "enum constants must be all explicit or all implied" ]
      (List.map (fun (d : Fpp.Check.diagnostic) -> d.msg) (errors src))
  in
  check {| enum E { A, B = 1 } |};
  check {| enum E { A = 0, B } |};
  check {| enum E { A, B = 1, C } |}

let test_enum_string_constant () =
  expect_error ~substr:"must be a numeric expression" {| enum E { X = "abc" } |}

let test_enum_duplicate_value () =
  expect_error ~substr:"same value"
    {|
    constant a = 2
    constant b = 1
    enum E { X = a, Y = b + 1 }
  |}

(* In the body of an enum, the name of one of its constants refers to it,
   wherever it is defined, wherever it is in an expression and whatever the
   enclosing scopes define. *)
let test_enum_constant_scope () =
  expect_no_errors {| enum E { A = B + 1, B = 1 } |};
  expect_no_errors
    (framework ^ {|
    enum E { A = 4, B = sizeof(string size A) }
  |});
  expect_no_errors {| passive component C { enum E { A = B + 1, B = 1 } } |};
  expect_error ~substr:"same value" {| enum E { b = 2, c = b } |};
  expect_error ~substr:"same value"
    {|
    module M {
      constant b = 5
      enum E { b = 2, c = b }
    }
  |};
  expect_error ~substr:"dependency cycle" {| enum E { A = B, B = A } |};
  expect_error ~substr:"dependency cycle"
    {|
    constant c = E.A
    enum E { A = c }
  |}

(* The default of an enum converts to it as any value converts to a type, and
   fpp-check words its errors so. *)
let test_enum_bad_default () =
  let check default expected =
    Alcotest.(check (list string))
      default expected
      (List.map
         (fun (d : Fpp.Check.diagnostic) -> d.msg)
         (errors ("enum E { A, B } default " ^ default)))
  in
  check "C" [ "undefined constant 'C'" ];
  check "1" [ "cannot convert Integer to enum E" ];
  check "[1, 2]" [ "cannot convert [2] Integer to enum E" ];
  check "{ x = 1 }" [ "cannot convert { x: Integer } to enum E" ]

(* An enum default is an expression of the enum type: one of its constants, or
   a constant whose value is one, resolved from the scope of the enum. *)
let test_enum_default_constant () =
  expect_no_errors
    {|
    module M {
      constant a = E.A
      constant b = a
      enum E { A, B } default b
    }
    enum F { X, Y } default (Y)
    enum G { X, Y } default G.X
  |};
  expect_error ~substr:"cannot convert enum E to enum F"
    {|
    enum E { A, B }
    enum F { X } default E.A
  |};
  expect_error ~substr:"cannot convert enum E to enum G"
    {|
    enum E { A, B }
    constant c = E.B
    enum G { X } default c
  |}

let test_enum_no_constants () =
  expect_error ~substr:"has no constants" {| enum E { } |}

(* {1 Struct pass cases} *)

let test_struct_valid () = expect_no_errors {| struct S { x: U32, y: F64 } |}

let test_struct_with_default () =
  expect_no_errors
    {|
    struct S { x: U32, y: U32 } default { x = 1, y = 2 }
  |}

(* {1 Struct fail cases} *)

(* The default replacement field converts any argument. *)
let test_struct_format_default () =
  expect_no_errors
    (framework ^ {|
    struct S { x: string format "x = {}" }
  |})

let test_struct_unknown_default_member () =
  expect_error ~substr:"cannot convert { z: Integer } to struct S"
    {|
    struct S { x: U32 } default { z = 5 }
  |}

(* {1 Type alias cases} *)

let test_type_alias_valid () = expect_no_errors {| type T = U32 |}

let test_string_negative_size () =
  expect_error ~substr:"invalid string size -1"
    {| array A = [3] string size -1 |}

(* A size and an enum value that are floating-point values are truncated
   toward zero into the 32-bit range, as fpp-check converts them. Each case is
   fpp-check's verdict. *)
let test_float_sizes_and_values () =
  let string_size s = Fmt.str "%s\narray A = [3] string size %s" framework s in
  expect_no_errors {| array A = [2.5] U8 |};
  expect_error ~substr:"invalid array size 0" {| array A = [0.5] U8 |};
  expect_error ~substr:"invalid array size -2147483648"
    {| array A = [-1e10] U8 |};
  expect_no_errors {| struct S { x: [1.5] U8 } |};
  expect_error ~substr:"invalid array size 0" {| struct S { x: [0.5] U8 } |};
  expect_no_errors (string_size "1e10");
  expect_no_errors (string_size "-0.5");
  expect_error ~substr:"invalid string size -1" (string_size "-1.5");
  expect_error ~substr:"same value 1 as 'A'" {| enum E { A = 1, B = 1.5 } |}

(* {1 Constant pass cases} *)

let test_constant_arithmetic () =
  expect_no_errors
    {|
    constant a = 1
    constant b = a + 2
    constant c = b * 3
  |}

let test_constant_hex () = expect_no_errors {| constant a = 0xFF |}

(* {1 Constant fail cases} *)

let test_constant_undefined_ref () =
  expect_error ~substr:"undefined" {| constant b = a |}

(* In [q.x], [q] names a constant if [q.x] names none: a type or a component
   has no members to select. *)
let test_constant_undefined_member () =
  expect_error ~substr:"undefined constant 'X'"
    {|
    enum E { A }
    constant a = E.X
  |};
  expect_error ~substr:"undefined constant 'd'"
    {|
    passive component C { constant c = 1 }
    constant a = C.d
  |};
  expect_no_errors
    {|
    module M { constant s = { b = { c = 1 } } }
    enum E { A }
    constant a = M.s.b.c + E.A
  |}

(* The state enum of a state machine has the constant [__FPRIME_UNINITIALIZED]
   and one constant per leaf state, named by its path with [_]. *)
let test_state_enum_constants () =
  let sm use =
    Fmt.str
      {|
      state machine SM {
        signal s
        initial enter S1
        state S1 { initial enter S2
          state S2 { on s enter S3 } }
        state S3
      }
      constant a = %s
    |}
      use
  in
  expect_error ~substr:"undefined constant 'X'" (sm "SM.State.X");
  expect_error ~substr:"undefined constant 'S1'" (sm "SM.State.S1");
  expect_no_errors (sm "SM.State.S1_S2");
  expect_no_errors (sm "SM.State.__FPRIME_UNINITIALIZED");
  expect_no_errors (sm "SM.State.S3\n array A = [2] SM.State default a");
  expect_error ~substr:"cannot convert Integer to array A"
    (sm "1\n array A = [2] SM.State default a");
  expect_error ~substr:"cannot convert enum State to array A"
    (sm
       "SN.State.T\n\
       \ state machine SN { initial enter T\n\
       \ state T }\n\
       \ array A = [1] SM.State default a")

(* The definitions of a component or a state machine are checked like those of
   a module, in the scope that they belong to, once. *)
let test_scoped_definitions () =
  let sm body =
    Fmt.str "state machine M { %s\n initial enter S\n state S }" body
  in
  let component body = Fmt.str "passive component C { %s }" body in
  List.iter
    (fun scope ->
      expect_error ~substr:"invalid arithmetic"
        (scope {|constant a = "x"
                 constant b = a + 1|});
      expect_error ~substr:"invalid arithmetic"
        ("constant a = 0\n"
        ^ scope {|constant a = "x"
                  constant b = a + 1|});
      expect_no_errors
        ({|constant a = "x"|} ^ "\n"
        ^ scope "constant a = 0\n constant b = a + 1");
      List.iter
        (fun def ->
          Alcotest.(check int) def 1 (List.length (errors (scope def))))
        [
          {|array A = [2] U32 default "x"|};
          "struct S { x: U32 } default { y = 1 }";
          {|enum E { X } default "s"|};
        ])
    [ sm; component ]

(* The names of the definitions of a module, a state machine or a component
   resolve in the enclosing scopes, and fpp-check reports an undefined one at
   the name, wherever the definition uses it. *)
let test_scoped_names () =
  let scopes =
    [
      ("module", Fmt.str "module M {\n%s\n}");
      ( "state machine",
        Fmt.str "state machine S {\n%s\ninitial enter A\nstate A\n}" );
      ("component", Fmt.str "passive component C {\n%s\n}");
    ]
  in
  List.iter
    (fun (scope, inside) ->
      let check ?(before = "") def expected =
        Alcotest.(check (list string))
          (scope ^ ": " ^ def)
          expected
          (error_lines (before ^ inside def))
      in
      check ~before:"constant N = 3\n" "constant K = N + 1" [];
      check ~before:"enum E { A, B }\n" "constant c = E.A" [];
      check "constant k = X" [ "2:14: undefined constant 'X'" ];
      check "enum E { A = X }" [ "2:14: undefined constant 'X'" ];
      check "array T = [3] U32 default X" [ "2:27: undefined constant 'X'" ];
      check "struct T { a: U32 } default { a = X }"
        [ "2:35: undefined constant 'X'" ];
      check "array T = [X] U32" [ "2:12: undefined constant 'X'" ];
      check "struct T { a: [X] U32 }" [ "2:16: undefined constant 'X'" ];
      check "constant k = sizeof(X)" [ "2:21: undefined type 'X'" ];
      check "type T = X" [ "2:10: undefined type 'X'" ];
      check ~before:(framework ^ "\n") "type T = string size X"
        [ "3:22: undefined constant 'X'" ];
      check ~before:(framework ^ "\n") "type T = string size -1"
        [ "3:22: invalid string size -1" ])
    scopes;
  Alcotest.(check (list string))
    "init phase"
    [ "4:11: undefined constant 'x'" ]
    (error_lines
       "passive component C { }\n\
        module M { }\n\
        instance c: C base id 0x100 {\n\
       \  phase M.x \"\"\"code\"\"\"\n\
        }");
  (* [A.x] names a member of the innermost [A]. *)
  Alcotest.(check (list string))
    "shadowed module"
    [ "4:18: undefined constant 'x'" ]
    (error_lines
       "module A { constant x = 1 }\n\
        module M {\n\
       \  module A { constant y = 2 }\n\
       \  constant z = A.x\n\
        }")

(* The default of an array or a struct converts to its type, as fpp-check
   converts values. *)
let test_default_conversions () =
  List.iter
    (fun (defs, msg) -> expect_error ~substr:("cannot convert " ^ msg) defs)
    [
      ("array A = [2] U32 default [ true, false ]", "[2] bool to array A");
      ( "type T = bool\narray A = [2] T default [ 1, 2 ]",
        "[2] Integer to array A" );
      ( "constant s = { x = false }\nstruct S { x: U32 } default s",
        "{ x: bool } to struct S" );
      ( "struct S { x: [2] U32 } default { x = [ 1, 2 ] }",
        "{ x: [2] Integer } to struct S" );
      ( "constant s = { x = 1 }\nstruct S { }\narray A = [2] S default [ s, s ]",
        "[2] { x: Integer } to array A" );
    ];
  List.iter expect_no_errors
    [
      "struct S { x: U32, y: F32 } default { x = 1 }";
      "array A = [3] U32 default 0";
      framework ^ "\ntype T = string\narray A = [2] T default \"x\"";
      "struct S { x: U32 } default 0";
      "struct S { x: [2] U32 } default { x = 1 }";
      "struct T { a: U8 }\narray A = [2] T default [ { a = 1 }, { a = 2 } ]";
      "constant s = { x = 1 }\n\
       module M { struct S { x: U8 }\n\
       array A = [1] S default [ s ] }";
    ]

(* A repeated value of an enum, or member of a struct expression, is an error
   at each later one, which names the first with the word of fpp-check. *)
let test_duplicates () =
  Alcotest.(check (list string))
    "errors"
    [
      "1:17: enum constant 'B' has same value 1 as 'A' (previous occurrence at \
       <string>:1:10)";
      "1:24: enum constant 'C' has same value 1 as 'A' (previous occurrence at \
       <string>:1:10)";
      "2:23: duplicate member 'x' in struct expression (previous member at \
       <string>:2:16)";
      "2:30: duplicate member 'x' in struct expression (previous member at \
       <string>:2:16)";
    ]
    (error_lines
       {|enum F { A = 1, B = 1, C = 1 }
constant d = { x = 1, x = 2, x = 3 }
|})

(* A string size is in [0, 2^31 - 1], as fpp-check words it. *)
let test_string_size () =
  let size s = Fmt.kstr error_lines "%s\ntype T = string size %s" framework s in
  Alcotest.(check (list string))
    "negative"
    [ "2:22: invalid string size -1" ]
    (size "-1.5");
  Alcotest.(check (list string))
    "too large"
    [ "2:22: invalid string size 2147483648" ]
    (size "0x80000000");
  Alcotest.(check (list string)) "largest" [] (size "0x7FFFFFFF")

(* As fpp-check, no value converts to an abstract type: a value that its type
   does not tell, such as the default of a struct member, is the only one. *)
let test_abstract_value () =
  expect_error ~substr:"cannot convert bool to array A"
    "type T\narray A = [2] T default true";
  expect_error ~substr:"cannot convert { x: Integer } to struct S"
    "type T\nstruct S { x: T } default { x = 1 }";
  expect_no_errors "type T\nstruct S { x: T } default { }";
  expect_no_errors "type T\narray A = [2] T"

let suite =
  ( "check_def",
    [
      Alcotest.test_case "abstract_value" `Quick test_abstract_value;
      Alcotest.test_case "string_size" `Quick test_string_size;
      Alcotest.test_case "duplicates" `Quick test_duplicates;
      Alcotest.test_case "locate_once" `Quick test_locate_once;
      Alcotest.test_case "locate_file" `Quick test_locate_file;
      Alcotest.test_case "locate_included" `Quick test_locate_included;
      Alcotest.test_case "locate_own_module" `Quick test_locate_own_module;
      Alcotest.test_case "locate_dictionary" `Quick test_locate_dictionary;
      Alcotest.test_case "array_valid" `Quick test_array_valid;
      Alcotest.test_case "array_with_default" `Quick test_array_with_default;
      Alcotest.test_case "array_negative_size" `Quick test_array_negative_size;
      Alcotest.test_case "array_sizes" `Quick test_array_sizes;
      Alcotest.test_case "array_format_not_integer" `Quick
        test_array_format_not_integer;
      Alcotest.test_case "array_format_escapes" `Quick test_array_format_escapes;
      Alcotest.test_case "array_default_count_mismatch" `Quick
        test_array_default_count_mismatch;
      Alcotest.test_case "array_string_default" `Quick test_array_string_default;
      Alcotest.test_case "enum_valid" `Quick test_enum_valid;
      Alcotest.test_case "enum_with_default" `Quick test_enum_with_default;
      Alcotest.test_case "enum_explicit_values" `Quick test_enum_explicit_values;
      Alcotest.test_case "enum_mixed_values" `Quick test_enum_mixed_values;
      Alcotest.test_case "enum_string_constant" `Quick test_enum_string_constant;
      Alcotest.test_case "enum_duplicate_value" `Quick test_enum_duplicate_value;
      Alcotest.test_case "enum_constant_scope" `Quick test_enum_constant_scope;
      Alcotest.test_case "enum_bad_default" `Quick test_enum_bad_default;
      Alcotest.test_case "enum_default_constant" `Quick
        test_enum_default_constant;
      Alcotest.test_case "scoped_definitions" `Quick test_scoped_definitions;
      Alcotest.test_case "scoped_names" `Quick test_scoped_names;
      Alcotest.test_case "default_conversions" `Quick test_default_conversions;
      Alcotest.test_case "enum_no_constants" `Quick test_enum_no_constants;
      Alcotest.test_case "struct_valid" `Quick test_struct_valid;
      Alcotest.test_case "struct_with_default" `Quick test_struct_with_default;
      Alcotest.test_case "struct_format_default" `Quick
        test_struct_format_default;
      Alcotest.test_case "struct_unknown_default_member" `Quick
        test_struct_unknown_default_member;
      Alcotest.test_case "type_alias_valid" `Quick test_type_alias_valid;
      Alcotest.test_case "string_negative_size" `Quick test_string_negative_size;
      Alcotest.test_case "float_sizes_and_values" `Quick
        test_float_sizes_and_values;
      Alcotest.test_case "constant_arithmetic" `Quick test_constant_arithmetic;
      Alcotest.test_case "constant_hex" `Quick test_constant_hex;
      Alcotest.test_case "dictionary_in_component" `Quick
        test_dictionary_in_component;
      Alcotest.test_case "dictionary_displayable" `Quick
        test_dictionary_displayable;
      Alcotest.test_case "constant_undefined_ref" `Quick
        test_constant_undefined_ref;
      Alcotest.test_case "locate_system" `Quick test_locate_system;
      Alcotest.test_case "constant_undefined_member" `Quick
        test_constant_undefined_member;
      Alcotest.test_case "state_enum_constants" `Quick test_state_enum_constants;
    ] )
