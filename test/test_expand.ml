(** Tests for the expansion of module templates.

    Each case checks a model through the public {!Fpp.Check} API. A constant
    that an expansion defines is observed through the size of an array whose
    default value has as many elements as that size must be. *)

open Test_helpers

(* [src] with an array of size [size] whose default has [n] elements. *)
let with_probe src ~size n =
  Fmt.str "%s\narray Probe = [%s] U32 default [%s]" src size
    (String.concat ", " (List.init n string_of_int))

(* [expect_value src ~size n] checks that [size] evaluates to [n] in [src]. *)
let expect_value src ~size n =
  expect_no_errors (with_probe src ~size n);
  expect_error
    ~substr:(Fmt.str "cannot convert [%d] Integer to array Probe" (n + 1))
    (with_probe src ~size (n + 1))

let test_constant_param () =
  expect_value
    {|
    module template T(constant n: U32) { constant k = n * 2 }
    expand T(constant 1 + 2)
    |}
    ~size:"k" 6

(* A definition of an expansion may be used before the expansion. *)
let test_use_before_expand () =
  expect_value
    {|
    constant u = k + 1
    module template T(constant n: U32) { constant k = n }
    expand T(constant 3)
    |}
    ~size:"u" 4

(* The names of the body resolve where the template is defined. *)
let test_definition_point () =
  expect_value
    {|
    module M {
      constant a = 3
      module template T { constant b = a }
    }
    module N {
      constant a = 5
      expand M.T
    }
    |}
    ~size:"N.b" 3

(* A parameter is not hidden by a definition of the module that receives the
   expansion. *)
let test_parameter_capture () =
  expect_value
    {|
    module template T(constant n: U32) {
      module Inner { constant k = n }
    }
    module M {
      module Inner { constant n = 7 }
      expand T(constant 2)
    }
    |}
    ~size:"M.Inner.k" 2

(* The arguments resolve where the template is expanded. *)
let test_argument_scope () =
  expect_value
    {|
    constant c = 1
    module template T(constant n: U32) { constant k = n }
    module M {
      constant c = 4
      expand T(constant c)
    }
    |}
    ~size:"M.k" 4

(* A module of an expansion merges with the module of the same name. *)
let test_module_merge () =
  expect_value
    {|
    module template T { module Inner { constant a = 1 } }
    module M {
      module Inner { constant b = 2 }
      expand T
    }
    |}
    ~size:"M.Inner.a + M.Inner.b" 3

(* Each expansion defines its own members. *)
let test_two_expansions () =
  expect_value
    {|
    module template T(constant n: U32) { constant k = n }
    module M1 { expand T(constant 1) }
    module M2 { expand T(constant 4) }
    |}
    ~size:"M1.k + M2.k" 5;
  expect_error ~substr:"redefinition of symbol 'k'"
    {|
    module template T(constant n: U32) { constant k = n }
    expand T(constant 1)
    expand T(constant 2)
    |}

(* An expanded member list stands for the body of the template. *)
let test_expanded_members () =
  expect_value
    {|
    module template T { constant a = 1 }
    expand T { constant a = 2 }
    |}
    ~size:"a" 2

let test_type_param () =
  let src arg =
    Fmt.str
      {|
      type U = bool
      module template T(type P) { array A = [1] P format "{x}" }
      module M {
        type U = U32
        expand T(type %s)
      }
      |}
      arg
  in
  expect_no_errors (src "U");
  expect_error ~substr:".U is not an integer type" (src ".U")

let instance_src arg =
  Fmt.str
    {|
    port P
    passive component C {
      sync input port pIn: P
      sync input port pIn2: P
      output port pOut: P
    }
    instance c1: C base id 0x100
    instance c2: C base id 0x200
    interface I { sync input port pIn: P }
    module template T(instance i: I) {
      topology Top {
        instance i
        instance c2
        connections C { c2.pOut -> i.pIn }
      }
    }
    expand T(instance %s)
    |}
    arg

let test_instance_param () =
  expect_no_errors (instance_src "c1");
  expect_error ~substr:"c3" (instance_src "c3")

(* The instances of an expanded topology are those of its arguments. *)
let test_unconnected () =
  Alcotest.(check (list string))
    "unconnected"
    [
      "port 'c1.pIn2' is not connected";
      "port 'c1.pOut' is not connected";
      "port 'c2.pIn' is not connected";
      "port 'c2.pIn2' is not connected";
    ]
    (diags_with_config
       ~warning_spec:
         [ Fpp.Check.Disable_all; Fpp.Check.Enable Fpp.Check.Unconnected ]
       ~error_spec:[] (instance_src "c1")
    |> List.filter_map (fun (d : Fpp.Check.diagnostic) ->
        if d.severity = `Warning then Some d.msg else None)
    |> List.sort compare)

let test_unconnected_report () =
  Alcotest.(check (list (pair string (list string))))
    "unconnected"
    [ ("Top", [ "c1.pIn2"; "c1.pOut"; "c2.pIn"; "c2.pIn2" ]) ]
    (Fpp.Check.unconnected (parse (instance_src "c1")))

(* The expanded unit has one module for the parts of a module, as
   {!Fpp.Check.run} reads it, and its topologies in the order of
   {!Fpp.flatten}. *)
let test_expanded_unit () =
  let tu =
    Fpp.expand
      (parse
         {|
    module M { topology A { } }
    topology B { }
    module M { topology C { } }
    |})
  in
  let modules =
    List.filter_map
      (fun m ->
        match (Fpp.Ast.unannotate m).Fpp.Ast.data with
        | Fpp.Ast.Def_module d -> Some d.name.data
        | _ -> None)
      tu.tu_members
  in
  Alcotest.(check (list string)) "modules" [ "M" ] modules;
  Alcotest.(check (list string))
    "flatten" [ "M.A"; "M.C"; "B" ]
    (List.map fst (Fpp.flatten tu));
  Alcotest.(check (list string))
    "topologies" [ "A"; "C"; "B" ]
    (List.map
       (fun (t : Fpp.Ast.def_topology) -> t.name.data)
       (Fpp.topologies tu))

let test_arguments () =
  let src args =
    Fmt.str
      {|
      module template T(constant p: U32) { constant c = p }
      expand T%s
      |}
      args
  in
  expect_error ~substr:"expected 1 template argument, got 0" (src "");
  expect_error ~substr:"expected 1 template argument, got 2"
    (src "(constant 1, constant 2)");
  expect_error ~substr:"expected a constant argument, got a type argument"
    (src "(type U32)");
  expect_error ~substr:"undefined template 'U'" "expand U"

(* A constant argument converts to the type of its parameter, whether it is a
   literal or names a constant: a struct gets the members that it omits, and a
   scalar stands for an array of copies. *)
let test_argument_conversion () =
  let src =
    {|
    array A = [2] U32
    struct S { x: U32, y: U32 }
    module M {
      constant k0 = { x = 1 }
      constant k = k0
      constant seven = 7
    }
    module template T(constant s: S, constant a: A) {
      constant y = s.y + 2
      constant e = a[1]
    }
    expand T(constant M.k, constant M.seven)
    |}
  in
  expect_value src ~size:"y" 2;
  expect_value src ~size:"e" 7;
  (* fpp-check names the type of the parameter as it names a type. *)
  let argument type_ =
    Fmt.str
      "module N { type T = U32 }\n\
       module template T(constant c: %s) { }\n\
       expand T(constant true)"
      type_
  in
  let invalid = "invalid argument for template parameter 'c': cannot convert" in
  expect_error ~substr:(invalid ^ " bool to T") (argument "N.T");
  expect_error ~substr:(invalid ^ " bool to U32") (argument "U32")

(* The argument of a constant parameter is evaluated once, then converted to
   the type of the parameter as fpp-check converts it: a scalar is an array of
   copies of itself whatever the size of the array, and the member of a struct
   is a value of its type, which an array size does not make an array. *)
let test_argument_value () =
  let check name expected src =
    Alcotest.(check (list string)) name expected (error_lines src)
  in
  check "once"
    [ "3:21: division by zero in constant" ]
    "array A = [3] U32\n\
     module template M(constant c: A) { constant d = c }\n\
     expand M(constant 1/0)";
  check "named size" []
    "constant n = 2\n\
     array A = [n] U32\n\
     module template T(constant a: A) { constant e = a[1] }\n\
     expand T(constant 7)";
  check "struct member"
    [ "2:49: Integer is not an array type" ]
    "struct S { x: [2] U32, y: U32 }\n\
     module template T(constant s: S) { constant e = s.x[1] }\n\
     expand T(constant { x = 3 })"

(* A constant that the member list of an expansion defines is not replaced by
   its value in an argument: its value uses the parameters of its expansion. *)
let test_listed_constant_argument () =
  expect_value
    {|
    module template T(constant b: U32) { constant c = b }
    module N { expand T(constant 1) { constant c = b + 1 } }
    module template U(constant x: U32) { constant y = x }
    expand U(constant N.c)
    |}
    ~size:"y" 2

(* A copy of a template is at its place in the template, expanded where the
   expansion is; the members that an expansion lists are where it lists them. *)
let test_provenance () =
  let message src =
    match errors src with
    | [ d ] -> Fmt.str "%a" Fpp.Check.pp_diagnostic d
    | ds -> Alcotest.failf "expected one error, got: %s" (format_diags ds)
  in
  Alcotest.(check string)
    "copies"
    "<string>:2:3, expanded at <string>:6:3: error: redefinition of symbol 'c' \
     (previous definition at <string>:2:3, expanded at <string>:5:3)"
    (message
       "module template T {\n\
       \  constant c = 0\n\
        }\n\
        module M {\n\
       \  expand T\n\
       \  expand T\n\
        }\n");
  Alcotest.(check string)
    "listed members"
    "<string>:3:28: error: redefinition of symbol 'c' (previous definition at \
     <string>:2:1)"
    (message
       "module template T { }\n\
        constant c = 1\n\
        expand T { constant d = 0; constant c = 0 }\n")

(* The interface of an instance parameter is a use of an interface, which
   fpp-check reports as any such use: at the first name that is not defined,
   which the error names. *)
let test_interface_param () =
  let check name expected src =
    Alcotest.(check (list string)) name expected (error_lines src)
  in
  check "undefined"
    [ "1:31: undefined interface 'I'" ]
    "module template T(instance i: I) { }";
  check "undefined qualifier"
    [ "1:31: undefined interface 'M'" ]
    "module template T(instance i: M.I) { }";
  check "undefined member"
    [ "2:33: undefined interface 'I'" ]
    "module M { }\nmodule template T(instance i: M.I) { }";
  check "constant qualifier"
    [ "2:31: undefined interface 'c'" ]
    "constant c = 1\nmodule template T(instance i: c.I) { }";
  check "port"
    [ "2:31: undefined interface 'P'" ]
    "port P\nmodule template T(instance i: P) { }"

(* A repeated parameter is an error at each later argument, which names the
   first. *)
let test_duplicate_params () =
  Alcotest.(check (list string))
    "errors"
    [
      "2:31: redefinition of symbol 'k' (previous definition at <string>:2:19)";
      "2:43: redefinition of symbol 'k' (previous definition at <string>:2:19)";
    ]
    (error_lines
       {|module template T(constant k: U32, constant k: U32, constant k: U32) { }
expand T(constant 1, constant 2, constant 3)
|})

(* As fpp-check, a constant argument is evaluated once, whether its parameter
   is used once, twice or not at all, and converts to an abstract type only if
   it has that type. *)
let test_unused_argument () =
  let check name want body =
    Alcotest.(check (list string))
      name want
      (Fmt.kstr error_lines
         "type T\n\
          module template M(constant c: U32, constant t: T) { %s }\n\
          expand M(constant 1/0, constant 0)"
         body)
  in
  let errors =
    [
      "3:21: division by zero in constant";
      "3:33: invalid argument for template parameter 't': cannot convert \
       Integer to T";
    ]
  in
  check "unused" errors "";
  check "used once" errors "constant d = c";
  check "used twice" errors "constant d = c; constant e = c"

let suite =
  ( "expand",
    [
      Alcotest.test_case "unused argument" `Quick test_unused_argument;
      Alcotest.test_case "duplicate parameters" `Quick test_duplicate_params;
      Alcotest.test_case "constant parameter" `Quick test_constant_param;
      Alcotest.test_case "use before expand" `Quick test_use_before_expand;
      Alcotest.test_case "definition point" `Quick test_definition_point;
      Alcotest.test_case "parameter capture" `Quick test_parameter_capture;
      Alcotest.test_case "argument scope" `Quick test_argument_scope;
      Alcotest.test_case "module merge" `Quick test_module_merge;
      Alcotest.test_case "two expansions" `Quick test_two_expansions;
      Alcotest.test_case "expanded members" `Quick test_expanded_members;
      Alcotest.test_case "type parameter" `Quick test_type_param;
      Alcotest.test_case "instance parameter" `Quick test_instance_param;
      Alcotest.test_case "interface parameter" `Quick test_interface_param;
      Alcotest.test_case "unconnected" `Quick test_unconnected;
      Alcotest.test_case "unconnected_report" `Quick test_unconnected_report;
      Alcotest.test_case "expanded unit" `Quick test_expanded_unit;
      Alcotest.test_case "arguments" `Quick test_arguments;
      Alcotest.test_case "provenance" `Quick test_provenance;
      Alcotest.test_case "argument conversion" `Quick test_argument_conversion;
      Alcotest.test_case "argument value" `Quick test_argument_value;
      Alcotest.test_case "listed constant argument" `Quick
        test_listed_constant_argument;
    ] )
