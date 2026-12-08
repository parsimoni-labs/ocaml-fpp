(** Tests for {!Fpp.Print} and {!Fpp.Noloc}.

    A printed tree must parse back to itself, locations aside, and printing is
    idempotent. Checked on hand-written cases and on every upstream FPP test
    file the parser accepts. *)

open Fpp

let print tu = Fmt.str "%a" Print.pp_translation_unit tu

let reparse s =
  match parse_string s with
  | tu -> tu
  | exception Parse_error e ->
      Alcotest.failf "printed text does not parse: %a\n%s" pp_error e s

let same_tree a b = Noloc.translation_unit a = Noloc.translation_unit b

(* [roundtrip src] is the printed form of [src], after checking that it parses
   back to the tree of [src]. *)
let roundtrip src =
  let tu = Test_helpers.parse src in
  let s = print tu in
  if not (same_tree tu (reparse s)) then
    Alcotest.failf "round trip changes the tree:\n%s" s;
  s

let check_print ~expected src =
  Alcotest.(check string) "printed" expected (roundtrip src)

(* A topology body, as in a [.fppi] included in a topology. *)
let topology_members src =
  match (Test_helpers.parse ("topology T {\n" ^ src ^ "\n}")).tu_members with
  | [ (_, { data = Ast.Def_topology t; _ }, _) ] -> t.members
  | _ -> Alcotest.fail "not a single topology"

(* {1 Hand-written cases} *)

let test_triple_quoted () =
  let code = "\n    wasmSeq.configure(\"a\\\\b\");\n      indented();\n    " in
  let src =
    "instance i: C base id 0x100 {\n\
    \  phase Fpp.ToCpp.Phases.configComponents \"\"\"" ^ code ^ "\"\"\"\n}\n"
  in
  let s = roundtrip src in
  let expected =
    "instance i: C base id 0x100 {\n\
    \  phase Fpp.ToCpp.Phases.configComponents \"\"\"" ^ code ^ "\"\"\"\n}\n"
  in
  Alcotest.(check string) "verbatim" expected s;
  match (reparse s).tu_members with
  | [ (_, { data = Ast.Def_component_instance i; _ }, _) ] -> (
      match i.init with
      | [ (_, init, _) ] ->
          Alcotest.(check string) "code" code init.data.code.data
      | _ -> Alcotest.fail "one init")
  | _ -> Alcotest.fail "one instance"

let test_strings () =
  check_print ~expected:"constant s = \"a\\\"b\\\\c\"\n"
    {|constant s = "a\"b\\c"|};
  (* No triple-quoted form for these: three quotes, a final quote. *)
  check_print ~expected:"constant s = \"x\\n\\\"\\\"\\\"\"\n"
    {|constant s = "x\n\"\"\""|};
  check_print ~expected:"constant s = \"x\\n\\\"\"\n" {|constant s = "x\n\""|}

let test_annotations () =
  check_print
    ~expected:
      {|@ first
@
@ third
module M {
  @ the enum
  enum E {
    @ a
    A = 1 @< post a
    B @< post b
    @< second post b
  } @< after enum

  port P(
    @ pre x
    x: U32 @< post x
    ref y: F32
  )
} @< after module
|}
    {|@ first
@
@ third
module M {
  @ the enum
  enum E {
    @ a
    A = 1, @< post a
    B @< post b
      @< second post b
  } @< after enum
  port P(@ pre x
  x: U32, @< post x
  ref y: F32)
} @< after module|}

let test_deployment () =
  check_print
    ~expected:
      {|deployment topology Ref {
  import CdhCore.Subtopology

  instance a

  instance b(x = 1, y = -2)

  command connections instance a

  event connections instance a { b, c.d }

  connections C {
    a.out[0] -> b.$time
    unmatched b.out -> a.$size[N + 1]
  }

  port p = a.inp
}

system S: Ref
|}
    {|deployment topology Ref {
  import CdhCore.Subtopology
  instance a
  instance b(x = 1, y = -2)
  command connections instance a
  event connections instance a { b, c.d }
  connections C {
    a.out[0] -> b.$time
    unmatched b.out -> a.$size[N + 1]
  }
  port p = a.inp
}
system S: Ref|}

let test_includes () =
  check_print
    ~expected:
      {|include "Defs.fppi"

passive component C {
  include "Commands.fppi"
}

topology T {
  include "Packets.fppi"
}

state machine M {
  include "Sm.fppi"

  state S {
    include "S.fppi"
  }
}
|}
    {|include "Defs.fppi"
passive component C { include "Commands.fppi" }
topology T { include "Packets.fppi" }
state machine M { include "Sm.fppi"
state S { include "S.fppi" } }|}

let packets =
  {|telemetry packets P {
  packet A id 1 group 1 {
    a.x
    b.y
  }
  @ the second packet
  packet B group 2 {
    c.z
  }
  include "More.fppi"
} omit {
  d.w
  e.v
}
|}

let test_packets () =
  let src =
    {|telemetry packets P {
  packet A id 1 group 1 { a.x
    b.y }
  @ the second packet
  packet B group 2 { c.z }
  include "More.fppi"
} omit { d.w
 e.v }|}
  in
  let ms = topology_members src in
  let s = Fmt.str "%a" Print.pp_topology_members ms in
  Alcotest.(check string) "printed" packets s;
  Alcotest.(check bool)
    "round trip" true
    (Noloc.topology_members ms = Noloc.topology_members (topology_members s))

let test_binops () =
  check_print
    ~expected:
      "constant a = (1 + 2) * 3 - 4 / (5 - 6)\n\n\
       constant b = 1 + 2 * 3 - -x.y[0]\n\n\
       constant c = 1 - (2 - 3)\n\n\
       constant d = -(a + b) * c\n"
    "constant a = (1 + 2) * 3 - 4 / (5 - 6)\n\
     constant b = 1 + 2 * 3 - -x.y[0]\n\
     constant c = 1 - (2 - 3)\n\
     constant d = -(a + b) * c";
  (* A synthesised tree without [Paren] nodes gets the parentheses its
     meaning needs. *)
  let n e = Ast.node Ast.dummy_loc e in
  let int i = n (Ast.Literal (Ast.Int i)) in
  let e =
    Ast.Binop
      ( n (Ast.Binop (int "1", Ast.Add, int "2")),
        Ast.Mul,
        n (Ast.Binop (int "3", Ast.Sub, int "4")) )
  in
  Alcotest.(check string)
    "parenthesised" "(1 + 2) * (3 - 4)"
    (Fmt.str "%a" Print.pp_expr e);
  let u = Ast.Unop (Ast.Minus, n (Ast.Binop (int "1", Ast.Add, int "2"))) in
  Alcotest.(check string) "unary" "-(1 + 2)" (Fmt.str "%a" Print.pp_expr u)

(* Shifts bind less tightly than the other binary operators. *)
let test_shifts () =
  check_print
    ~expected:
      "constant a = 1 + 2 << 3 * 4\n\n\
       constant b = (1 << 2) + 3\n\n\
       constant c = 1 << (2 >> 3)\n\n\
       constant d = 1 << 2 >> -3\n"
    "constant a = 1 + 2 << 3 * 4\n\
     constant b = (1 << 2) + 3\n\
     constant c = 1 << (2 >> 3)\n\
     constant d = 1<<2>>-3"

let test_implements () =
  check_print
    ~expected:
      "topology A implements I { }\n\n\
       deployment topology B implements I, .M.J {\n\
      \  instance c\n\
       }\n"
    "topology A implements I {}\n\
     deployment topology B implements I\n\
    \  .M.J { instance c }"

let test_negative () =
  check_print ~expected:"constant n = -1\n\ndictionary constant m = -0x10\n"
    "constant n = -1; dictionary constant m = -0x10"

let test_component () =
  check_print
    ~expected:
      {|active component C {
  async input port cmdIn: [2] Fw.Cmd priority 10 drop

  output port out: serial

  command recv port CmdDisp

  guarded command reg port CmdReg

  async command DO_IT($size: U32, name: string size 40) opcode 0x10 priority 3 assert

  sync command PING

  event Ev(x: I32) severity warning high id 1 format "x = {}" throttle 10 every { seconds = 1, useconds = 0 }

  telemetry T: F32 id 2 update on change format "{.2f}" low { red -1.5, yellow 0 } high { orange 10 }

  external param P: U8 default 3 id 4 set opcode 5 save opcode 6

  product container Ct id 1 default priority 2

  product record R: U32 array id 3

  internal port I(a: bool) priority 1 hook

  match cmdIn with out

  state machine S {
    action a: U32

    guard g

    signal s

    initial do { a } enter A

    choice C { if g enter A else enter B }

    state A {
      entry do { a, a }
      on s if g do { a } enter B
      on t do { }
    }

    state B
  }

  state machine instance m: S priority 1 block

  array A = [3] U32 default [1, 2, 3] format "{}"

  struct St {
    x: [2] U8 format "{x}"
    y: string
  } default { x = [0, 0], y = "" }

  enum E: U8 {
    X
  } default X

  type Abs

  constant K = sizeof(U32)

  import I
}
|}
    {|active component C {
  async input port cmdIn: [2] Fw.Cmd priority 10 drop
  output port out: serial
  command recv port CmdDisp
  guarded command reg port CmdReg
  async command DO_IT($size: U32, name: string size 40) opcode 0x10 priority 3 assert
  sync command PING
  event Ev(x: I32) severity warning high id 1 format "x = {}" throttle 10 every {seconds = 1, useconds = 0}
  telemetry T: F32 id 2 update on change format "{.2f}" low { red -1.5, yellow 0 } high { orange 10 }
  external param P: U8 default 3 id 4 set opcode 5 save opcode 6
  product container Ct id 1 default priority 2
  product record R: U32 array id 3
  internal port I(a: bool) priority 1 hook
  match cmdIn with out
  state machine S {
    action a: U32
    guard g
    signal s
    initial do { a } enter A
    choice C { if g enter A else enter B }
    state A { entry do { a, a }; on s if g do { a } enter B; on t do {} }
    state B
  }
  state machine instance m: S priority 1 block
  array A = [3] U32 default [1, 2, 3] format "{}"
  struct St { x: [2] U8 format "{x}", y: string } default { x = [0, 0], y = "" }
  enum E: U8 { X } default X
  type Abs
  constant K = sizeof(U32)
  import I
}|}

let test_misc () =
  check_print
    ~expected:
      {|locate dictionary type M.T at "T.fpp"

locate system S at "S.fpp"

dictionary type T = U32

interface I {
  sync input port p: P

  import J
}

instance i: M.C base id 0x100 type "Impl" at "C.hpp" queue size 10 stack size 1024 priority 5 cpu 0

state machine Empty

state machine E { }
|}
    {|locate dictionary type M.T at "T.fpp"
locate system S at "S.fpp"
dictionary type T = U32
interface I { sync input port p: P
import J }
instance i: M.C base id 0x100 type "Impl" at "C.hpp" queue size 10 stack size 1024 priority 5 cpu 0
state machine Empty
state machine E {}|}

let test_templates () =
  check_print
    ~expected:
      {|module template T(constant n: U32, type P, instance i: M.I) {
  constant c = n

  topology Top {
    instance i
  }
}

module template U {
  constant d = 0
}

module template V(
  @ The size
  constant n: U32
  type P @< The element type
) {
  array A = [n] P
}

expand T(constant 3, type string size 8, instance .M.c)

expand U

expand U {
  constant d = 0
}

expand U { }

locate template T at "T.fpp"
|}
    {|module template T(constant n: U32, type P, instance i: M.I) {
  constant c = n
  topology Top { instance i }
}
module template U() { constant d = 0 }
module template V(
  @ The size
  constant n: U32,
  type P @< The element type
) { array A = [n] P }
expand T(constant 3, type string size 8, instance .M.c)
expand U()
expand U { constant d = 0 }
expand U {}
locate template T at "T.fpp"|}

let test_empty () =
  Alcotest.(check string) "empty" "" (roundtrip "");
  Alcotest.(check string)
    "no members" ""
    (Fmt.str "%a" Print.pp_topology_members [])

(* {1 Upstream corpus} *)

let upstream_dir =
  let dir = Filename.dirname Sys.executable_name in
  let candidates =
    [ Filename.concat dir "upstream"; "test/upstream"; "upstream" ]
  in
  List.find_opt (fun d -> Sys.file_exists d && Sys.is_directory d) candidates
  |> Option.value ~default:"upstream"

let rec fpp_files dir =
  if not (Sys.file_exists dir && Sys.is_directory dir) then []
  else
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name ->
        let path = Filename.concat dir name in
        if Sys.is_directory path then fpp_files path
        else if Filename.check_suffix name ".fpp" then [ path ]
        else [])

(* The upstream files the parser accepts, with their trees. *)
let corpus =
  lazy
    (List.filter_map
       (fun path ->
         match parse_file path with
         | tu -> Some (path, tu)
         | exception (Parse_error _ | Lexer_error _) -> None)
       (fpp_files upstream_dir))

let check_corpus name ok =
  let files = Lazy.force corpus in
  if files = [] then Alcotest.failf "no upstream file parses in %s" upstream_dir;
  match List.filter (fun (_, tu) -> not (ok tu)) files with
  | [] -> ()
  | bad ->
      Alcotest.failf "%s fails on %d of %d files: %a" name (List.length bad)
        (List.length files)
        Fmt.(list ~sep:sp string)
        (List.map fst bad)

let test_upstream_roundtrip () =
  check_corpus "round trip" (fun tu ->
      match parse_string (print tu) with
      | tu' -> same_tree tu tu'
      | exception (Parse_error _ | Lexer_error _) -> false)

let test_upstream_idempotent () =
  check_corpus "idempotence" (fun tu ->
      let s = print tu in
      match parse_string s with
      | tu' -> print tu' = s
      | exception (Parse_error _ | Lexer_error _) -> false)

let suite =
  ( "print",
    [
      Alcotest.test_case "triple_quoted" `Quick test_triple_quoted;
      Alcotest.test_case "strings" `Quick test_strings;
      Alcotest.test_case "annotations" `Quick test_annotations;
      Alcotest.test_case "deployment" `Quick test_deployment;
      Alcotest.test_case "includes" `Quick test_includes;
      Alcotest.test_case "packets" `Quick test_packets;
      Alcotest.test_case "binops" `Quick test_binops;
      Alcotest.test_case "shifts" `Quick test_shifts;
      Alcotest.test_case "implements" `Quick test_implements;
      Alcotest.test_case "negative" `Quick test_negative;
      Alcotest.test_case "component" `Quick test_component;
      Alcotest.test_case "misc" `Quick test_misc;
      Alcotest.test_case "templates" `Quick test_templates;
      Alcotest.test_case "empty" `Quick test_empty;
      Alcotest.test_case "upstream_roundtrip" `Quick test_upstream_roundtrip;
      Alcotest.test_case "upstream_idempotent" `Quick test_upstream_idempotent;
    ] )
