(** Tests for {!Fpp}. *)

let test_string ?filename content () =
  match Fpp.parse_string ?filename content with
  | _tu -> ()
  | exception Fpp.Parse_error e -> Alcotest.failf "%a" Fpp.pp_error e

let test_empty () = test_string "" ()
let test_constant () = test_string {|constant x = 42|} ()
let test_module () = test_string {|module M { constant x = 1 }|} ()
let test_enum () = test_string {|enum E { A, B, C }|} ()
let test_struct () = test_string {|struct S { x: U32 }|} ()
let test_array () = test_string {|array A = [3] U32|} ()
let test_port () = test_string {|port P(x: U32)|} ()
let test_passive_component () = test_string {|passive component C { }|} ()
let test_active_component () = test_string {|active component C { }|} ()
let test_queued_component () = test_string {|queued component C { }|} ()

let test_component_with_ports () =
  test_string
    {|
    passive component C {
      sync input port cmdIn: Fw.Cmd
      output port cmdRespOut: Fw.CmdResponse
    }
  |}
    ()

let test_component_with_commands () =
  test_string
    {|
    passive component C {
      sync command DO_THING(x: U32) opcode 0x10
      async command DO_ASYNC(y: string) priority 10
    }
  |}
    ()

let test_component_with_telemetry () =
  test_string
    {|
    passive component C {
      telemetry counter: U32 id 0 update on change
    }
  |}
    ()

let test_component_with_events () =
  test_string
    {|
    passive component C {
      event MyEvent(x: U32) severity activity high format "x={}"
    }
  |}
    ()

let test_component_with_params () =
  test_string
    {|
    passive component C {
      param threshold: U32 default 100 id 0
    }
  |}
    ()

let test_instance () =
  test_string
    {|
    module M { passive component C { } }
    instance c: M.C base id 0x100
  |}
    ()

let test_topology () =
  test_string
    {|
    passive component C { }
    instance c: C base id 0
    topology T { instance c }
  |}
    ()

let test_connections () =
  test_string
    {|
    passive component A { output port out: P }
    passive component B { sync input port in: P }
    instance a: A base id 0
    instance b: B base id 10
    topology T {
      instance a
      instance b
      connections Direct { a.out -> b.in }
    }
  |}
    ()

let test_annotations () =
  test_string
    {|
    @ This is a pre-annotation
    constant x = 1
    constant y = 2 @< This is a post-annotation
  |}
    ()

let test_multiline_string () =
  test_string
    {|
    constant s = """
      This is a
      multiline string
    """
  |}
    ()

let test_rejected content () =
  match Fpp.parse_string content with
  | _ -> Alcotest.failf "accepted: %s" content
  | exception Fpp.Parse_error _ -> ()

let test_continuation () = test_string "constant a = 1 + \\  \n  2" ()
let test_sizeof () = test_string "constant a = 4 - sizeof(M.T)" ()

let test_shift () =
  test_string "constant a = 1 << 2 >> 3; constant b = -1<<2" ()

let test_implements () =
  List.iter
    (fun s -> test_string s ())
    [
      "topology T implements I { }";
      "deployment topology T implements I, .M.J {\n  instance c\n}";
      "topology T implements I\n  M.J { }";
      "topology T implements { }";
    ];
  test_rejected "topology T implements\n I { }" ()

let test_deployment () =
  test_string
    {|
    deployment topology T {
      instance c
      port q = c.p
    }
    module M { system S: T }
  |}
    ()

let test_action_list () =
  test_string
    {|
    state machine M {
      state S {
        entry do {
          a
          b
        }
        on s do { a, b } enter S
      }
    }
  |}
    ()

(* A do expression lists its actions in braces, even a single one. *)
let test_do_braces () =
  List.iter
    (fun s -> test_rejected s ())
    [
      "state machine M { state S { on s do a enter S } }";
      "state machine M { state S { on s do a } }";
      "state machine M { state S { entry do a } }";
      "state machine M { state S { exit do a } }";
      "state machine M { initial do a enter S }";
      "state machine M { choice C { if g do a enter S else enter S } }";
    ];
  test_string
    "state machine M { initial do { } enter S; state S { on s do { a } } }" ()

(* A choice has one guarded branch and an else branch. *)
let test_choice_branches () =
  List.iter
    (fun s -> test_rejected s ())
    [
      "state machine M { choice C { if g enter S if h enter S else enter S } }";
      "state machine M { choice C { if g enter S } }";
      "state machine M { choice C { if enter S else enter S } }";
      "state machine M { choice C { else enter S } }";
      "state machine M { choice C { else enter S if g enter S } }";
      "state machine M { choice C { if g enter S else enter S else enter S } }";
    ];
  test_string
    "state machine M { choice C { if g enter S else do { a } enter S } }" ()

(* [dictionary] marks a type or constant definition, wherever one appears, but
   never an abstract type. *)
let test_dictionary_definitions () =
  List.iter
    (fun s -> test_rejected s ())
    [
      "dictionary type T";
      "module M { dictionary type T }";
      "passive component C { dictionary type T }";
      "state machine M { dictionary type T }";
    ];
  let defs =
    "dictionary type T = U32; dictionary array A = [3] U32; dictionary struct \
     S { x: U32 }; dictionary enum E { X }; dictionary constant c = 1"
  in
  List.iter
    (fun s -> test_string s ())
    [
      defs;
      "passive component C { " ^ defs ^ " }";
      "state machine M { " ^ defs ^ " }";
      "locate dictionary constant c at \"c.fpp\"";
      "locate system S at \"S.fpp\"";
      "module M { locate system .S at \"S.fpp\" }";
    ]

let test_limits () =
  test_string
    {|
    passive component C {
      telemetry X: F32 low {
        red -3
        orange -2
      } high { red 3, orange 2 }
    }
  |}
    ()

let test_pattern_targets () =
  test_string
    {|
    topology T {
      command connections instance M.a {
        b
        M.c
      }
      connections C {
        a.p -> b.p
        b.p[0] -> a.p[1]
      }
    }
  |}
    ()

(* A connection starts at its first token, [unmatched] or its output port. *)
let test_connection_positions () =
  let tu =
    Fpp.parse_string
      "topology T {\n\
      \  connections C {\n\
      \    a.p -> b.p\n\
      \    unmatched a.p[1] -> b.p\n\
      \  }\n\
       }"
  in
  let positions =
    List.concat_map
      (fun (t : Fpp.Ast.def_topology) ->
        List.concat_map
          (fun m ->
            match (Fpp.Ast.unannotate m).Fpp.Ast.data with
            | Fpp.Ast.Connection_graph (Direct g) ->
                List.map
                  (fun c ->
                    let n = Fpp.Ast.unannotate c in
                    (n.Fpp.Ast.loc.line, n.loc.col))
                  g.graph_connections
            | _ -> [])
          t.members)
      (Fpp.topologies tu)
  in
  Alcotest.(check (list (pair int int)))
    "connection positions"
    [ (3, 5); (4, 5) ]
    positions

(* An element that may start with an optional keyword starts at its first
   token when the keyword is absent. *)
let test_optional_prefix_positions () =
  let tu =
    Fpp.parse_string
      "constant c = 0\n\n\
       port P(\n\
      \  a: U32\n\
       )\n\
       state machine M {\n\
      \  initial  enter S\n\
      \  state S\n\
       }\n\n\
       topology T {\n\
       }"
  in
  let pos (loc : Fpp.Ast.loc) = (loc.line, loc.col) in
  let params =
    List.concat_map
      (fun (p : Fpp.Ast.def_port) ->
        List.map (fun a -> pos (Fpp.Ast.unannotate a).Fpp.Ast.loc) p.params)
      (Fpp.port_defs tu)
  in
  let initials =
    List.concat_map
      (fun (sm : Fpp.Ast.def_state_machine) ->
        List.filter_map
          (fun m ->
            match (Fpp.Ast.unannotate m).Fpp.Ast.data with
            | Fpp.Ast.Initial t -> Some (pos t.loc)
            | _ -> None)
          (Option.value ~default:[] sm.members))
      (Fpp.state_machines tu)
  in
  let topologies =
    List.filter_map
      (fun m ->
        let n = Fpp.Ast.unannotate m in
        match n.Fpp.Ast.data with
        | Fpp.Ast.Def_topology _ -> Some (pos n.loc)
        | _ -> None)
      tu.tu_members
  in
  Alcotest.(check (list (pair string (pair int int))))
    "positions"
    [ ("parameter", (4, 3)); ("transition", (7, 12)); ("topology", (11, 1)) ]
    (List.map (fun p -> ("parameter", p)) params
    @ List.map (fun p -> ("transition", p)) initials
    @ List.map (fun p -> ("topology", p)) topologies)

(* Each element of a sequence but the last ends with its punctuation or a
   newline, as fpp-check reads it. *)
let test_separators () =
  List.iter
    (fun s -> test_rejected s ())
    [
      "port Cmd port CmdResponse";
      "type T = U32 module N { }";
      "module M { constant a = 0 constant b = 1 }";
      "module M { constant a = 0;; constant b = 1 }";
      "passive component C { sync input port p: serial output port q: serial }";
      "struct S { a: U32 b: U32 }";
      "enum E { X Y }";
      "port P(a: U32 b: U32)";
      "constant c = { a = 1 b = 2 }";
      "constant a\n  = 1";
    ];
  List.iter
    (fun s -> test_string s ())
    [
      "port Cmd; port CmdResponse";
      "module M { constant a = 0; constant b = 1 }";
      "constant a = 0 @< doc\nconstant b = 1";
      "struct S { a: U32, b: U32 }";
      "struct S {\n  a: U32 @< doc\n  b: U32, @< doc\n}";
      "enum E {\n  X\n  Y\n}";
      "port P(\n  a: U32\n  b: U32\n)";
      "constant c = (1\n)";
      "constant a = 0\n@< doc\n";
    ]

(* The reserved words of fpp-check, which name nothing unless escaped with
   [$]. *)
let reserved_words =
  [
    "F32";
    "F64";
    "I16";
    "I32";
    "I64";
    "I8";
    "U16";
    "U32";
    "U64";
    "U8";
    "action";
    "active";
    "activity";
    "always";
    "array";
    "assert";
    "async";
    "at";
    "base";
    "block";
    "bool";
    "change";
    "choice";
    "command";
    "component";
    "connections";
    "constant";
    "container";
    "cpu";
    "default";
    "deployment";
    "diagnostic";
    "dictionary";
    "do";
    "drop";
    "else";
    "enter";
    "entry";
    "enum";
    "event";
    "every";
    "exit";
    "expand";
    "external";
    "false";
    "fatal";
    "format";
    "get";
    "group";
    "guard";
    "guarded";
    "health";
    "high";
    "hook";
    "id";
    "if";
    "implements";
    "import";
    "include";
    "initial";
    "input";
    "instance";
    "interface";
    "internal";
    "locate";
    "low";
    "machine";
    "match";
    "module";
    "omit";
    "on";
    "opcode";
    "orange";
    "output";
    "packet";
    "packets";
    "param";
    "passive";
    "phase";
    "port";
    "priority";
    "product";
    "queue";
    "queued";
    "record";
    "recv";
    "red";
    "ref";
    "reg";
    "request";
    "resp";
    "save";
    "send";
    "serial";
    "set";
    "severity";
    "signal";
    "size";
    "sizeof";
    "stack";
    "state";
    "string";
    "struct";
    "sync";
    "system";
    "telemetry";
    "template";
    "text";
    "throttle";
    "time";
    "topology";
    "true";
    "type";
    "unmatched";
    "update";
    "warning";
    "with";
    "yellow";
  ]

let test_reserved_words () =
  List.iter
    (fun w ->
      test_rejected ("constant " ^ w ^ " = 0") ();
      test_string ("constant $" ^ w ^ " = 0") ())
    reserved_words;
  test_string "constant seconds = 0; constant useconds = 1" ()

(* FPP 3.2 dropped the visibility of an instance specifier, and [private] and
   [public] are no longer reserved words. *)
let test_no_visibility () =
  test_rejected "topology T { private instance c }" ();
  test_rejected "topology T { public instance c }" ();
  test_string "constant private = 0; constant public = 1" ()

(* Module templates and their expansions, with and without arguments and an
   expanded member list. *)
let test_templates () =
  List.iter
    (fun s -> test_string s ())
    [
      "module template T { constant c = 0 }";
      "module template T() { }";
      "module template T(constant n: U32, type P, instance i: I) { }";
      "module template T(\n  constant n: U32\n  type P\n) { }";
      "module M { module template T { } }";
      "expand T";
      "expand T()";
      "expand M.T(constant 1 + 2, type string, instance .M.c)";
      "expand T { constant c = 0 }";
      "expand T(constant 0) { }";
      "module M { expand T }";
      "locate template T at \"T.fpp\"";
    ];
  List.iter
    (fun s -> test_rejected s ())
    [
      "module template T";
      "module template T(n: U32) { }";
      "module template T(constant n) { }";
      "module template T(instance i) { }";
      "expand T(1)";
      "expand T(constant)";
      "expand T(instance 0)";
      "passive component C { expand T }";
      "topology T { expand U }";
    ]

let with_files files f =
  let dir = Filename.temp_dir "fpp" "" in
  let path name = Filename.concat dir name in
  let write (name, content) =
    Out_channel.with_open_bin (path name) (fun oc -> output_string oc content)
  in
  Fun.protect
    ~finally:(fun () ->
      List.iter (fun (name, _) -> Sys.remove (path name)) files;
      Sys.rmdir dir)
    (fun () ->
      List.iter write files;
      f path)

let test_includes () =
  with_files
    [
      ("m.fpp", "module M {\n  include \"a.fppi\"\n}\nconstant z = 1\n");
      ("a.fppi", "include \"b.fppi\"\nconstant x = 1\n");
      ("b.fppi", "\nconstant y = 1\n");
    ]
    (fun path ->
      let tu = Fpp.parse_file ~includes:true (path "m.fpp") in
      let pos (n : _ Fpp.Ast.node) =
        (Filename.basename n.loc.file, n.loc.line)
      in
      let names =
        List.map
          (fun (c : Fpp.Ast.def_constant) -> (c.name.data, pos c.name))
          (Fpp.constants tu)
      in
      Alcotest.(check (list (pair string (pair string int))))
        "constants and their positions"
        [ ("y", ("b.fppi", 2)); ("x", ("a.fppi", 2)); ("z", ("m.fpp", 4)) ]
        names)

let test_include_errors () =
  with_files
    [ ("loop.fpp", "include \"loop.fpp\""); ("none.fpp", "include \"x\"") ]
    (fun path ->
      List.iter
        (fun name ->
          match Fpp.parse_file ~includes:true (path name) with
          | _ -> Alcotest.failf "%s: accepted" name
          | exception Fpp.Parse_error _ -> ())
        [ "loop.fpp"; "none.fpp" ])

(* ── Upstream tests ───────────────────────────────────────────────── *)

(* The fpp-syntax tests are the functions that [run] lists. Each runs
   fpp-syntax on its inputs, with the includes resolved when its options have
   [-e], and compares the output with a [.ref.txt]: the AST of the inputs, or
   nothing, when they parse, and the parse error otherwise. ofpp agrees with a
   test that has no error when it parses the inputs, and with one that has an
   error when it fails to parse them at the line and column of that error. *)

let syntax_root = Filename.concat Test_helpers.Upstream.dir "fpp-syntax"

(** The fpp-syntax tests ofpp gets wrong, with the reason. *)
let expected_failures : (string * string) list =
  [
    ( "fpp-syntax/include_cycle_1",
      "ofpp locates an include error at the keyword include" );
    ( "fpp-syntax/include_cycle_2",
      "ofpp locates an include error at the keyword include" );
    ( "fpp-syntax/include_missing_file",
      "ofpp locates an include error at the keyword include" );
    ( "fpp-syntax/include_parse_error",
      "ofpp locates a parse error at a later token" );
    ("fpp-syntax/parse_error", "ofpp locates a parse error at a later token");
  ]

type syntax_test = {
  name : string;
  includes : bool;
  files : string list;
  ref_txt : string;
}

(* The body of the shell function [name] in [run]. *)
let body run name =
  let rec find = function
    | l :: "{" :: rest when String.trim l = name ^ "()" ->
        let rec until_close acc = function
          | "}" :: _ | [] -> List.rev acc
          | l :: rest -> until_close (String.trim l :: acc) rest
        in
        until_close [] rest
    | _ :: rest -> find rest
    | [] -> Fmt.failwith "fpp-syntax/run: no function %s" name
  in
  find (String.split_on_char '\n' run)

let words l = String.split_on_char ' ' l |> List.filter (( <> ) "")
let options ws = List.exists (fun w -> w.[0] = '-' && String.contains w 'e') ws

(* A test calls [run_test OPTIONS INPUT [OUTPUT]] on [INPUT.fpp], or runs
   fpp-syntax on the [.fpp] files of its command and diffs a [.ref.txt]. *)
let syntax_test run name =
  let file f = Filename.concat syntax_root f in
  let test includes files out =
    {
      name;
      includes;
      files = List.map file files;
      ref_txt = Test_helpers.Upstream.read (file (out ^ ".ref.txt"));
    }
  in
  let lines = body run name in
  match
    List.find_map
      (fun l ->
        match words l with "run_test" :: args -> Some args | _ -> None)
      lines
  with
  | Some [ opts; input ] -> test (options [ opts ]) [ input ^ ".fpp" ] input
  | Some [ opts; input; out ] -> test (options [ opts ]) [ input ^ ".fpp" ] out
  | Some _ -> Fmt.failwith "fpp-syntax/run: %s: unknown run_test" name
  | None -> (
      let ws = List.concat_map words lines in
      let fpp = List.filter (fun w -> Filename.check_suffix w ".fpp") ws in
      let refs = List.filter (fun w -> Filename.check_suffix w ".ref.txt") ws in
      match (fpp, refs) with
      | _ :: _, [ r ] ->
          test (options ws) fpp (Filename.chop_suffix r ".ref.txt")
      | _ -> Fmt.failwith "fpp-syntax/run: %s: unknown test" name)

let syntax_tests () =
  let run_file = Filename.concat syntax_root "run" in
  let run = Test_helpers.Upstream.read run_file in
  List.map (syntax_test run) (Test_helpers.Upstream.tests run_file)

let has_error ref_txt =
  List.exists
    (String.starts_with ~prefix:"error:")
    (String.split_on_char '\n' ref_txt)

let syntax_disagreement t =
  let parse f = ignore (Fpp.parse_file ~includes:t.includes f) in
  match (List.iter parse t.files, has_error t.ref_txt) with
  | (), false -> None
  | (), true -> Some ("ofpp parses it; fpp-syntax reports\n" ^ t.ref_txt)
  | exception Fpp.Parse_error e when not (has_error t.ref_txt) ->
      Fmt.kstr Option.some "ofpp cannot parse it: %a" Fpp.pp_error e
  | exception Fpp.Parse_error e ->
      let positions = Test_helpers.Upstream.ref_positions t.ref_txt in
      if Test_helpers.Upstream.at positions ~file:e.file ~line:e.line ~col:e.col
      then None
      else
        Fmt.kstr Option.some
          "ofpp reports its parse error at another location:\n\
           %a\n\
           fpp-syntax:\n\
           %s"
          Fpp.pp_error e t.ref_txt

(* The other upstream files, of the code generators, only have to parse. The
   fpp-check tests are run by Test_check. *)
let rec fpp_files dir prefix =
  if not (Sys.file_exists dir && Sys.is_directory dir) then []
  else
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name ->
        let path = Filename.concat dir name in
        let rel = if prefix = "" then name else Filename.concat prefix name in
        if Sys.is_directory path then fpp_files path rel
        else if Filename.check_suffix name ".fpp" then [ (rel, path) ]
        else [])

let test_upstream_file abs_path () =
  match Fpp.parse_file abs_path with
  | _tu -> ()
  | exception Fpp.Parse_error e -> Alcotest.failf "%a" Fpp.pp_error e

let codegen_files =
  fpp_files (Filename.concat Test_helpers.Upstream.dir "codegen") "codegen"

let suite =
  ( "fpp",
    [
      Alcotest.test_case "empty" `Quick test_empty;
      Alcotest.test_case "constant" `Quick test_constant;
      Alcotest.test_case "module" `Quick test_module;
      Alcotest.test_case "enum" `Quick test_enum;
      Alcotest.test_case "struct" `Quick test_struct;
      Alcotest.test_case "array" `Quick test_array;
      Alcotest.test_case "port" `Quick test_port;
      Alcotest.test_case "passive_component" `Quick test_passive_component;
      Alcotest.test_case "active_component" `Quick test_active_component;
      Alcotest.test_case "queued_component" `Quick test_queued_component;
      Alcotest.test_case "component_with_ports" `Quick test_component_with_ports;
      Alcotest.test_case "component_with_commands" `Quick
        test_component_with_commands;
      Alcotest.test_case "component_with_telemetry" `Quick
        test_component_with_telemetry;
      Alcotest.test_case "component_with_events" `Quick
        test_component_with_events;
      Alcotest.test_case "component_with_params" `Quick
        test_component_with_params;
      Alcotest.test_case "instance" `Quick test_instance;
      Alcotest.test_case "topology" `Quick test_topology;
      Alcotest.test_case "connections" `Quick test_connections;
      Alcotest.test_case "annotations" `Quick test_annotations;
      Alcotest.test_case "multiline_string" `Quick test_multiline_string;
      Alcotest.test_case "continuation" `Quick test_continuation;
      Alcotest.test_case "sizeof" `Quick test_sizeof;
      Alcotest.test_case "shift" `Quick test_shift;
      Alcotest.test_case "implements" `Quick test_implements;
      Alcotest.test_case "deployment" `Quick test_deployment;
      Alcotest.test_case "action_list" `Quick test_action_list;
      Alcotest.test_case "do_braces" `Quick test_do_braces;
      Alcotest.test_case "choice_branches" `Quick test_choice_branches;
      Alcotest.test_case "dictionary_definitions" `Quick
        test_dictionary_definitions;
      Alcotest.test_case "action_list_spaces" `Quick
        (test_rejected "state machine M { state S { entry do { a b } } }");
      Alcotest.test_case "limits" `Quick test_limits;
      Alcotest.test_case "limits_spaces" `Quick
        (test_rejected
           "passive component C { telemetry X: F32 low { red 3 orange 2 } }");
      Alcotest.test_case "pattern_targets" `Quick test_pattern_targets;
      Alcotest.test_case "connection_positions" `Quick test_connection_positions;
      Alcotest.test_case "optional_prefix_positions" `Quick
        test_optional_prefix_positions;
      Alcotest.test_case "separators" `Quick test_separators;
      Alcotest.test_case "no_visibility" `Quick test_no_visibility;
      Alcotest.test_case "reserved_words" `Quick test_reserved_words;
      Alcotest.test_case "templates" `Quick test_templates;
      Alcotest.test_case "includes" `Quick test_includes;
      Alcotest.test_case "include_errors" `Quick test_include_errors;
    ]
    @ List.map
        (fun (rel, path) ->
          Alcotest.test_case rel `Quick (test_upstream_file path))
        codegen_files
    @ Test_helpers.Upstream.cases ~expected_failures
        (List.map
           (fun t -> ("fpp-syntax/" ^ t.name, lazy (syntax_disagreement t)))
           (syntax_tests ())) )
