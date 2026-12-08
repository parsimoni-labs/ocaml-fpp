(** Conformance with the upstream fpp-check tests vendored under
    [upstream/fpp-check] by [scripts/sync_upstream.ml].

    Each directory with a [tests.sh] holds the tests that file lists. Test [t]
    checks [t.fpp], and [t.ref.txt] is what fpp-check prints on it: nothing when
    it accepts the input, an error otherwise. ofpp agrees with an empty
    [t.ref.txt] when it reports no error, and with an error when one of its
    errors is on the line of that error: the location fpp-check prints before
    [error:], or any line [t.ref.txt] points at when it prints none. Warnings do
    not count. A test that ofpp gets wrong must be in {!expected_failures}, and
    a test listed there must still disagree. *)

let upstream_dir =
  let dir = Filename.dirname Sys.executable_name in
  let candidates =
    [ Filename.concat dir "upstream"; "test/upstream"; "upstream" ]
  in
  List.find_opt (fun d -> Sys.file_exists d && Sys.is_directory d) candidates
  |> Option.value ~default:"upstream"

let root = Filename.concat upstream_dir "fpp-check"

(* ── How upstream runs a test ─────────────────────────────────────── *)

(** The directories whose [run.sh] changes how fpp-check runs their tests, and
    the files each test checks before its own. A directory with a [run.sh] that
    is not listed here fails the suite. *)
let run_sh =
  [
    (* [ok] checks fpp-syntax/test/state-machine.fpp, vendored as ok.fpp. *)
    ("state_machine", []);
    (* Some tests also diff the -u report of unconnected ports, which is not
       compared: ofpp reports unconnected input ports as warnings. *)
    ("template", []);
    ("unconnected", []);
    ("tlm_packets", [ "instances.fpp" ]);
  ]

(* ── Expected failures ────────────────────────────────────────────── *)

(** The tests ofpp gets wrong, with the reason. *)
let cycle = "use-def cycle not reported at the definition that starts it"

let packet_set = "packet set error not reported at the packet set"

let expected_failures =
  [
    (* ofpp reports the error at a line fpp-check does not point at *)
    ("cycle/array", cycle);
    ("cycle/constant_2", cycle);
    ("cycle/struct", cycle);
    ("interface/cycles", cycle);
    ("top_import/shadowed_error", cycle);
    ( "state_machine/transition_graph/choice_cycle",
      "choice cycle not reported at the choice that starts it" );
    ( "interface/async_port_in_passive",
      "async port of an imported interface not reported at the port" );
    ( "template/duplicate_def",
      "definition of an expansion not taken as the redefinition" );
    ("tlm_packets/channel_neither_used_nor_omitted", packet_set);
    ("tlm_packets/channel_used_and_omitted", packet_set);
  ]

(* ── Running ofpp ─────────────────────────────────────────────────── *)

(* The errors of fpp-check, without the analyses of ofpp. *)
let config =
  Fpp.Check.config ~warning_spec:[ Fpp.Check.Disable_all ] ~error_spec:[]

type error = { file : string; line : int; text : string }

(* The errors of ofpp on [files], checked together as [ofpp check] does, or
   the parse error that stops it. *)
let errors files =
  match List.map (Fpp.parse_file ~includes:true) files with
  | tus ->
      let tu_members =
        List.concat_map
          (fun (tu : Fpp.Ast.translation_unit) -> tu.tu_members)
          tus
      in
      Fpp.Check.run config { Fpp.Ast.tu_members }
      |> List.filter_map (fun (d : Fpp.Check.diagnostic) ->
          if d.severity = `Error then
            Some
              {
                file = d.loc.file;
                line = d.loc.line;
                text = Fmt.str "%a" Fpp.Check.pp_diagnostic d;
              }
          else None)
      |> Result.ok
  | exception Fpp.Parse_error e -> Error e

(* ── Discovery ────────────────────────────────────────────────────── *)

type test = { name : string; files : string list; ref_txt : string }

let read path = In_channel.with_open_bin path In_channel.input_all

(* The tests of [tests.sh]: the words between the quotes of [tests="..."]. *)
let names tests_sh =
  match String.split_on_char '"' (read tests_sh) with
  | _ :: names :: _ ->
      String.split_on_char '\n' names
      |> List.map String.trim
      |> List.filter (( <> ) "")
  | _ -> Fmt.failwith "%s: no tests=\"...\"" tests_sh

let rec dirs rel =
  Sys.readdir (Filename.concat root rel)
  |> Array.to_list |> List.sort String.compare
  |> List.concat_map (fun name ->
      let rel = if rel = "" then name else rel ^ "/" ^ name in
      if Sys.is_directory (Filename.concat root rel) then rel :: dirs rel
      else [])

let tests () =
  List.concat_map
    (fun dir ->
      let file name = Filename.concat (Filename.concat root dir) name in
      if not (Sys.file_exists (file "tests.sh")) then []
      else
        let before =
          match List.assoc_opt dir run_sh with
          | Some before -> before
          | None when Sys.file_exists (file "run.sh") ->
              Fmt.failwith "%s/run.sh: not in Test_check.run_sh" dir
          | None -> []
        in
        List.map
          (fun t ->
            {
              name = dir ^ "/" ^ t;
              files = List.map file (before @ [ t ^ ".fpp" ]);
              ref_txt = read (file (t ^ ".ref.txt"));
            })
          (names (file "tests.sh")))
    (dirs "")

(* ── Verdict ──────────────────────────────────────────────────────── *)

(* The file base name and line of [word] if it is [path.fpp:line.col]. *)
let position word =
  match String.rindex_opt word ':' with
  | None -> None
  | Some i -> (
      let path = String.sub word 0 i in
      let pos = String.sub word (i + 1) (String.length word - i - 1) in
      match String.split_on_char '.' pos with
      | [ line; _ ]
        when Filename.check_suffix path ".fpp"
             || Filename.check_suffix path ".fppi" ->
          Option.map
            (fun line -> (Filename.basename path, line))
            (int_of_string_opt line)
      | _ -> None)

let positions lines =
  List.concat_map (String.split_on_char ' ') lines |> List.filter_map position

(* The lines that fpp-check reports its error at. fpp-check prints the location
   of the error, then any template expansions that lead to it, before the line
   [error: ...]; the notes after it point at other lines. An error with no
   location, such as a conflict between two instances, has only notes, and all
   their lines count. *)
let ref_lines ref_txt =
  let lines = String.split_on_char '\n' ref_txt in
  let rec before_error acc = function
    | [] -> List.rev acc
    | l :: _ when String.starts_with ~prefix:"error:" l -> List.rev acc
    | l :: rest -> before_error (l :: acc) rest
  in
  match positions (before_error [] lines) with
  | main :: _ -> [ main ]
  | [] -> positions lines

let texts errs = String.concat "\n" (List.map (fun e -> e.text) errs)

(* [None] when ofpp agrees with fpp-check on [t], or why it does not. Every
   input of the fpp-check tests parses, so a parse error never agrees. *)
let disagreement t =
  match (t.ref_txt, errors t.files) with
  | _, Error e -> Fmt.kstr Option.some "ofpp cannot parse it: %a" Fpp.pp_error e
  | "", Ok [] -> None
  | "", Ok errs -> Some ("fpp-check accepts it; ofpp reports\n" ^ texts errs)
  | _, Ok [] -> Some ("ofpp accepts it; fpp-check reports\n" ^ t.ref_txt)
  | _, Ok errs ->
      let lines = ref_lines t.ref_txt in
      let at e = List.mem (Filename.basename e.file, e.line) lines in
      if lines = [] || List.exists at errs then None
      else
        Fmt.kstr Option.some
          "no error of ofpp is at the line of fpp-check's error:\n%s\nofpp:\n%s"
          t.ref_txt (texts errs)

let test_case t =
  Alcotest.test_case t.name `Quick (fun () ->
      match (disagreement t, List.assoc_opt t.name expected_failures) with
      | None, None | Some _, Some _ -> ()
      | Some why, None -> Alcotest.failf "%s: %s" t.name why
      | None, Some reason ->
          Alcotest.failf
            "%s agrees with fpp-check: remove it from expected_failures (%s)"
            t.name reason)

let test_expected_failures tests () =
  List.iter
    (fun (name, _) ->
      if not (List.exists (fun t -> t.name = name) tests) then
        Alcotest.failf "expected_failures: %s is not an upstream test" name)
    expected_failures

(* fpp-check prints its error at the location before [error:], then notes. *)
let test_ref_lines () =
  let loc = "[ local path prefix ]/compiler/tools/fpp-check/test/d/t.fpp" in
  let check name expected ref_txt =
    Alcotest.(check (list (pair string int))) name expected (ref_lines ref_txt)
  in
  check "error with notes"
    [ ("t.fpp", 3) ]
    (String.concat "\n"
       [
         "fpp-check";
         loc ^ ":3.5";
         "    constant c = 1";
         "    ^";
         "  expanded at " ^ loc ^ ":6.1";
         "error: redefinition of symbol c";
         "previous definition is here:";
         loc ^ ":8.1";
       ]);
  check "error without location"
    [ ("t.fpp", 2); ("t.fpp", 1) ]
    (String.concat "\n"
       [
         "fpp-check";
         "error: base ID 256 for instance a lies inside the ID range of b";
         "a is defined here";
         loc ^ ":2.1";
         "b is defined here";
         loc ^ ":1.1";
       ])

let suite =
  let tests = tests () in
  ( "check",
    Alcotest.test_case "expected_failures" `Quick (test_expected_failures tests)
    :: Alcotest.test_case "ref_lines" `Quick test_ref_lines
    :: List.map test_case tests )
