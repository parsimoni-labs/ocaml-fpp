(** Conformance with the upstream fpp-check tests vendored under
    [upstream/fpp-check] by [scripts/sync_upstream.ml].

    Each directory with a [tests.sh] holds the tests that file lists. Test [t]
    checks [t.fpp], and [t.ref.txt] is what fpp-check prints on it: nothing when
    it accepts the input, an error otherwise. ofpp agrees with an empty
    [t.ref.txt] when it reports no error, and with an error when one of its
    errors is at the line and column of the location fpp-check prints before
    [error:], or on any line [t.ref.txt] points at when it prints none there.
    Warnings do not count. When upstream also writes the report of
    [fpp-check -u] to [t-unconnected.ref.txt], the warnings of ofpp about
    unconnected ports name the same ports. A test that ofpp gets wrong must be
    in {!expected_failures}, and a test listed there must still disagree. *)

let root = Filename.concat Test_helpers.Upstream.dir "fpp-check"

(* ── How upstream runs a test ─────────────────────────────────────── *)

(** The directories whose [run.sh] changes how fpp-check runs their tests, and
    the files each test checks before its own. A directory with a [run.sh] that
    is not listed here fails the suite. *)
let run_sh =
  [
    (* [ok] checks fpp-syntax/test/state-machine.fpp, vendored as ok.fpp. *)
    ("state_machine", []);
    (* Some tests also diff the -u report of unconnected ports. *)
    ("template", []);
    ("unconnected", []);
    ("tlm_packets", [ "instances.fpp" ]);
  ]

(* ── Expected failures ────────────────────────────────────────────── *)

(** The tests ofpp gets wrong, with the reason. *)

let expected_failures : (string * string) list = []

(* ── Running ofpp ─────────────────────────────────────────────────── *)

(* The errors of fpp-check, without the analyses of ofpp. *)
let config =
  Fpp.Check.config ~warning_spec:[ Fpp.Check.Disable_all ] ~error_spec:[]

type error = { file : string; line : int; col : int; text : string }

(* [files] checked together, as [ofpp check] does. *)
let parse files =
  let tus = List.map (Fpp.parse_file ~includes:true) files in
  {
    Fpp.Ast.tu_members =
      List.concat_map (fun (tu : Fpp.Ast.translation_unit) -> tu.tu_members) tus;
  }

(* The errors of ofpp on [files], or the parse error that stops it. *)
let errors files =
  match parse files with
  | tu ->
      Fpp.Check.run config tu
      |> List.filter_map (fun (d : Fpp.Check.diagnostic) ->
          if d.severity = `Error then
            Some
              {
                file = d.loc.file;
                line = d.loc.line;
                col = d.loc.col;
                text = Fmt.str "%a" Fpp.Check.pp_diagnostic d;
              }
          else None)
      |> Result.ok
  | exception Fpp.Parse_error e -> Error e

(* ── Discovery ────────────────────────────────────────────────────── *)

type test = {
  name : string;
  files : string list;
  ref_txt : string;
  unconnected : string option;  (** The report of [fpp-check -u], if any. *)
}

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
            let unconnected = file (t ^ "-unconnected.ref.txt") in
            {
              name = dir ^ "/" ^ t;
              files = List.map file (before @ [ t ^ ".fpp" ]);
              ref_txt = Test_helpers.Upstream.read (file (t ^ ".ref.txt"));
              unconnected =
                (if Sys.file_exists unconnected then
                   Some (Test_helpers.Upstream.read unconnected)
                 else None);
            })
          (Test_helpers.Upstream.tests (file "tests.sh")))
    (dirs "")

(* ── Verdict ──────────────────────────────────────────────────────── *)

let texts errs = String.concat "\n" (List.map (fun e -> e.text) errs)

(* The report of [fpp-check -u]: a block for each topology with unconnected
   ports, in no particular order, a line for each port, in order. *)
let report blocks =
  List.sort compare blocks
  |> List.concat_map (fun (t, ports) ->
      (("Topology " ^ t ^ ":") :: List.map (fun p -> "  " ^ p) ports) @ [ "" ])
  |> String.concat "\n"

let parse_report txt =
  let rec ports acc = function
    | p :: rest when String.starts_with ~prefix:"  " p ->
        ports (String.trim p :: acc) rest
    | rest -> (List.rev acc, rest)
  in
  let rec blocks acc = function
    | [] -> List.rev acc
    | line :: rest when String.starts_with ~prefix:"Topology " line ->
        let name = String.sub line 9 (String.length line - 10) in
        let ps, rest = ports [] rest in
        blocks ((name, ps) :: acc) rest
    | _ :: rest -> blocks acc rest
  in
  blocks [] (String.split_on_char '\n' txt)

let unconnected_config =
  Fpp.Check.config
    ~warning_spec:
      [ Fpp.Check.Disable_all; Fpp.Check.Enable Fpp.Check.Unconnected ]
    ~error_spec:[]

(* The quoted port of an unconnected warning, by topology. *)
let unconnected_ports files =
  let port msg =
    match String.split_on_char '\'' msg with _ :: p :: _ -> p | _ -> msg
  in
  let topology (d : Fpp.Check.diagnostic) =
    match String.index_opt d.sm_name '.' with
    | Some i -> String.sub d.sm_name (i + 1) (String.length d.sm_name - i - 1)
    | None -> d.sm_name
  in
  let tbl = Hashtbl.create 8 in
  Fpp.Check.run unconnected_config (parse files)
  |> List.iter (fun (d : Fpp.Check.diagnostic) ->
      if d.severity = `Warning then
        let t = topology d in
        let ps = Option.value ~default:[] (Hashtbl.find_opt tbl t) in
        Hashtbl.replace tbl t (port d.msg :: ps));
  Hashtbl.fold (fun t ps acc -> (t, List.sort_uniq compare ps) :: acc) tbl []

(* [None] when ofpp warns about the unconnected ports that [fpp-check -u]
   reports. *)
let unconnected_disagreement t =
  match t.unconnected with
  | None -> None
  | Some ref_txt ->
      let ofpp = unconnected_ports t.files in
      let expected = report (parse_report ref_txt) and got = report ofpp in
      if String.equal expected got then None
      else
        Fmt.kstr Option.some "fpp-check -u reports\n%s\nofpp reports\n%s"
          expected got

(* [None] when ofpp agrees with fpp-check on [t], or why it does not. Every
   input of the fpp-check tests parses, so a parse error never agrees. *)
let error_disagreement t =
  match (t.ref_txt, errors t.files) with
  | _, Error e -> Fmt.kstr Option.some "ofpp cannot parse it: %a" Fpp.pp_error e
  | "", Ok [] -> None
  | "", Ok errs -> Some ("fpp-check accepts it; ofpp reports\n" ^ texts errs)
  | _, Ok [] -> Some ("ofpp accepts it; fpp-check reports\n" ^ t.ref_txt)
  | _, Ok errs ->
      let positions = Test_helpers.Upstream.ref_positions t.ref_txt in
      let at e =
        Test_helpers.Upstream.at positions ~file:e.file ~line:e.line ~col:e.col
      in
      if positions = [] || List.exists at errs then None
      else
        Fmt.kstr Option.some
          "no error of ofpp is at the location of fpp-check's error:\n\
           %s\n\
           ofpp:\n\
           %s"
          t.ref_txt (texts errs)

let disagreement t =
  match error_disagreement t with
  | None -> unconnected_disagreement t
  | why -> why

(* fpp-check prints its error at the location before [error:], then notes. *)
let test_ref_positions () =
  let loc = "[ local path prefix ]/compiler/tools/fpp-check/test/d/t.fpp" in
  let check name expected ref_txt =
    Alcotest.(check (list (triple string int (option int))))
      name expected
      (List.map
         (fun (p : Test_helpers.Upstream.position) -> (p.file, p.line, p.col))
         (Test_helpers.Upstream.ref_positions ref_txt))
  in
  check "error with notes"
    [ ("t.fpp", 3, Some 5) ]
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
    [ ("t.fpp", 2, None); ("t.fpp", 1, None) ]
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
  let verdicts =
    List.map (fun t -> (t.name, lazy (disagreement t))) (tests ())
  in
  ( "check",
    Alcotest.test_case "ref_positions" `Quick test_ref_positions
    :: Test_helpers.Upstream.cases ~expected_failures verdicts )
