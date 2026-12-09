open Cmdliner
open Console

(* --- Warnings table --- *)

(* The SM column is there when a warning is in a state machine. *)
let pp_warnings_table ppf (warnings : Fpp.Check.diagnostic list) =
  let text = View.text in
  let in_sm =
    List.exists (fun d -> Fpp.Check.state_machine_of d <> None) warnings
  in
  let sm_column x = if in_sm then [ x ] else [] in
  let columns =
    Table.(
      [ column (text ""); column (text "Location") ]
      @ sm_column (column (text "SM"))
      @ [ column (text "Warning") ])
  in
  let rows =
    List.map
      (fun (d : Fpp.Check.diagnostic) ->
        [
          View.role `Warning (text "!"); Fmt.kstr text "%a" Fpp.Ast.pp_loc d.loc;
        ]
        @ sm_column
            (text (Option.value ~default:"" (Fpp.Check.state_machine_of d)))
        @ [ text d.msg ])
      warnings
  in
  Fmt.pf ppf "%a@." View.pp (Table.view columns rows)

let pp_warnings ppf (warnings : Fpp.Check.diagnostic list) =
  match warnings with
  | [] -> ()
  | [ w ] -> Fmt.pf ppf "%a %a@." Common.pp_warn () Fpp.Check.pp_diagnostic w
  | _ -> pp_warnings_table ppf warnings

(* The errors of [diags], after printing the warnings on stdout and the errors
   on stderr. *)
let report diags =
  let with_severity s =
    List.filter (fun (d : Fpp.Check.diagnostic) -> d.severity = s) diags
  in
  let errors = with_severity `Error in
  let warnings = with_severity `Warning in
  pp_warnings Fmt.stdout warnings;
  List.iter
    (fun d -> Fmt.epr "%a %a@." Common.pp_err () Fpp.Check.pp_diagnostic d)
    errors;
  errors

(* --- Summary --- *)

(* The file given on the command line that [loc] is in or is included from. *)
let rec given_file (loc : Fpp.Ast.loc) =
  match loc.included_at with Some at -> given_file at | None -> loc.file

let plural n one many = if n = 1 then one else many

(* The definitions of [tu], as [-v] prints them. *)
let pp_counts ppf tu =
  let count ppf (n, one, many) = Fmt.pf ppf "%d %s" n (plural n one many) in
  Fmt.pf ppf " (%a, %a, %a)" count
    (List.length (Fpp.components tu), "component", "components")
    count
    (List.length (Fpp.state_machines tu), "state machine", "state machines")
    count
    (List.length (Fpp.topologies tu), "topology", "topologies")

(* The files and, with several, their number; [-v] adds the definitions of
   [tu] to the last line. *)
let pp_passed ~verbose files ppf tu =
  let counts ppf () = if verbose then pp_counts ppf tu in
  match files with
  | [ file ] -> Fmt.pf ppf "%a %s%a@." Common.pp_ok () file counts ()
  | _ ->
      List.iter (fun file -> Fmt.pf ppf "%a %s@." Common.pp_ok () file) files;
      Fmt.pf ppf "@.%a %d files ok%a@." Common.pp_ok () (List.length files)
        counts ()

(* The number of [files] that the errors at [locs] are in, out of all. *)
let pp_failed files ppf locs =
  let failed = List.sort_uniq String.compare (List.map given_file locs) in
  let n = List.length files in
  Fmt.pf ppf "@.%a %d/%d %s failed@." Common.pp_err () (List.length failed) n
    (plural n "file" "files")

(* [files] checked as one unit: their errors and the summary of the check. *)
let run ~verbose ~warning_spec ~error_spec files =
  let config = Fpp.Check.config ~warning_spec ~error_spec in
  let failed locs =
    Fmt.pr "%a" (pp_failed files) locs;
    1
  in
  match Fpp.parse_files files with
  | Error errors ->
      Common.print_parse_errors errors;
      failed (List.map (fun (e : Fpp.error) -> e.loc) errors)
  | Ok tu -> (
      match report (Fpp.Check.run config tu) with
      | [] ->
          Fmt.pr "%a" (pp_passed ~verbose files) tu;
          0
      | errors ->
          failed (List.map (fun (d : Fpp.Check.diagnostic) -> d.loc) errors))

(* --- Arguments --- *)

let verbose_t =
  Arg.(
    value & flag
    & info [ "v"; "verbose" ]
        ~doc:
          "Print the number of components, state machines and topologies that \
           the files define.")

let spec_conv =
  let parse s =
    Result.map_error (fun msg -> `Msg msg) (Fpp.Check.parse_spec s)
  in
  Arg.conv (parse, Fpp.Check.pp_spec)

(* Each analysis by its name and its abbreviation, as "a, b and c". *)
let analyses_doc =
  let doc a =
    Fmt.str "$(b,%s) ($(b,%s))"
      (Fpp.Check.string_of_analysis a)
      (Fpp.Check.abbreviation a)
  in
  match List.rev_map doc Fpp.Check.all_analyses with
  | [] -> ""
  | last :: rest -> String.concat ", " (List.rev rest) ^ " and " ^ last

let warning_spec_t =
  let doc =
    "Enable or disable analyses. $(docv) is a comma-separated list of \
     analyses, each prefixed with $(b,-) to disable it or with $(b,+), or \
     nothing, to enable it; $(b,all) or $(b,A) names every analysis. A $(docv) \
     that starts with $(b,-) must be attached to the option, as in \
     $(b,-w-cov). The analyses are " ^ analyses_doc ^ "."
  in
  let open Arg in
  value & opt_all spec_conv [] & info [ "w"; "warning" ] ~doc ~docv:"SPEC"

let error_spec_t =
  let doc =
    "Report the warnings of the analyses in $(docv) as errors, in the syntax \
     of $(b,-w). An analysis that $(b,-w) disables stays disabled."
  in
  let open Arg in
  value & opt_all spec_conv [] & info [ "e"; "error" ] ~doc ~docv:"SPEC"

let term =
  let main () verbose warning_specs error_specs files =
    let warning_spec = List.concat warning_specs in
    let error_spec = List.concat error_specs in
    run ~verbose ~warning_spec ~error_spec files
  in
  Term.(
    const main $ Common.setup_t $ verbose_t $ warning_spec_t $ error_spec_t
    $ Common.files_t ~doc:"FPP files to check.")

let cmd =
  let info =
    Cmd.info "check" ~exits:Common.exits ~doc:"Check FPP files."
      ~man:
        [
          `S "DESCRIPTION";
          `P
            "Parse FPP files and report the errors that fpp-check reports, and \
             the warnings of the analyses that $(b,-w) lists.";
          `P
            "Several files are checked as one translation unit, so names \
             resolve across files.";
          `P
            "Every analysis runs by default. $(b,-w) enables or disables \
             analyses, and $(b,-e) reports their warnings as errors.";
          `S "EXAMPLES";
          `P "$(iname) Components/*/*.fpp";
          `Noblank;
          `Pre "  Check the files together.";
          `P "$(iname) -w-cov model.fpp";
          `Noblank;
          `Pre "  Run every analysis but coverage.";
          `P "$(iname) -w-all,+deadlock model.fpp";
          `Noblank;
          `Pre "  Run the deadlock analysis only.";
          `P "$(iname) -e all model.fpp";
          `Noblank;
          `Pre "  Report every warning as an error.";
          `P "$(iname) -e cov,dea -w-sha model.fpp";
          `Noblank;
          `Pre "  Report coverage and deadlock as errors, and skip shadowing.";
        ]
  in
  Cmd.v info term
