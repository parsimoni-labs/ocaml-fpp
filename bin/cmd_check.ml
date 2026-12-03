open Cmdliner
open Console

(* --- Warnings table --- *)

let pp_warnings_table ppf (warnings : Fpp.Check.diagnostic list) =
  let text = View.text in
  let columns =
    Table.
      [
        column (text "");
        column (text "Location");
        column (text "SM");
        column (text "Warning");
      ]
  in
  let rows =
    List.map
      (fun (d : Fpp.Check.diagnostic) ->
        [
          View.role `Warning (text "!");
          Fmt.kstr text "%s:%d:%d" d.loc.file d.loc.line d.loc.col;
          text d.sm_name;
          text d.msg;
        ])
      warnings
  in
  Fmt.pf ppf "%a@." View.pp (Table.view columns rows)

let pp_warnings ppf (warnings : Fpp.Check.diagnostic list) =
  match warnings with
  | [] -> ()
  | [ w ] -> Fmt.pf ppf "%a %a@." Common.pp_warn () Fpp.Check.pp_diagnostic w
  | _ -> pp_warnings_table ppf warnings

(* Errors and warnings of [diags], after printing the warnings on stdout and
   the errors on stderr. *)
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
  (errors, warnings)

(* --- One file --- *)

type file_result = {
  file : string;
  status : [ `Ok | `Fail ];
  components : int;
  state_machines : int;
  topologies : int;
  warnings : int;
}

let failed file ~warnings =
  {
    file;
    status = `Fail;
    components = 0;
    state_machines = 0;
    topologies = 0;
    warnings;
  }

let check_file config file =
  match Fpp.parse_file file with
  | tu ->
      let errors, warnings = report (Fpp.Check.run config tu) in
      if errors <> [] then failed file ~warnings:(List.length warnings)
      else
        {
          file;
          status = `Ok;
          components = List.length (Fpp.components tu);
          state_machines = List.length (Fpp.state_machines tu);
          topologies = List.length (Fpp.topologies tu);
          warnings = List.length warnings;
        }
  | exception Fpp.Parse_error e ->
      Fmt.epr "%a %a@." Common.pp_err () Fpp.pp_error e;
      failed file ~warnings:0

let pp_file_result ~verbose r =
  if r.status = `Fail then ()
  else if verbose then
    Fmt.pr "%a %s (%d component%s, %d state machine%s, %d topolog%s)@."
      Common.pp_ok () r.file r.components
      (if r.components <> 1 then "s" else "")
      r.state_machines
      (if r.state_machines <> 1 then "s" else "")
      r.topologies
      (if r.topologies <> 1 then "ies" else "y")
  else Fmt.pr "%a %s@." Common.pp_ok () r.file

(* --- Several files, merged --- *)

let check_merged config files =
  match Common.parse_files files with
  | None -> 1
  | Some per_file ->
      let errors, _ = report (Fpp.Check.run config (Common.merge per_file)) in
      if errors <> [] then (
        let file_set =
          List.fold_left
            (fun acc (d : Fpp.Check.diagnostic) ->
              if List.mem d.loc.file acc then acc else d.loc.file :: acc)
            [] errors
          |> List.rev
        in
        Fmt.pr "@.%a %d/%d file%s failed@." Common.pp_err ()
          (List.length file_set) (List.length files)
          (if List.length files <> 1 then "s" else "");
        1)
      else (
        List.iter
          (fun (file, _) -> Fmt.pr "%a %s@." Common.pp_ok () file)
          per_file;
        if List.length files > 1 then
          Fmt.pr "@.%a %d files ok@." Common.pp_ok () (List.length files);
        0)

let run ~verbose ~warning_spec ~error_spec files =
  let config = Fpp.Check.config ~warning_spec ~error_spec in
  match files with
  | [ _ ] ->
      let results = List.map (check_file config) files in
      List.iter (pp_file_result ~verbose) results;
      if List.exists (fun r -> r.status = `Fail) results then (
        Fmt.pr "@.%a 1/1 file failed@." Common.pp_err ();
        1)
      else 0
  | _ -> check_merged config files

(* --- Arguments --- *)

let verbose_t =
  Arg.(value & flag & info [ "v"; "verbose" ] ~doc:"Show detailed output.")

let spec_conv =
  let parse s =
    match Fpp.Check.parse_spec s with
    | Ok ds -> Ok ds
    | Error msg -> Error (`Msg msg)
  in
  let pp ppf ds =
    let pp_directive ppf = function
      | Fpp.Check.Enable a -> Fmt.pf ppf "+%s" (Fpp.Check.string_of_analysis a)
      | Fpp.Check.Disable a -> Fmt.pf ppf "-%s" (Fpp.Check.string_of_analysis a)
      | Fpp.Check.Enable_all -> Fmt.string ppf "+all"
      | Fpp.Check.Disable_all -> Fmt.string ppf "-all"
    in
    Fmt.(list ~sep:comma pp_directive) ppf ds
  in
  Arg.conv (parse, pp)

let warning_spec_t =
  let doc =
    "Warning specification. Comma-separated list of analyses to enable or \
     disable. Prefix with $(b,-) to disable, $(b,+) or bare name to enable. \
     Use $(b,all) or $(b,A) for all analyses. Names: $(b,coverage) ($(b,cov)), \
     $(b,liveness) ($(b,liv)), $(b,unused) ($(b,unu)), $(b,shadowing) \
     ($(b,sha)), $(b,deadlock) ($(b,dea)), $(b,completeness) ($(b,com)), \
     $(b,unconnected) ($(b,unc)), $(b,sync_cycle) ($(b,syn))."
  in
  let open Arg in
  value & opt_all spec_conv [] & info [ "w"; "warning" ] ~doc ~docv:"SPEC"

let error_spec_t =
  let doc =
    "Error promotion specification. Same syntax as $(b,-w). Promotes enabled \
     analyses to error level, causing a non-zero exit code when triggered. An \
     analysis disabled by $(b,-w) cannot be promoted."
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
    Cmd.info "check" ~doc:"Parse and validate FPP files."
      ~man:
        [
          `S "DESCRIPTION";
          `P
            "Parse one or more FPP files and run static analysis. Reports \
             errors (duplicate names, missing initial transitions, undefined \
             references, unreachable states, choice cycles, type mismatches) \
             and warnings (signal coverage gaps, liveness issues).";
          `P
            "When multiple files are given, they are merged into a single \
             translation unit before checking, so cross-file references \
             resolve correctly.";
          `P
            "All warning-level analyses run by default. Use $(b,-w) to \
             selectively enable or disable analyses, and $(b,-e) to promote \
             warnings to errors.";
          `S "EXAMPLES";
          `P "$(iname) Components/**/*.fpp";
          `P "$(iname) -w -cov model.fpp";
          `Noblank;
          `Pre "  Disable the coverage analysis.";
          `P "$(iname) -e all model.fpp";
          `Noblank;
          `Pre "  Promote all warnings to errors.";
          `P "$(iname) -w -all,+deadlock model.fpp";
          `Noblank;
          `Pre "  Only run the deadlock analysis.";
          `P "$(iname) -e cov,dea -w -sha model.fpp";
          `Noblank;
          `Pre "  Promote coverage and deadlock to errors, disable shadowing.";
        ]
  in
  Cmd.v info term
