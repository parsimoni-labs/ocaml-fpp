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
}

let failed file =
  { file; status = `Fail; components = 0; state_machines = 0; topologies = 0 }

let check_file config file =
  match Common.parse_file file with
  | None -> failed file
  | Some tu ->
      let errors, _warnings = report (Fpp.Check.run config tu) in
      if errors <> [] then failed file
      else
        {
          file;
          status = `Ok;
          components = List.length (Fpp.components tu);
          state_machines = List.length (Fpp.state_machines tu);
          topologies = List.length (Fpp.topologies tu);
        }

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
  Arg.(
    value & flag
    & info [ "v"; "verbose" ]
        ~doc:
          "With one $(b,FILE), print the number of components, state machines \
           and topologies it defines.")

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
    "Enable or disable analyses. $(docv) is a comma-separated list of \
     analyses, each prefixed with $(b,-) to disable it or with $(b,+), or \
     nothing, to enable it; $(b,all) or $(b,A) names every analysis. A $(docv) \
     that starts with $(b,-) must be attached to the option, as in \
     $(b,-w-cov). The analyses are $(b,coverage) ($(b,cov)), $(b,liveness) \
     ($(b,liv)), $(b,unused) ($(b,unu)), $(b,shadowing) ($(b,sha)), \
     $(b,deadlock) ($(b,dea)), $(b,unconnected) ($(b,unc)) and $(b,sync_cycle) \
     ($(b,syn))."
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
