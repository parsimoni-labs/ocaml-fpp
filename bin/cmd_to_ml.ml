open Cmdliner

let mli_path_of ml_path =
  if Filename.check_suffix ml_path ".ml" then
    Filename.chop_suffix ml_path ".ml" ^ ".mli"
  else ml_path ^ "i"

(* What [run] generates from [tu]: the topologies [topologies] and one entry
   point on [target] for them, or else the state machine [sm_name], or every
   one, and every topology. *)
let job tu ~sm_name ~target ~topologies =
  match topologies with
  | [] ->
      Fpp.Gen_ml.Library
        {
          sms = Common.state_machines ~names:(Option.to_list sm_name) tu;
          topologies = Common.topologies ~names:[] tu;
        }
  | names ->
      Unikernel { topologies = Common.topologies ~names tu; names; target }

let run ~output ~sm_name ~target ~topologies files =
  match Common.parse_files files with
  | None -> 1
  | Some tu -> (
      let tu = Fpp.expand tu in
      let job = job tu ~sm_name ~target ~topologies in
      match Fpp.Gen_ml.v tu job with
      | Error errors ->
          List.iter
            (fun d ->
              Fmt.epr "%a %a@." Common.pp_err () Fpp.Check.pp_diagnostic d)
            errors;
          1
      | Ok file -> (
          match Fmt.str "%a" Fpp.Gen_ml.pp_ml file with
          | exception Invalid_argument msg ->
              Fmt.epr "%a %s@." Common.pp_err () msg;
              1
          | text ->
              (match job with
              | Library _ -> Common.write_output output text
              | Unikernel _ ->
                  let path = Option.value output ~default:"main.ml" in
                  Common.write_output (Some path) text;
                  Common.write_file (mli_path_of path)
                    (Fmt.str "%a" Fpp.Gen_ml.pp_mli file));
              0))

let topologies_t =
  let parse s =
    Ok (String.split_on_char ',' s |> List.filter (fun s -> s <> ""))
  in
  let pp ppf names = Fmt.(list ~sep:comma string) ppf names in
  let topo_conv = Arg.conv (parse, pp) in
  Arg.(
    value & opt_all topo_conv []
    & info [ "topologies" ] ~docv:"NAMES"
        ~doc:
          "Generate only the topologies in $(docv), a comma-separated list, \
           and one $(b,Mirage_runtime) entry point for them. With several \
           names, each topology is in a module named after it.")

(* The names of the targets, as the documentation lists them. *)
let targets_doc =
  match
    List.rev_map
      (fun t -> Fmt.str "$(b,%s)" (Fpp.Gen_ml.string_of_target t))
      Fpp.Gen_ml.targets
  with
  | [] -> ""
  | last :: rev -> String.concat ", " (List.rev rev) ^ " or " ^ last

let target_t =
  let parse s =
    match Fpp.Gen_ml.target_of_string s with
    | Some t -> Ok t
    | None -> Fmt.error_msg "unknown target %S" s
  in
  let pp ppf t = Fmt.string ppf (Fpp.Gen_ml.string_of_target t) in
  let target_conv = Arg.conv (parse, pp) in
  Arg.(
    value
    & opt target_conv Fpp.Gen_ml.Unix
    & info [ "target"; "t" ] ~docv:"TARGET"
        ~doc:
          ("Generate the entry point of $(b,--topologies) for $(docv), which \
            selects its main loop module. $(docv) is " ^ targets_doc ^ "."))

let term =
  let main () output sm_name target topologies_lists files =
    let topologies = List.concat topologies_lists in
    run ~output ~sm_name ~target ~topologies files
  in
  Term.(
    const main $ Common.setup_t
    $ Common.output_t
        ~doc:
          "Write the code to $(docv). Without $(b,-o), the code goes to \
           stdout, or to $(b,main.ml) with $(b,--topologies). With \
           $(b,--topologies), the interface goes next to it, with the \
           $(b,.mli) extension."
    $ Common.sm_name_t
        ~doc:
          "Only output the state machine named $(docv), and the topologies. \
           Ignored with $(b,--topologies)."
    $ target_t $ topologies_t
    $ Common.files_t ~doc:"FPP files to generate OCaml from.")

let cmd =
  let info =
    Cmd.info "to-ml" ~exits:Common.exits
      ~doc:"Generate OCaml modules from state machines and topologies."
      ~man:
        [
          `S "DESCRIPTION";
          `P
            "Parse FPP files and generate OCaml from their state machines and \
             topologies. A state machine becomes a module with a state GADT \
             and a $(b,Make) functor over its actions and guards. A topology \
             becomes the functor applications of its instances and one lazy \
             binding per connection graph.";
          `S "EXAMPLES";
          `P "$(iname) model.fpp";
          `Noblank;
          `Pre "  Print the code of every state machine and topology.";
          `P "$(iname) --sm M model.fpp";
          `Noblank;
          `Pre "  Print the code of the state machine M and of the topologies.";
          `P "$(iname) --topologies T model.fpp";
          `Noblank;
          `Pre "  Write T and its entry point to main.ml and main.mli.";
          `P "$(iname) --topologies T1,T2 model.fpp";
          `Noblank;
          `Pre "  Write T1 and T2, each in a module, and one entry point.";
          `P "$(iname) -t hvt --topologies T model.fpp";
          `Noblank;
          `Pre "  Write T and an entry point for Solo5 hvt.";
        ]
  in
  Cmd.v info term
