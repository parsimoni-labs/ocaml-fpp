open Cmdliner

(* The format that [dot] renders a file named [path] in, if it is an image. *)
let image_format path =
  match String.lowercase_ascii (Filename.extension path) with
  | ".svg" -> Some "svg"
  | ".png" -> Some "png"
  | ".pdf" -> Some "pdf"
  | _ -> None

let run_dot ~format dot_text output_path =
  let cmd =
    Fmt.str "dot -T%s -o %s 2>/dev/null" format (Filename.quote output_path)
  in
  let oc = Unix.open_process_out cmd in
  output_string oc dot_text;
  match Unix.close_process_out oc with
  | Unix.WEXITED 0 -> true
  | _ ->
      Fmt.epr "%a dot failed to render %s@." Common.pp_err () output_path;
      false

let emit_dot_text output ok dot_text =
  match Option.map (fun path -> (path, image_format path)) output with
  | Some (path, Some format) ->
      if not (run_dot ~format dot_text path) then ok := false
  | Some (_, None) | None -> Common.write_output output dot_text

let run ~output ~sm_name ~topo_name files =
  if sm_name <> None && topo_name <> None then begin
    Fmt.epr "%a --sm and --topology are mutually exclusive@." Common.pp_err ();
    1
  end
  else
    match Common.parse_files files with
    | None -> 1
    | Some tu ->
        let merged = Fpp.expand tu in
        let sms =
          if topo_name <> None then []
          else
            List.map
              (fun sm ppf -> Fpp.Dot.pp ppf sm)
              (Common.state_machines ~names:(Option.to_list sm_name) tu)
        in
        let topos =
          if sm_name <> None then []
          else
            List.map
              (fun t ppf -> Fpp.Dot.pp_topology merged ppf t)
              (Common.topologies ~names:(Option.to_list topo_name) merged)
        in
        let diagrams = sms @ topos in
        if
          not
            (Common.one_output ~select:"--sm or --topology" output
               (List.length diagrams))
        then 1
        else
          let ok = ref true in
          List.iter
            (fun pp -> emit_dot_text output ok (Fmt.str "%t" pp))
            diagrams;
          if !ok then 0 else 1

let output_t =
  Common.output_t
    ~doc:
      "Write the diagram to $(docv), rendered through $(b,dot) when $(docv) \
       ends in $(b,.svg), $(b,.png) or $(b,.pdf), and as DOT text otherwise. \
       $(docv) holds one diagram: select it with $(b,--sm) or $(b,--topology) \
       when the files have several. Without $(b,-o), the DOT text of every \
       diagram goes to stdout."

let term =
  let main () output sm_name topo_name files =
    run ~output ~sm_name ~topo_name files
  in
  Term.(
    const main $ Common.setup_t $ output_t
    $ Common.sm_name_t ~doc:"Only output the state machine named $(docv)."
    $ Common.topology_name_t
    $ Common.files_t ~doc:"FPP files to render.")

let cmd =
  let info =
    Cmd.info "dot" ~exits:Common.exits
      ~doc:"Render state machines and topologies as diagrams."
      ~man:
        [
          `S "DESCRIPTION";
          `P
            "Parse FPP files and print their state machines and topologies as \
             Graphviz DOT. With $(b,-o) and an image extension, render the \
             diagram through $(b,dot), which must be installed.";
          `P
            "Every state machine and topology is printed, except the state \
             machines defined inside a component. A topology diagram shows \
             every connection of its graphs, including those that its patterns \
             make, and the instances that they connect.";
          `P
            "$(b,--sm) selects one state machine and $(b,--topology) one \
             topology. They cannot be combined.";
          `S "EXAMPLES";
          `P "$(iname) model.fpp";
          `Noblank;
          `Pre "  Print every diagram as DOT text.";
          `P "$(iname) --sm M -o m.svg model.fpp";
          `Noblank;
          `Pre "  Render the state machine M as SVG.";
          `P "$(iname) --topology T model.fpp";
          `Noblank;
          `Pre "  Print the topology T only.";
        ]
  in
  Cmd.v info term
