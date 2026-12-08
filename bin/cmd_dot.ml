open Cmdliner

let image_extensions = [ ".svg"; ".png"; ".pdf" ]

let is_image_output path =
  let ext = Filename.extension path in
  List.mem (String.lowercase_ascii ext) image_extensions

let run_dot dot_text output_path =
  let ext = String.lowercase_ascii (Filename.extension output_path) in
  let fmt = match ext with ".png" -> "png" | ".pdf" -> "pdf" | _ -> "svg" in
  let cmd =
    Fmt.str "dot -T%s -o %s 2>/dev/null" fmt (Filename.quote output_path)
  in
  let oc = Unix.open_process_out cmd in
  output_string oc dot_text;
  match Unix.close_process_out oc with
  | Unix.WEXITED 0 -> true
  | _ ->
      Fmt.epr "%a dot failed to render %s@." Common.pp_err () output_path;
      false

let emit_dot_text output ok dot_text =
  match output with
  | Some path when is_image_output path ->
      if not (run_dot dot_text path) then ok := false
  | Some path -> Common.write_file path dot_text
  | None -> Fmt.pr "%s" dot_text

let run ~output ~sm_name ~topo_name files =
  if sm_name <> None && topo_name <> None then begin
    Fmt.epr "%a --sm and --topology are mutually exclusive@." Common.pp_err ();
    1
  end
  else
    match Common.parse_files files with
    | None -> 1
    | Some per_file ->
        let merged = Common.model per_file in
        let sms =
          if topo_name <> None then []
          else
            List.concat_map
              (fun (_, tu) ->
                List.map
                  (fun sm ppf -> Fpp.Dot.pp ppf sm)
                  (Common.state_machines ~name:sm_name tu))
              per_file
        in
        let topos =
          if sm_name <> None then []
          else
            List.map
              (fun t ppf -> Fpp.Dot.pp_topology merged ppf t)
              (Common.topologies ~name:topo_name merged)
        in
        let diagrams = sms @ topos in
        if
          not
            (Common.one_output ~select:"--sm or --topology" output
               (List.length diagrams))
        then 1
        else
          let ok = ref true in
          let buf = Buffer.create 4096 in
          let ppf = Fmt.with_buffer buf in
          List.iter
            (fun pp ->
              Buffer.clear buf;
              pp ppf;
              Fmt.flush ppf ();
              emit_dot_text output ok (Buffer.contents buf))
            diagrams;
          if !ok then 0 else 1

let output_t =
  Common.output_t
    ~doc:
      "Output file. With a $(b,.svg), $(b,.png) or $(b,.pdf) extension the \
       diagram is rendered through $(b,dot); otherwise DOT text is written. \
       The file holds one diagram: when the files have several, select it with \
       $(b,--sm) or $(b,--topology). If omitted, the DOT text of every diagram \
       is written to stdout."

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
             machines defined inside a component. A topology diagram shows the \
             connections of its direct graphs other than $(b,Dataflow) and the \
             instances that they reach; pattern connections are not drawn.";
          `P
            "$(b,--sm) selects one state machine and $(b,--topology) one \
             topology. They cannot be combined.";
          `S "EXAMPLES";
          `P "$(iname) model.fpp                    # DOT to stdout";
          `P "$(iname) -o sm.svg model.fpp          # render to SVG";
          `P "$(iname) --topology T model.fpp       # topology only";
          `P "$(iname) --sm M model.fpp             # state machine only";
          `P "$(iname) model.fpp | dot -Tsvg -o sm.svg  # manual pipe";
        ]
  in
  Cmd.v info term
