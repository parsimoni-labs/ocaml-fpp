open Cmdliner

let run ~output ~topo_name files =
  match Common.parse_files files with
  | None -> 1
  | Some per_file ->
      let merged = Common.model per_file in
      let topos = Common.topologies ~name:topo_name merged in
      if not (Common.one_output ~select:"--topology" output (List.length topos))
      then 1
      else
        let buf = Buffer.create 4096 in
        let ppf = Fmt.with_buffer buf in
        List.iter
          (fun topo ->
            Buffer.clear buf;
            Fpp.Fpv.pp_topology merged ppf topo;
            Fmt.flush ppf ();
            let text = Buffer.contents buf in
            match output with
            | Some path -> Common.write_file path text
            | None -> Fmt.pr "%s" text)
          topos;
        0

let term =
  let main () output topo_name files = run ~output ~topo_name files in
  Term.(
    const main $ Common.setup_t
    $ Common.output_t
        ~doc:
          "Write the JSON to $(docv). $(docv) holds one topology: select it \
           with $(b,--topology) when the files have several. Without $(b,-o), \
           the JSON of every topology goes to stdout."
    $ Common.topology_name_t
    $ Common.files_t ~doc:"FPP files to render.")

let cmd =
  let info =
    Cmd.info "fpv" ~exits:Common.exits
      ~doc:"Export topologies as F Prime Visual JSON."
      ~man:
        [
          `S "DESCRIPTION";
          `P
            "Parse FPP files and print their topologies as the JSON of \
             fprime-visual, the F Prime topology viewer that runs in a \
             browser. A topology shows every connection of its graphs, \
             including those that its patterns make, and the instances that \
             they connect, in columns by longest path. Ports have the numbers \
             that FPP gives them.";
          `S "EXAMPLES";
          `P "$(iname) model.fpp";
          `Noblank;
          `Pre "  Print the JSON of every topology.";
          `P "$(iname) --topology T -o T.json model.fpp";
          `Noblank;
          `Pre "  Write the topology T to T.json.";
        ]
  in
  Cmd.v info term
