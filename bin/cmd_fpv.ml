open Cmdliner

let run ~output ~list ~topo_name files =
  match Common.parse_files files with
  | None -> 1
  | Some tu ->
      let merged = Fpp.expand tu in
      let topos = Common.topologies ~names:(Option.to_list topo_name) merged in
      if list then (
        List.iter
          (fun (t : Fpp.Ast.def_topology) -> Fmt.pr "%s@." t.name.data)
          topos;
        0)
      else if
        not (Common.one_output ~select:"--topology" output (List.length topos))
      then 1
      else (
        List.iter
          (fun topo ->
            Common.write_output output
              (Fmt.str "%a" (Fpp.Fpv.pp_topology merged) topo))
          topos;
        0)

let list_t =
  Arg.(
    value & flag
    & info [ "list" ]
        ~doc:
          "Print the name of each topology, one per line, instead of its JSON: \
           those that $(b,--topology) can select, or the one it selects.")

let term =
  let main () output list topo_name files =
    run ~output ~list ~topo_name files
  in
  Term.(
    const main $ Common.setup_t
    $ Common.output_t
        ~doc:
          "Write the JSON to $(docv). $(docv) holds one topology: select it \
           with $(b,--topology) when the files have several. Without $(b,-o), \
           the JSON of every topology goes to stdout."
    $ list_t $ Common.topology_name_t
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
          `P "$(iname) --list model.fpp";
          `Noblank;
          `Pre "  Print the name of every topology.";
        ]
  in
  Cmd.v info term
