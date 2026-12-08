(* Prints the name of each topology of the FPP files on the command line, at
   any depth of modules, as ofpp fpv --topology selects it:

     dune exec -- scripts/topologies.exe FILE... *)

let () =
  let files = List.tl (Array.to_list Sys.argv) in
  let tus = List.map (Fpp.parse_file ~includes:true) files in
  let tu =
    Fpp.expand
      {
        tu_members =
          List.concat_map
            (fun (tu : Fpp.Ast.translation_unit) -> tu.tu_members)
            tus;
      }
  in
  List.iter
    (fun (t : Fpp.Ast.def_topology) -> print_endline t.name.data)
    (Fpp.topologies tu)
