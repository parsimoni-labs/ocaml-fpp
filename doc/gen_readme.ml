(* Prints README.md with the table of analyses, between the lines
   <!-- analyses --> and <!-- /analyses -->, generated from Fpp.Check:

     gen_readme.exe README.md *)

let table () =
  "| Name | Abbrev. | Warns when |" :: "|---|---|---|"
  :: List.map
       (fun a ->
         Fmt.str "| `%s` | `%s` | %s |"
           (Fpp.Check.string_of_analysis a)
           (Fpp.Check.abbreviation a) (Fpp.Check.doc a))
       Fpp.Check.all_analyses

let () =
  let lines = In_channel.with_open_text Sys.argv.(1) In_channel.input_lines in
  let rec copy = function
    | [] -> []
    | ("<!-- analyses -->" as start) :: rest -> start :: (table () @ skip rest)
    | l :: rest -> l :: copy rest
  and skip = function
    | [] -> []
    | "<!-- /analyses -->" :: _ as rest -> copy rest
    | _ :: rest -> skip rest
  in
  List.iter print_endline (copy lines)
