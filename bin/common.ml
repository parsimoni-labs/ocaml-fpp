open Cmdliner
open Console

let setup_t =
  let setup style_renderer = Console_tty.setup ?style_renderer () in
  Term.(const setup $ Fmt_cli.style_renderer ())

let mark role glyph ppf () =
  View.pp ppf (View.role role (View.styled Style.bold (View.text glyph)))

let pp_ok = mark `Succeeded "✓"
let pp_err = mark `Failed "✗"
let pp_warn = mark `Warning "!"

let write_file path text =
  let oc = open_out path in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () -> output_string oc text)

let write_output output text =
  match output with
  | Some path -> write_file path text
  | None -> print_string text

let one_output ~select output n =
  match output with
  | Some path when n <> 1 ->
      if n = 0 then Fmt.epr "%a no diagram to write to %s@." pp_err () path
      else
        Fmt.epr
          "%a %s holds one diagram, and %d are selected: choose one with %s@."
          pp_err () path n select;
      false
  | _ -> true

let exits =
  Cmd.Exit.
    [
      info 0 ~doc:"on success.";
      info 1
        ~doc:
          "on a parse error, a check error, a failed $(b,dot) run or a command \
           line error.";
    ]

let files_t ~doc = Arg.(non_empty & pos_all file [] & info [] ~docv:"FILE" ~doc)

let output_t ~doc =
  Arg.(
    value & opt (some string) None & info [ "o"; "output" ] ~doc ~docv:"FILE")

let sm_name_t ~doc =
  Arg.(value & opt (some string) None & info [ "sm" ] ~docv:"NAME" ~doc)

let topology_name_t =
  Arg.(
    value
    & opt (some string) None
    & info [ "topology" ] ~docv:"NAME"
        ~doc:"Only output the topology named $(docv).")

let parse_file file =
  match Fpp.parse_file ~includes:true file with
  | tu -> Some tu
  | exception Fpp.Parse_error e ->
      Fmt.epr "%a %a@." pp_err () Fpp.pp_error e;
      None

let parse_files files =
  let parsed =
    List.map
      (fun file -> Option.map (fun tu -> (file, tu)) (parse_file file))
      files
  in
  if List.for_all Option.is_some parsed then
    Some (List.filter_map Fun.id parsed)
  else None

let merge per_file =
  let members =
    List.concat_map
      (fun (_, (tu : Fpp.Ast.translation_unit)) -> tu.tu_members)
      per_file
  in
  { Fpp.Ast.tu_members = members }

let model per_file = Fpp.expand (merge per_file)

(* The members of [xs] whose [name_of] is in [names], or all with no names. *)
let named name_of names xs =
  if names = [] then xs
  else List.filter (fun x -> List.mem (name_of x) names) xs

let state_machines ~names tu =
  named
    (fun (sm : Fpp.Ast.def_state_machine) -> sm.name.data)
    names (Fpp.state_machines tu)

let topologies ~names tu =
  named
    (fun (t : Fpp.Ast.def_topology) -> t.name.data)
    names (Fpp.topologies tu)
