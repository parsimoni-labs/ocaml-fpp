(** The [ofpp] command line. *)

open Cmdliner

let cmd =
  let info =
    Cmd.info "ofpp" ~version:Git_info.version ~exits:Common.exits
      ~doc:"Check F Prime FPP models and generate code and diagrams from them."
      ~man:
        [
          `S "DESCRIPTION";
          `P
            "ofpp parses and checks FPP (F Prime Prime) models, the modelling \
             language of NASA's F Prime flight software framework. Its other \
             commands render the state machines and topologies of a model as \
             diagrams and generate OCaml from them.";
          `S "SEE ALSO";
          `P "$(b,https://nasa.github.io/fpp/fpp-users-guide.html)";
        ]
  in
  Cmd.group info [ Cmd_check.cmd; Cmd_dot.cmd; Cmd_fpv.cmd; Cmd_to_ml.cmd ]

let () =
  match Cmd.eval_value cmd with
  | Ok (`Ok exit_code) -> exit exit_code
  | Ok `Help | Ok `Version -> exit 0
  | Error _ -> exit 1
