(** ofpp - OCaml FPP analysis toolkit. *)

open Cmdliner

let cmd =
  let info =
    Cmd.info "ofpp" ~version:Git_info.version
      ~doc:"Static analysis and test generation for F Prime FPP models."
      ~man:
        [
          `S "DESCRIPTION";
          `P
            "ofpp analyses FPP (F Prime Prime) models for NASA's F Prime \
             flight software framework. It provides an FPP parser, static \
             analysis, and test generation.";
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
