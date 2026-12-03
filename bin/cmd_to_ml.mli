(** The [ofpp to-ml] subcommand: generate OCaml modules from state machines and
    topologies. *)

val cmd : int Cmdliner.Cmd.t
(** [cmd] writes the OCaml code of its FPP files and, for [--topologies], the
    matching interface next to it. *)
