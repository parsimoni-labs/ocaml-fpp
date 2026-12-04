(** The [ofpp check] subcommand: parse FPP files and run the static analyses. *)

val cmd : int Cmdliner.Cmd.t
(** [cmd] checks its FPP files and exits with [1] when one has an error. *)
