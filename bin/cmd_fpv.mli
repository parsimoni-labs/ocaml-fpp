(** The [ofpp fpv] subcommand: export topologies as F Prime Visual JSON. *)

val cmd : int Cmdliner.Cmd.t
(** [cmd] writes the fprime-visual JSON of the topologies of its FPP files. *)
