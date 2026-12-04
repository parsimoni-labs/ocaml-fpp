(** The [ofpp dot] subcommand: render state machines and topologies as Graphviz
    diagrams. *)

val cmd : int Cmdliner.Cmd.t
(** [cmd] writes DOT text, or an image through [dot], for the state machines and
    topologies of its FPP files. *)
