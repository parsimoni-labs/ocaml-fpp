(** Joins two sleeping threads with [<&>]. *)

val start : unit -> unit Lwt.t
(** [start ()] logs [Heads] after a second, [Tails] after two and [Finished]
    once both are logged. *)
