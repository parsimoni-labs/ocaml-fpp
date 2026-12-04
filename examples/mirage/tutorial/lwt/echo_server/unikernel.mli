(** Echoes ten random lines. *)

val start : unit -> unit Lwt.t
(** [start ()] logs ten lines of random length, each after a random delay. *)
