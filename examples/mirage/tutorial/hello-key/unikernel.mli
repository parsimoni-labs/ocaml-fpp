(** Logs a message taken from the command line four times. *)

val start : hello:string -> unit Lwt.t
(** [start ~hello] logs [hello] four times, a second apart. *)
