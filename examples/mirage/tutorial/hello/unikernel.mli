(** Logs [hello] four times. *)

val start : unit -> unit Lwt.t
(** [start ()] logs [hello] four times, a second apart. *)
