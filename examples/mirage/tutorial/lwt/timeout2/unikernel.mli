(** Cancels a thread that does not return in time, with [Lwt.pick]. *)

val start : unit -> unit Lwt.t
(** [start ()] logs [Returned] if a thread that sleeps up to three seconds
    returns within two, and [Cancelled] otherwise. *)
