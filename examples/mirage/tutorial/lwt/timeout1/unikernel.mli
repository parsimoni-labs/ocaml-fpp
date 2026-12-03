(** Cancels a thread that does not return in time, by checking its state. *)

val start : unit -> unit Lwt.t
(** [start ()] logs [Returned] if a thread that sleeps up to three seconds
    returns within two, and [Cancelled] otherwise. *)
