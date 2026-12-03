(** Prints the elapsed and the wall-clock time every second. *)

val start : unit -> unit Lwt.t
(** [start ()] logs both clocks once a second, forever. *)
