(** Logs the message of a library of the same project. *)

val start : unit -> unit Lwt.t
(** [start ()] logs {!Hello.message}. *)
