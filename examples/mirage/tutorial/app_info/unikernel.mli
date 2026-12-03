(** Prints the libraries linked into the unikernel. *)

val start : unit -> unit Lwt.t
(** [start ()] prints the name and version of each statically linked library. *)
