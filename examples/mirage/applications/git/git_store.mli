(** An in-memory Git store. *)

include Git.S

val connect : unit -> t Lwt.t
(** [connect ()] is an empty store rooted at the current directory. It fails
    with [Failure] if the store cannot be created. *)
