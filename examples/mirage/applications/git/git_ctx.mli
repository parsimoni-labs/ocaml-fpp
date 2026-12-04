(** The Mimic context of Git over TCP, HTTP and SSH on Unix. *)

val connect : unit -> Mimic.ctx Lwt.t
(** [connect ()] is the context that resolves the Git endpoints with
    happy-eyeballs. *)
