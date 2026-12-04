(** Exercises the MirageOS cryptographic libraries. *)

val start : unit -> unit Lwt.t
(** [start ()] logs the entropy sources, random numbers, digests of the empty
    string, a ChaCha20/Poly1305 encryption and an RSA signature check. *)
