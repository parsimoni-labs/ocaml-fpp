(** An HTTP server on a Conduit stack. *)

module Main (CON : Conduit_mirage.S) : sig
  val start : CON.t -> unit Lwt.t
  (** [start conduit] answers every HTTP request on port 80 of [conduit] with a
      greeting. *)
end
