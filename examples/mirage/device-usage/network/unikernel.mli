(** A TCP server that logs what it receives. *)

module Main (S : Tcpip.Stack.V4V6) : sig
  val start : port:int -> S.t -> unit Lwt.t
  (** [start ~port s] accepts TCP connections on [port] of [s], logs the first
      data each one sends and closes it. *)
end
