(** Fetches a web page. *)

module Client (Client : Cohttp_lwt.S.Client) : sig
  val start : uri:string -> Client.ctx -> unit Client.io
  (** [start ~uri ctx] fetches [uri] with [ctx] and logs the response and the
      length of its body. *)
end
