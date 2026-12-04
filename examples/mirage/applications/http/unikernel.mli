(** An HTTP/1.1 and H2 server, optionally over TLS. *)

val port : int Cmdliner.Term.t
(** [port] is the [-p] or [--port] argument, the port of the HTTP service. *)

val alpn : string list Cmdliner.Term.t
(** [alpn] is the [--alpn] argument, the protocols the TLS service negotiates.
*)

module Make
    (Certificate : Mirage_kv.RO)
    (Key : Mirage_kv.RO)
    (_ : Tcpip.Tcp.S with type ipaddr = Ipaddr.t)
    (_ : Connect.S)
    (HTTP_server : Paf_mirage.S) : sig
  val start :
    tls:bool ->
    tls_port:int ->
    alpn:string list ->
    Certificate.t ->
    Key.t ->
    HTTP_server.stack ->
    Mimic.ctx ->
    HTTP_server.t ->
    unit Lwt.t
  (** [start ~tls ~tls_port ~alpn certificates keys stack ctx http] serves
      HTTP/1.1 on [http]. When [tls] is set, it also serves the [alpn] protocols
      over TLS on [tls_port] of [stack], with the certificates and private keys
      of the same name in [certificates] and [keys]. *)
end
