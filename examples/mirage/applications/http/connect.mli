(** Client connections to HTTP and HTTPS servers through Mimic. *)

module type S = sig
  val connect : Mimic.ctx -> Mimic.ctx Lwt.t
  (** [connect ctx] is [ctx] with the TCP and TLS client endpoints. *)

  val authenticator : (X509.Authenticator.t, [> `Msg of string ]) result
  (** [authenticator] checks certificates against the system's trust anchors. *)
end

(** [Make (TCP) (Happy_eyeballs)] connects over [TCP] to the hosts that
    [Happy_eyeballs] resolves. *)
module Make
    (TCP : Tcpip.Tcp.S)
    (_ : Mimic_happy_eyeballs.S with type flow = TCP.flow) : S

val connection :
  ?tls_config:Tls.Config.client ->
  ctx:Mimic.ctx ->
  authenticator:(X509.Authenticator.t, [> `Msg of string ]) result ->
  string ->
  (Mimic.flow, [> Mimic.error ]) Lwt_result.t
(** [connection ?tls_config ~ctx ~authenticator uri] is a flow to the host of
    [uri], over TLS when its scheme is [https]. [tls_config] defaults to a
    client configuration that checks the server with [authenticator]. *)
