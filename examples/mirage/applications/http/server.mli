(** Request handlers of an HTTP/1.1 and H2 server.

    The server answers [/] with a description of its endpoints, echoes the body
    sent to [/transmit], sends the hash of random content to [/hash] and random
    content to [/random]. A [CONNECT] request opens a tunnel to the requested
    host. *)

val http_1_1_request_handler :
  ctx:Mimic.ctx ->
  authenticator:(X509.Authenticator.t, [> `Msg of string ]) result ->
  to_close:(Mimic.flow -> unit) ->
  Mimic.flow ->
  H1.Reqd.t ->
  unit
(** [http_1_1_request_handler ~ctx ~authenticator ~to_close flow reqd] answers
    the HTTP/1.1 request [reqd] received on [flow]. A [CONNECT] tunnel opens its
    connection with [ctx] and [authenticator], and calls [to_close] on [flow]
    once it is closed. *)

val alpn_request_handler :
  ctx:Mimic.ctx ->
  authenticator:(X509.Authenticator.t, [> `Msg of string ]) result ->
  to_close:(Mimic.flow -> unit) ->
  ?shutdown:'a ->
  Mimic.flow ->
  'b ->
  'reqd ->
  ('reqd, 'headers, 'request, 'response, 'ro, 'wo) Alpn.protocol ->
  unit
(** [alpn_request_handler ~ctx ~authenticator ~to_close flow edn reqd protocol]
    answers the request [reqd] of the negotiated [protocol] like
    {!http_1_1_request_handler}. *)

val alpn_error_handler :
  'a ->
  ('reqd, 'headers, 'request, 'response, 'ro, 'wo) Alpn.protocol ->
  ?request:'b ->
  [< `Bad_gateway | `Bad_request | `Exn of exn | `Internal_server_error ] ->
  ('headers -> 'wo) ->
  unit
(** [alpn_error_handler edn protocol error respond] answers [error] with a
    plain-text description of it. *)

val http_1_1_error_handler :
  'a ->
  ?request:'b ->
  [< Alpn.server_error ] ->
  (H1.Headers.t -> H1.Body.Writer.t) ->
  unit
(** [http_1_1_error_handler] is {!alpn_error_handler} for HTTP/1.1. *)

val http_2_0_error_handler :
  'a ->
  ?request:'b ->
  [< Alpn.server_error ] ->
  (H2.Headers.t -> H2.Body.Writer.t) ->
  unit
(** [http_2_0_error_handler] is {!alpn_error_handler} for H2. *)
