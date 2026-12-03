(** A static website served over HTTPS, with HTTP redirected to it. *)

module type HTTP = Cohttp_mirage.Server.S
(** Common signature for http and https. *)

module HTTPS (DATA : Mirage_kv.RO) (KEYS : Mirage_kv.RO) (Http : HTTP) : sig
  val start :
    DATA.t ->
    KEYS.t ->
    ([> `TCP of int | `TLS of Tls.Config.server * [> `TCP of int ] ] ->
    Http.t ->
    unit Http.IO.t) ->
    unit Http.IO.t
  (** [start data keys http] serves the files of [data] over HTTPS with the
      default certificate of [keys], and redirects HTTP requests to HTTPS. The
      [--https] and [--http] arguments set the ports. *)
end
