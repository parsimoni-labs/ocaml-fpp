(** Resolves a domain name. *)

val domain_name : [ `host ] Domain_name.t Cmdliner.Term.t
(** [domain_name] is the [--domain-name] argument, the host to resolve. *)

module Make (DNS : Dns_client_mirage.S) : sig
  val start :
    domain_name:[ `host ] Domain_name.t -> DNS.t -> unit DNS.Transport.io
  (** [start ~domain_name dns] logs the IPv4 address of [domain_name]. It fails
      with [Failure] if [dns] cannot resolve it. *)
end
