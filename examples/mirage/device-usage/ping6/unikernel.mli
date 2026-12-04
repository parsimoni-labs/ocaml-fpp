(** Logs the IPv6 packets that reach the network interface. *)

module Main
    (N : Mirage_net.S)
    (E : Ethernet.S)
    (I : Tcpip.Ip.S with type ipaddr = Ipaddr.V6.t) : sig
  val start : N.t -> E.t -> I.t -> unit Lwt.t
  (** [start n e i] listens on [n] and logs each IPv6 packet [i] decodes. *)
end
