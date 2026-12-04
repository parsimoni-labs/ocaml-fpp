(** A DHCP server on a network interface. *)

module Main (N : Mirage_net.S) : sig
  val start : N.t -> unit Lwt.t
  (** [start net] answers the DHCP requests received on [net] with the leases
      configured in {!Dhcp_config}. *)
end
