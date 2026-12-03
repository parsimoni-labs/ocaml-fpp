(** Configuration of the DHCP server. *)

val ip : string -> Ipaddr.V4.t
(** [ip s] is the IPv4 address [s]. Raises [Ipaddr.Parse_error] if [s] is not
    one. *)

val net : string -> Ipaddr.V4.Prefix.t
(** [net s] is the IPv4 prefix [s]. Raises [Ipaddr.Parse_error] if [s] is not
    one. *)

val mac : string -> Macaddr.t
(** [mac s] is the MAC address [s]. Raises [Macaddr.Parse_error] if [s] is not
    one. *)

val hostname : string
(** [hostname] is the name the server advertises. *)

val default_lease_time : int
(** [default_lease_time] is the lease time, in seconds, of a client that asks
    for none. *)

val max_lease_time : int
(** [max_lease_time] is the longest lease time, in seconds, the server grants.
*)

val ip_address : Ipaddr.V4.t
(** [ip_address] is the address of the server. *)

val network : Ipaddr.V4.Prefix.t
(** [network] is the network the server hands out addresses in. *)

val range : (Ipaddr.V4.t * Ipaddr.V4.t) option
(** [range] is the first and last address the server hands out. *)

val options : Dhcp_wire.dhcp_option list
(** [options] are the DHCP options advertised to every client. *)

val hosts : Dhcp_server.Config.host list
(** [hosts] are the statically configured hosts. *)
