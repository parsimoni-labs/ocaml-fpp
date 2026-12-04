(** Counts the entries of a read-only key-value store. *)

module Main (KV : Mirage_kv.RO) : sig
  val start : KV.t -> unit Lwt.t
  (** [start kv] logs the number of entries at the root of [kv]. *)
end
