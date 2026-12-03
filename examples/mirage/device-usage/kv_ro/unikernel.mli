(** Compares the [secret] key of a read-only store with a known value. *)

module Main (KV : Mirage_kv.RO) : sig
  val start : KV.t -> unit Lwt.t
  (** [start kv] logs whether [kv]'s [secret] is ["foo\n"]. *)
end
