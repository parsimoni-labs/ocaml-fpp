(** Writes a key of a read-write key-value store and reads it back. *)

val program_block_size : int Cmdliner.Term.t
(** [program_block_size] is the [--program-block-size] argument, the program
    block size of the chamelon file system. *)

module Make (Store : Mirage_kv.RW) : sig
  val start : Store.t -> unit Lwt.t
  (** [start store] writes ["Hello World!"] to [/foo] in [store] and logs what
      it reads back. It fails with [Failure] if either access fails. *)
end
