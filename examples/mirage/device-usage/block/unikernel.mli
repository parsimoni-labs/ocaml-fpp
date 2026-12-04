(** Tests the reads and writes of a block device. *)

module Main (B : Mirage_block.S) : sig
  val start : B.t -> unit Lwt.t
  (** [start b] writes and reads back sectors at both ends of [b], checks that
      the accesses beyond its end fail, and logs the number of tests passed. *)
end
