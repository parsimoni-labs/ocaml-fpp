(** A lottery that keeps its high scores on a block device. *)

module Main (Disk : Mirage_block.S) : sig
  val start : reset_all:bool -> slot:int64 -> reset:bool -> Disk.t -> unit Lwt.t
  (** [start ~reset_all ~slot ~reset disk] plays a game against the high score
      in sector [slot] of [disk] and saves the new high score. With [reset] it
      resets [slot] instead, and with [reset_all] every sector of [disk]. *)
end
