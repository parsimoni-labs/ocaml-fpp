(** Prints a file of a read-only key-value store. *)

val filename : string Cmdliner.Term.t
(** [filename] is the [--filename] argument, the key to print. *)

module Make (Store : Mirage_kv.RO) : sig
  val start : filename:string -> Store.t -> unit Lwt.t
  (** [start ~filename store] logs the value of [filename] in [store], or the
      error reading it. *)
end
