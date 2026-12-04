(** Pushes an empty commit to a remote Git repository. *)

val remote : Smart_git.Endpoint.t Cmdliner.Term.t
(** [remote] is the [-r] or [--remote] argument, the repository to push to. *)

module Make (Store : Git.S) (_ : sig end) : sig
  val start :
    branch:string ->
    remote:Smart_git.Endpoint.t ->
    Store.t ->
    Mimic.ctx ->
    unit Lwt.t
  (** [start ~branch ~remote git ctx] fetches [remote] into [git], commits an
      empty change on [branch] and pushes [branch] back to [remote]. *)
end
