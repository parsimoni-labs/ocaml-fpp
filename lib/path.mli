(** File paths.

    This module is internal to the [fpp] library. *)

val normalize : string -> string
(** [normalize path] is [path] without its [.] segments and with each [..]
    cancelling the segment before it, so that two spellings of one file compare
    equal. *)

val resolve : from:string -> string -> string
(** [resolve ~from path] is the file that [path], written in the file [from],
    names: [path] itself if it is absolute, otherwise [path] in the directory of
    [from]. *)
