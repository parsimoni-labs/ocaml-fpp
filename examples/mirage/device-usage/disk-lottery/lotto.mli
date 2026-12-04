(** The state of the lottery and its encoding in a sector. *)

type state
(** The type for the state of the lottery: the high score. *)

type game
(** The type for the outcome of a game. *)

val initial_state : state
(** [initial_state] is the state with a high score of zero. *)

val pp_game : Format.formatter -> game -> unit
(** [pp_game] formats the outcome of a game for the player. *)

val play : state -> int32 -> game * state
(** [play state draw] is the outcome of drawing [draw] against [state] and the
    state that follows. *)

val len : int
(** [len] is the length, in bytes, of an encoded state. *)

val marshal : Cstruct.t -> state -> unit
(** [marshal buf state] encodes [state] at the start of [buf] and zeroes the
    rest. Raises [Invalid_argument] if [buf] is shorter than {!len}. *)

val unmarshal : Cstruct.t -> (state, [> `Msg of string ]) result
(** [unmarshal buf] is the state encoded at the start of [buf], or an error if
    its magic or checksum is wrong. Raises [Invalid_argument] if [buf] is
    shorter than {!len}. *)
