type t
(** [t] is the type of a player. It stores their current position, the number of
    coins they have collected, and the number of lives they have left. *)

val init : Point.t -> int -> t
(** [init pos lives] is a player at [pos] with [lives] lives. *)

val coins : t -> int
(** [coins player] is the number of coins that [player] currently has. *)

val lives : t -> int
(** [lives player] is the number of lives that [player] currently has. *)

val pos : t -> Point.t
(** [pos player] is the current position of [player]. *)

val set_pos : t -> Point.t -> unit
(** [set_pos player pos] sets the position of [player] to [pos]. *)

val jump_diff : t -> int
(** [jump_diff player] is how far upwards [player] has traveled from jumping.
    Equal to [jump_height player] if [player] is not currently jumping. *)

val update_player : t -> Level.t -> Input.input -> unit
(** [update_player pos lvl input] updates [player] in [lvl] based on the actions
    specified by [input]. *)

val end_jump : t -> unit
(** [end_jump player] ends the upwards travel of the jump of [player]. *)

val jump_height : t -> int
(** [jump_height] is the maximum height [player] can jump. *)
