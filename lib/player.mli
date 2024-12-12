type t
(** [t] is the type of a player. It stores their current position, the number of
    coins they have collected, and the number of lives they have left. *)

val init : Point.t -> int -> t
(** [init pos lives] is a player at [pos] with [lives] lives. *)

val coins : t -> int
(** [coins player] is the number of coins that [player] currently has. *)

val lives : t -> int
(** [lives player] is the number of lives that [player] currently has. *)

val decrement_lives : t -> unit
(** [decrement_lives player] will decrement a players life by one. *)

val increment_lives : t -> unit
(** [increment_lives player] will increment a players life by one. *)

val set_lives : t -> int -> unit
(** [set_lives player lives] will add or the set more lives for the player. *)

val pos : t -> Point.t
(** [pos player] is the current position of [player]. *)

val set_pos : t -> Point.t -> unit
(** [set_pos player pos] sets the position of [player] to [pos]. *)

val is_invulnerable : t -> bool
(** [is_invulnerable player] is [true] if [player] is invulnerable. Otherwise,
    it is [false]. *)

val make_invulnerable : t -> unit
(** [make_invulnerable player] makes [player] invulnerable and resets their
    invulnerability timer. *)

val invul_time : t -> int
(** [invul_time player] is the number of frames left for which [player] is
    invulnerable. *)

val dec_invul_time : t -> unit
(** [dec_invul_time player] decrements the timer for the invulnerability of
    [player]. *)

val is_jumping : t -> bool
(** [is_jumping player] is [true] if [player] is currently jumping. Otherwise,
    it is [false]. *)

val jump : t -> unit
(** [jump player] updates the progress of the jump of [player]. *)

val end_jump : t -> unit
(** [end_jump player] ends the upwards travel of the jump of [player]. *)

val jump_height : t -> int
(** [jump_height] is the maximum height [player] can jump. *)

val invul_max : int
(** [invul_max] is the maximum value of the invulnerability timer. *)

val inc_coins : t -> int -> unit
(** [inc_coins player coins] increases the number of coins that [player] has
    collected by [coins]. *)

val reset_coins : t -> unit
(** [reset_coins player] resets the number of coins that [player] has to [0]. *)
