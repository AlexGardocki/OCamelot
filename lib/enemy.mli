type t
(** The abstract type representing an enemy in the game. *)

val init : Point.t -> t
(** [init pos] initializes an enemy at position [pos]. *)

val init_projectile : Point.t -> int -> t
(** [init pos dir] initializes a projectile enemy at position [pos] in direction
    [dir]. *)

val init_frog : Point.t -> t
(** [init pos] initializes a frog enemy at position [pos]. *)

val to_string : t -> string
(** [to_string t] returns a string representation of the enemy [t]. *)

val string_rep : t -> string
(** [string_rep t] returns a string to be displayed onto the terminal of enemy
    [t]*)

val pos : t -> Point.t
(** [pos t] returns the current position of the enemy [t]. *)

val dir : t -> int
(** [dir t] returns the current direction of the enemy [t]. *)

val is_alive : t -> bool
(** [is_alive t] returns if the current enemy [t] is alive*)

val shoots_projectiles : t -> bool
(** [shoots_projectiles t] returns true if an enemy [t] shoots a projectile or
    not*)

val update : t -> int -> (Point.t -> bool) -> Point.t -> unit
(** [update t level_width is_collision player_pos] updates the enemy [t], moving
    it randomly forward or backward by 2 units every other frame. [level_width]
    is the width of the level, and [is_collision] is a function that checks for
    collisions at a given position. [player_pos] is included for enemy death
    calculation. *)
