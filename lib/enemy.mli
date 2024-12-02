type t
(** The abstract type representing an enemy in the game. *)

val init : Point.t -> t
(** [init pos] initializes an enemy at position [pos]. *)

val to_string : t -> string
(** [to_string t] returns a string representation of the enemy [t]. *)

val pos : t -> Point.t
(** [pos t] returns the current position of the enemy [t]. *)

val update : t -> int -> (Point.t -> bool) -> unit
(** [update t level_width is_collision] updates the enemy [t], moving it
    randomly forward or backward by 2 units every other frame. [level_width] is
    the width of the level, and [is_collision] is a function that checks for
    collisions at a given position. *)
