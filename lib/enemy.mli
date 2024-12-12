type t
(** [t] is the type of an enemy. It stores the enemy's position, species, and
    other characteristics. *)

val init : Point.t -> t
(** [init pos] is an goomba enemy at position [pos]. *)

val init_cannon : Point.t -> t
(** [init_cannon pos] is a cannon enemy at position [pos]. *)

val init_projectile : Point.t -> int -> t
(** [init_projectile pos dir] is a projectile enemy at position [pos] in
    direction [dir]. *)

val init_frog : Point.t -> t
(** [init_frog pos] is a frog enemy at position [pos]. *)

val init_bat : Point.t -> t
(** [init_bat pos] is a bat enemy at position [pos]. *)

val to_string : t -> string
(** [to_string t] is a string representation of the enemy [t]. *)

val string_rep : t -> string
(** [string_rep t] is a string representation of [t] for displaying the enemy on
    the terminal. *)

val pos : t -> Point.t
(** [pos t] is the current position of the enemy [t]. *)

val dir : t -> int
(** [dir t] is the current direction of the enemy [t]. *)

val species : t -> string
(** [species t] is the species of [t]. *)

val is_shooting : t -> bool
(** [is_shooting t] is [true] if [t] is currently shooting a projectile.
    Otherwise, it is [false]. If [t] cannot shoot projectiles, it is always
    [false]. *)

val update : t -> int -> (Point.t -> bool) -> Player.t -> bool
(** [update t level_width is_collision player] updates the position and behavior
    of the enemy [t]. It is [true] if the enemy died and [false] otherwise. It
    also damages [player] if needed. [level_width] is the width of the level the
    enemy is in, and [is_collision] is a function that checks for collisions at
    a given position. *)
