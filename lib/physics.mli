val update_player : Point.t ref -> Level.t -> Input.input -> unit
(** [update_player pos lvl input] updates the player's position [pos] in [lvl]
    based on the keyboard input [input]. *)

val end_jump : unit -> unit
(** [end_jump ()] ends the upwards travel of the player's jump. *)

val jump_height : int
(** [jump_height] is the maximum height the player can jump. *)

val update_enemies : Level.t -> unit
(** [update_enemies lvl] updates the positions of all enemies in the level
    [lvl]. *)
