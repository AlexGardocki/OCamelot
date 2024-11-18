val update_player : Display.position ref -> Level.t -> Input.input -> unit
(** [update_player pos lvl input] updates the player's position [pos] in [lvl]
    based on the keyboard input [input]. *)

val end_jump : unit -> unit
(** [end_jump ()] ends the upwards travel of the player's jump. *)
