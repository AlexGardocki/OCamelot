val draw_level_string : Level.t -> Player.t -> int -> int -> string
(** [draw_level_string storage player window_width window_height] generates a
    string representation of game level centered on the player's position. 'P'
    represents the player, '#' represents collision objects, and '.' represents
    empty spaces. It displays the viewable area defined by the level's size and
    the viewable window ([window_width], [window_height]). *)

val draw_level : Level.t -> Player.t -> int -> int -> unit
(** [draw_level lvl player window_width window_height] draws the level [lvl]
    with player [player]. *)
