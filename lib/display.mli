val draw_level_string : Level.t -> Point.t -> int -> int -> string
(** [draw_level_string storage player_pos window_width window_height] generates
    a string representation of game level centered on the players position. 'P'
    represents the player, '#' represents collision objects, and '.' represents
    empty spaces. It displays the viewable area defined by the level's size and
    the viewable window ([window_width], [window_height]). *)

val draw_level : Level.t -> Point.t -> int -> int -> unit
(** [draw_level lvl player_pos window_width window_height] draws the level [lvl]
    with player at [player_pos]. *)
