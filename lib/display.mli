val draw_level_string : Level.t -> Player.t -> int -> int -> int -> string
(** [draw_level_string level player size window_width window_height] generates a
    string representation of level [level] centered on the [player]'s position.
    'P' represents the player, '#' represents collision objects, and ' '
    represents empty spaces. ([window_width], [window_height]) is the viewable
    area in characters. [size] is how many characters across one block is. *)

val level_editor_string :
  Level.t -> Point.t -> Point.t -> int -> int -> int -> string
(** [level_editor_string lvl cam_pos cursor_pos size window_width window_height]
    generates a string representation of [lvl] with the camera centered at
    [cam_pos] and a cursor at [cursor_pos] represented by '.'s. The viewable
    area in characters is defined by [window_width] and [window_height]. [size]
    is how many characters across one block is. *)

val player_info_string : Player.t -> string
(** [player_info_string player] is a stylized string representation of the
    number of lives and coins that [player] has. *)
