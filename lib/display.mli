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

val draw_level : Level.t -> Player.t -> int -> int -> int -> unit
(** [draw_level lvl player size window_width window_height] draws the level
    [lvl] with player [player]. The viewable area in characters is defined by
    [window_width] and [window_height]. [size] is how many characters across one
    block is. *)

val draw_level_editor :
  Level.t -> Point.t -> Point.t -> int -> int -> int -> unit
(** [draw_level_editor lvl cam_pos cursor_pos size window_width window_height]
    draws the level editor screen with [lvl] loaded, the camera centered at
    [cam_pos], the cursor at [cursor_pos], and the window dimensions in
    characters as [window_height] and [window_width]. Each block is [size]
    characters across. *)
