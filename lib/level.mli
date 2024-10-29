type point = int * int
(** stores the xpos and ypos of a point. *)

type name = string
(** stores the name of object. *)

type t
(** stores the positions and types of all the blocks and enemies. *)

val empty : t
(** an empty level. *)

val get_blocks : t -> (point * name) list
(** [get_blocks storage] is a list of the positions and types of all the blocks
    in [storage]. *)

val get_blocks_pos : t -> point list
(** [get_blocks_pos storage] is a list of the positions of all the blocks in
    [storage]. *)

val get_enemies : t -> (point * name) list
(** [get_enemies storage] is a list of the positions and types of all the
    enemies in [storage]. *)

val get_enemies_pos : t -> point list
(** [get_enemies_pos storage] is a list of the positions of all the enemies in
    [storage]. *)

val get_column : t -> int -> point list
(** [get_column storage c] is a list of the positions of both blocks and enemies
    in [storage] that are in column [c]. *)

val get_row : t -> int -> point list
(** [get_row storage c] is a list of the positions of both blocks and enemies in
    [storage] that are in row [c]. *)

val is_collision : t -> point -> bool
(** [is_collision storage p] if there exists a block or an enemy in [storage] in
    point [p]. *)

val add_block : t -> point * name -> t
(** [add_block storage pos_name] is a level with a block corresponding to
    [pos_name] added to [storage]. *)

val add_enemy : t -> point * name -> t
(** [add_enemy storage pos_name] is a level with an enemy corresponding to
    [pos_name] added to [storage]. *)

val to_string : t -> string
(** [to_string storage] is a string representation of [storage]. *)
