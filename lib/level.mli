type t
(** [t] is the type of a level. It stores the positions and types of all the
    blocks and enemies. *)

val empty : ?w:int -> ?h:int -> unit -> t
(** [empty ?w ?h ()] is an empty level with a window width of [w] and a window
    height of [h] (for display). *)

val init : string -> t
(** [level_gen path] generates a [Level.t] object as specified by the csv file
    in [path].

    CSV formatting rules:
    - First column of any row must be the corresponding row number (this allows
      the user to skip over any row without any blocks or enemies);
    - Entries of blocks and enemies must start with 'B' and 'E' respectively
      (any entry starting with any other char is ignored);
    - If <name> is the name of a block or an enemy, enter "B <name>" or "E
      <name>";
    - If no name is supplied, the name is "";
    - The name of any block or enemy must not contain ',', or leading or
      trailing whitespaces.
    - (Optional) The window dimensions (for display) can be specified in the
      first row: the first column should be the letter "D" or "d"; the second
      and third columns should be the width and height of the window
      respectively. If the first column of the first row is any other character,
      the first row will be read as a normal row containing blocks and enemies;
      the width and height of the window will be defaulted to 20.

    Throws [Failure "int_of_string"] if the first column of any row is not an
    int. *)

val get_blocks : t -> Block.t list
(** [get_blocks t] is a list of the positions and types of all the blocks in
    [t]. *)

val get_blocks_pos : t -> Point.t list
(** [get_blocks_pos t] is a list of the positions of all the blocks in [t]. *)

val get_enemies : t -> Enemy.t list
(** [get_enemies t] is a list of the positions and types of all the enemies in
    [t]. *)

val get_enemies_pos : t -> Point.t list
(** [get_enemies_pos t] is a list of the positions of all the enemies in [t]. *)

val get_column : t -> int -> Point.t list
(** [get_column t c] is a list of the positions of both blocks and enemies in
    [t] that are in column [c]. *)

val get_row : t -> int -> Point.t list
(** [get_row t c] is a list of the positions of both blocks and enemies in [t]
    that are in row [c]. *)

val is_collision : t -> Point.t -> bool
(** [is_collision t p] if there exists a block or an enemy in [t] in point [p]. *)

val add_block : t -> Block.t -> t
(** [add_block t pos_name] is a level with a block corresponding to [pos_name]
    added to [t]. *)

val add_enemy : t -> Enemy.t -> t
(** [add_enemy t pos_name] is a level with an enemy corresponding to [pos_name]
    added to [t]. *)

val to_string : t -> string
(** [to_string t] is a string representation of [t]. *)

val width : t -> int
(** [width lvl] is the width of [lvl]. *)

val height : t -> int
(** [height lvl] is the height of [lvl]. *)
