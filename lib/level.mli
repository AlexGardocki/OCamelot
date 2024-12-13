type t
(** [t] is the type of a level. It stores all the blocks, enemies, and powerups
    in the level, as well as the dimensions of the level and any other relevant
    attributes. *)

val empty : ?w:int -> ?h:int -> unit -> t
(** [empty ?w ?h ()] is an empty level with a window width of [w] and a window
    height of [h] (for display). *)

val init : string -> t
(** [level_gen path] generates a [Level.t] object as specified by the csv file
    in [path].

    CSV formatting rules:
    - First column of any row must be the corresponding row number (this allows
      the user to skip over any row without any blocks or enemies)
    - Entries of blocks, enemies, or powerups must start with ['B'], ['E'], or
      ['P'] respectively (any entry starting with any other char is ignored)

    - For specifying attributes, the format is:
    - "B <name>" for blocks; if no name is supplied, the name is ""
    - "E <species>" for enemies; if no species is supplied, it is a goomba
    - "P <species>" for powerups; the species must be specified. Valid species
      names are:
    - 1. i, where i is any positive integer -> Coin i
    - 2. slow_enemies -> Slow_enemies
    - 3. double_coins -> Double_coins
    - 4. double_jump -> Double_jump

    - The name of any block or enemy must not contain ',', or leading or
      trailing whitespaces.
    - (Optional) The level dimensions can be specified in the first row: the
      first column should be the letter "D" or "d"; the second and third columns
      should be the width and height of the level respectively. If the first
      column of the first row is any other character, the first row will be read
      as a normal row containing blocks and enemies; the width and height of the
      level will be defaulted to 50 by 10.

    Throws [Failure "int_of_string"] if the first column of any row is not an
    int. *)

val width : t -> int
(** [width lvl] is the width of [lvl]. *)

val height : t -> int
(** [height lvl] is the height of [lvl]. *)

val get_blocks : t -> Block.t list
(** [get_blocks lvl] is a list of all the blocks in [lvl]. *)

val get_blocks_pos : t -> Point.t list
(** [get_blocks_pos lvl] is a list of the positions of all the blocks in [lvl]. *)

val get_enemies : t -> Enemy.t list
(** [get_enemies lvl] returns the list of enemies in the level [lvl]. *)

val get_enemies_pos : t -> Point.t list
(** [get_enemies_pos lvl] is a list of the positions of all the enemies in
    [lvl]. *)

val get_powerups : t -> Powerup.t list
(** [get_powerups lvl] is a list of all the powerups in [lvl]. *)

val get_column : t -> int -> Point.t list
(** [get_column lvl c] is a list of the positions of both blocks and enemies in
    [lvl] that are in column [c]. *)

val get_row : t -> int -> Point.t list
(** [get_row t c] is a list of the positions of both blocks and enemies in [t]
    that are in row [c]. *)

val is_block : t -> Point.t -> bool
(** [is_block lvl p] returns [true] if there is a block at position [p] in
    [lvl]. *)

val is_enemy : t -> Point.t -> bool
(** [is_enemy lvl p] returns [true] if there is an enemy at position [p] in
    [lvl]. *)

val is_powerup : t -> Point.t -> bool
(** [is_powerup lvl p] is [true] if there is a powerup or coin in [lvl] at [p].
    Otherwise, it is [false]. *)

val is_collision : t -> Point.t -> bool
(** [is_collision lvl p] is [true] if there is a block or enemy in [lvl] at
    point [p]. Otherwise, it is [false]. *)

val add_block : t -> Block.t -> t
(** [add_block lvl block] is [lvl] with the added block [block]. *)

val add_enemy : t -> Enemy.t -> t
(** [add_enemy lvl enemy] is [lvl] with the added enemy [enemy]. *)

val add_powerup : t -> Powerup.t -> t
(** [add_powerup lvl powerup] is [lvl] with the added powerup [powerup]. *)

val clear_pos : t -> Point.t -> t
(** [clear_pos lvl p] is the same as [lvl] except all enemies, powerups, and
    blocks at position [p] have been removed. *)

val enemy_at : Point.t -> t -> Enemy.t
(** [enemy_at pos lvl] returns the enemy from [lvl] at position [pos]. Raises
    [Failure "Not Found"] if enemy is non-existent. *)

val powerup_at : Point.t -> t -> Powerup.t
(** [powerup_at pos lvl] returns the powerup from [lvl] at position [pos].
    Raises [Failure "Not Found"] if powerup is non-existent. *)

val update_player : Player.t -> t -> Input.input -> unit
(** [update_player pos lvl input] updates [player] in [lvl] based on the actions
    specified by [input]. *)

val update_enemies : t -> Player.t -> unit
(** [update_enemies lvl player] updates the positions of all enemies in the
    level [lvl] containing [player]. *)

val to_string : t -> string
(** [to_string lvl] is a string representation of [lvl]. *)

val to_csv : t -> Csv.t
(** [to_csv lvl path] saves [lvl] as a csv file. *)
