type t

val get_blocks: t -> (int*int) list

val empty: t

val get_enemies: t -> (int*int) list

val get_column: t -> int -> (int*int) list

val get_row: t -> int -> (int*int) list

val is_collision: t -> (int*int) -> bool

val add_block: t -> int*int -> t
val add_enemy: t -> int*int -> t

val to_string: t -> string