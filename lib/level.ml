type name = string

type t = {
  (* allows blocks of different shapes *)
  blocks : (Point.t * name) list;
  enemies : (Point.t * name) list;
}

let empty = { blocks = []; enemies = [] }
let get_blocks storage = storage.blocks
let get_blocks_pos storage = List.map fst storage.blocks
let get_enemies storage = storage.enemies
let get_enemies_pos storage = List.map fst storage.enemies

(** [get_blocks_enemies_pos storage] is a list of positions of both blocks and
    enemies in [storage]. *)
let get_blocks_enemies_pos storage =
  get_blocks_pos storage @ get_enemies_pos storage

let get_column storage x =
  List.filter
    (fun (pos : Point.t) -> pos.x = x)
    (get_blocks_enemies_pos storage)

let get_row storage y =
  List.filter
    (fun (pos : Point.t) -> pos.y = y)
    (get_blocks_enemies_pos storage)

let is_collision storage p =
  List.filter (( = ) p) (get_blocks_enemies_pos storage) <> []

let add_block storage pos_name =
  { storage with blocks = pos_name :: storage.blocks }

let add_enemy storage pos_name =
  { storage with enemies = pos_name :: storage.enemies }

let to_string storage =
  let list_to_string lst =
    List.fold_left
      (fun acc (a : Point.t * name) ->
        acc ^ "\npos: (" ^ string_of_int (fst a).x ^ ","
        ^ string_of_int (fst a).y ^ "); name: " ^ snd a)
      "" lst
  in
  "Blocks:"
  ^ list_to_string storage.blocks
  ^ "\nEnemies:"
  ^ list_to_string storage.enemies
