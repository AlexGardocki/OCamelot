type point = int * int
type name = string

type t = {
  (* allows blocks of different shapes *)
  blocks : (point * name) list;
  enemies : (point * name) list;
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

(** [get_helper f storage x] is a list of positions in [storage] satisfying
    [f pos = x]. *)
let get_helper f storage x =
  List.filter (fun pos -> f pos = x) (get_blocks_enemies_pos storage)

let get_column = get_helper fst
let get_row = get_helper snd

let is_collision storage p =
  List.filter (( = ) p) (get_blocks_enemies_pos storage) <> []

let add_block storage pos_name =
  { storage with blocks = pos_name :: storage.blocks }

let add_enemy storage pos_name =
  { storage with enemies = pos_name :: storage.enemies }

let to_string storage =
  let list_to_string lst =
    List.fold_left
      (fun acc a ->
        acc ^ "\npos: ("
        ^ (a |> fst |> fst |> string_of_int)
        ^ ","
        ^ (a |> fst |> snd |> string_of_int)
        ^ "); name: " ^ snd a)
      "" lst
  in
  "Blocks:"
  ^ list_to_string storage.blocks
  ^ "\nEnemies:"
  ^ list_to_string storage.enemies
