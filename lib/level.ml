type t = {
  blocks : (int * int) list;
  enemies : (int * int) list;
}

let get_blocks storage = storage.blocks
let get_enemies storage = storage.enemies
let empty = { blocks = []; enemies = [] }

let get_column (storage : t) (c : int) =
  let acc =
    List.fold_left
      (fun acc x -> if fst x = c then x :: acc else acc)
      [] storage.blocks
  in
  List.fold_left
    (fun acc x -> if fst x = c then x :: acc else acc)
    acc storage.enemies

let get_row (storage : t) (r : int) =
  let acc =
    List.fold_left
      (fun acc x -> if snd x = r then x :: acc else acc)
      [] storage.blocks
  in
  List.fold_left
    (fun acc x -> if snd x = r then x :: acc else acc)
    acc storage.enemies

let is_collision storage coord =
  let acc =
    List.fold_left
      (fun acc x -> if x = coord then x :: acc else acc)
      [] storage.blocks
  in
  let acc2 =
    List.fold_left
      (fun acc x -> if x = coord then x :: acc else acc)
      acc storage.enemies
  in
  if acc2 = [] then true else false

let add_block storage coords =
  { storage with blocks = coords :: storage.blocks }

let add_enemy storage coords =
  { storage with enemies = coords :: storage.enemies }

let rec list_to_string lst =
  match lst with
  | [] -> ""
  | (x, y) :: t ->
      "(" ^ string_of_int x ^ "," ^ string_of_int y ^ "); " ^ list_to_string t

let to_string storage =
  "Blocks: "
  ^ list_to_string storage.blocks
  ^ "\nEnemies: "
  ^ list_to_string storage.enemies
