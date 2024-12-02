type t = {
  blocks : Block.t list;
  enemies : Enemy.t list;
  coins : Coin.t list;
  width : int;
  height : int;
}
(** AF: The record
    [{blocks = [b1...bn]; enemies = [e1...ei]; coins = [c1...cj]; width = w; height =
   h}]
    represents a level containing the blocks [b1...bn], the enemies [e1...ei],
    and the coins [c1...cj]. The level has a maximum x-coordinate of
    [width - 1], a maximum y-coordinate of [height - 1], and a minimum
    x-coordinate and y-coordinate of [0]. *)

(** RI: [b1...bn], [e1...ei], and [c1...cj] all have x-coordinates between [0]
    and [width - 1] and y-coordinates between [0] and [height - 1] (inclusive).
    None of these blocks, enemies, or coins represent an entity in the same
    position as any of the others. *)

let empty ?(w = 40) ?(h = 10) () =
  { blocks = []; enemies = []; coins = []; width = w; height = h }

let width lvl = lvl.width
let height lvl = lvl.height
let get_blocks lvl = lvl.blocks
let get_blocks_pos lvl = List.map (fun (a : Block.t) -> Block.pos a) lvl.blocks
let get_enemies lvl = lvl.enemies

let get_enemies_pos lvl =
  List.map (fun (a : Enemy.t) -> Enemy.pos a) lvl.enemies

let get_coins lvl = lvl.coins

(** [get_blocks_enemies_pos lvl] is a list of positions of both blocks and
    enemies in [lvl]. *)
let get_blocks_enemies_pos lvl = get_blocks_pos lvl @ get_enemies_pos lvl

let get_column lvl x =
  List.filter
    (fun (pos : Point.t) -> Point.x pos = x)
    (get_blocks_enemies_pos lvl)

let get_row lvl y =
  List.filter
    (fun (pos : Point.t) -> Point.y pos = y)
    (get_blocks_enemies_pos lvl)

let is_block lvl p = List.exists (fun b -> Block.pos b = p) lvl.blocks
let is_enemy lvl p = List.exists (fun e -> Enemy.pos e = p) lvl.enemies
let is_collision lvl p = is_block lvl p || is_enemy lvl p
let add_block lvl block = { lvl with blocks = block :: lvl.blocks }
let add_enemy lvl enemy = { lvl with enemies = enemy :: lvl.enemies }
let add_coin lvl coin = { lvl with coins = coin :: lvl.coins }

let update_enemies lvl =
  List.iter
    (fun enemy -> Enemy.update enemy lvl.width (is_collision lvl))
    lvl.enemies

let init path =
  let csv_orig = Csv.load path in
  let csv = ref csv_orig in
  let acc =
    let fst_r = List.nth (List.nth !csv 0) in
    ref
      (if fst_r 0 |> String.lowercase_ascii = "d" then (
         try
           csv := List.tl !csv;
           empty ~w:(fst_r 1 |> int_of_string) ~h:(fst_r 2 |> int_of_string) ()
         with _ ->
           csv := csv_orig;
           empty ())
       else empty ())
  in
  List.iter
    (fun r ->
      let y = int_of_string (List.nth r 0) in
      List.iteri
        (fun x c ->
          if String.trim c = "" then ()
          else
            let name = String.sub c 1 (String.length c - 1) |> String.trim in
            if String.starts_with ~prefix:"B" c then
              acc := add_block !acc (Block.init (Point.of_pair (x, y)) name)
            else if String.starts_with ~prefix:"E" c then
              acc := add_enemy !acc (Enemy.init (Point.init x y)))
        (List.tl r))
    !csv;
  !acc

let to_string lvl =
  let f to_string = List.fold_left (fun acc a -> acc ^ "\n" ^ to_string a) "" in
  "Blocks:"
  ^ f Block.to_string lvl.blocks
  ^ "\nEnemies:"
  ^ f Enemy.to_string lvl.enemies
