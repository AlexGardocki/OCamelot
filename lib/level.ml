type t = {
  blocks : Block.t list;
  enemies : Enemy.t list;
  w : int;
  h : int;
}

let empty ?(w = 20) ?(h = 20) () = { blocks = []; enemies = []; w; h }
let get_blocks t = t.blocks
let get_blocks_pos t = List.map (fun (a : Block.t) -> Block.pos a) t.blocks
let get_enemies t = t.enemies
let get_enemies_pos t = List.map (fun (a : Enemy.t) -> Enemy.pos a) t.enemies

(** [get_blocks_enemies_pos t] is a list of positions of both blocks and enemies
    in [t]. *)
let get_blocks_enemies_pos t = get_blocks_pos t @ get_enemies_pos t

let get_column t x =
  List.filter (fun (pos : Point.t) -> pos.x = x) (get_blocks_enemies_pos t)

let get_row t y =
  List.filter (fun (pos : Point.t) -> pos.y = y) (get_blocks_enemies_pos t)

let is_collision t p = List.filter (( = ) p) (get_blocks_enemies_pos t) <> []
let add_block t pos_name = { t with blocks = pos_name :: t.blocks }
let add_enemy t pos_name = { t with enemies = pos_name :: t.enemies }

let init path =
  let csv_orig = Csv.load path in
  let csv = ref csv_orig in
  let acc =
    (** [fst_r n] reads the [n]-th element of the first row of [csv]. *)
    let fst_r = List.nth (List.nth !csv 0) in
    ref
      (if
         (* Read dimensions of level if specified *)
         fst_r 0 |> String.lowercase_ascii = "d"
       then (
         try
           csv := List.tl !csv;
           empty ~w:(fst_r 1 |> int_of_string) ~h:(fst_r 2 |> int_of_string) ()
         with _ ->
           csv := csv_orig;
           empty ())
       else (* Default dimensions to 20 by 20 *)
         empty ())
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
              acc := add_block !acc (Block.init { x; y } name)
            else if String.starts_with ~prefix:"E" c then
              acc := add_enemy !acc (Enemy.init { x; y } name))
        (List.tl r))
    !csv;
  !acc

let to_string t =
  let f to_string = List.fold_left (fun acc a -> acc ^ "\n" ^ to_string a) "" in
  "Blocks:" ^ f Block.to_string t.blocks ^ "\nEnemies:"
  ^ f Enemy.to_string t.enemies
