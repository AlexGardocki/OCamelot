Random.self_init ()

type t = {
  blocks : Block.t list;
  mutable enemies : Enemy.t list;
  powerups : Powerup.t list;
  width : int;
  height : int;
}
(** AF: The record
    [{blocks = [b1...bn]; enemies = [e1...ei]; powerups = [p1...pj]; width = w; height =
   h}]
    represents a level containing the blocks [b1...bn], the enemies [e1...ei],
    and the powerups [p1...pj]. The level has a maximum x-coordinate of
    [width - 1], a maximum y-coordinate of [height - 1], and a minimum
    x-coordinate and y-coordinate of [0]. *)

(** RI: [b1...bn], [e1...ei], and [p1...pj] all have x-coordinates between [0]
    and [width - 1] and y-coordinates between [0] and [height - 1] (inclusive).
    None of these blocks, enemies, or powerups represent an entity in the same
    position as any of the others. *)

let to_string lvl =
  let f to_string = List.fold_left (fun acc a -> acc ^ "\n" ^ to_string a) "" in
  "Blocks:"
  ^ f Block.to_string lvl.blocks
  ^ "\nEnemies:"
  ^ f Enemy.to_string lvl.enemies

let empty ?(w = 40) ?(h = 10) () =
  { blocks = []; enemies = []; powerups = []; width = w; height = h }

let width lvl = lvl.width
let height lvl = lvl.height
let get_blocks lvl = lvl.blocks
let get_blocks_pos lvl = List.map (fun (a : Block.t) -> Block.pos a) lvl.blocks
let get_enemies lvl = lvl.enemies

let get_enemies_pos lvl =
  List.map (fun (a : Enemy.t) -> Enemy.pos a) lvl.enemies

let get_powerups lvl = lvl.powerups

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
let add_powerup lvl powerup = { lvl with powerups = powerup :: lvl.powerups }

let rec enemy_at pos enemy_list =
  match enemy_list with
  | [ h ] -> h
  | h :: t -> if Enemy.pos h = pos then h else enemy_at pos t
  | _ -> raise (Failure "Not Found")

(** [remove_index index enemy_list] is a helper function that takes a list
    [enemy_list] and returns that same list with element at index [index]
    removed. Raises [Failure "IOB"] if index is out of bounds *)
let rec remove_index index enemy_list =
  match enemy_list with
  | [ h ] -> if index = 0 then [] else raise (Failure "IOB")
  | h :: t -> if index = 0 then t else h :: remove_index (index - 1) t
  | _ -> []

(** [move player dx dy lvl] changes the position of the player [player] in [lvl]
    by [dx] in the x direction and [dy] in the y direction if the new position
    is open. *)
let move player dx dy lvl =
  let new_pos =
    Point.bound
      (Point.translate (Player.pos player) dx dy)
      (0, width lvl - 1)
      (0, height lvl - 1)
  in
  if not (is_block lvl new_pos) then Player.set_pos player new_pos

(** [do_jump player lvl] does the movement, physics, and collision detection for
    [player] to jump in [lvl]. *)
let do_jump player lvl =
  let new_pos = Point.translate (Player.pos player) 0 (-1) in
  if is_block lvl new_pos || Point.y new_pos < 0 then
    (* End momentum if jump is blocked *)
    Player.end_jump player
  else (
    (* Do movement for jump *)
    Player.set_pos player new_pos;
    (* Update jump progress *)
    Player.jump player)

(**[update_vulnerability player] changes the invulnerability when the timer runs
   up as the function keeps decrementing the player*)
let update_vulnerability player =
  if Player.vulnerability player then Player.decrement_timer player;
  if Player.player_vulnerability_time player <= 0 then (
    Player.change_vulnerability player;
    Player.reset_timer player)

let update_player player lvl input =
  (* [on_ground] is [true] if the player at [pos] in [lvl] has a block or enemy
     beneath them, otherwise [false]. *)
  let on_ground = is_collision lvl (Point.translate (Player.pos player) 0 1) in
  if Player.is_jumping player then do_jump player lvl
  else if (* Fall if not on ground *)
          not on_ground then move player 0 1 lvl;
  (match input with
  | Input.Jump -> if on_ground then do_jump player lvl
  | Input.Left -> move player (-1) 0 lvl
  | Input.Right -> move player 1 0 lvl
  | _ -> ());
  Printf.printf "%s" (string_of_bool (Player.vulnerability player));
  Printf.printf "%s" (string_of_int (Player.player_vulnerability_time player));
  if Player.vulnerability player then update_vulnerability player;
  if is_enemy lvl (Player.pos player) then
    if not (Player.vulnerability player) then (
      Player.decrement_lives player;
      Player.change_vulnerability player;
      let lives = Player.lives player in
      Printf.printf "Lives: %d" lives;
      if lives <= 0 then raise (Failure "Died"))

let update_enemies lvl player =
  List.iter
    (fun enemy ->
      let enemy_pos = Enemy.pos enemy in
      if Enemy.shoots_projectiles enemy && Random.int 100 < 2 then
        lvl.enemies <-
          Enemy.init_projectile
            (Point.init
               (Point.x enemy_pos + (2 * Enemy.dir enemy))
               (Point.y enemy_pos))
            (Enemy.dir enemy)
          :: lvl.enemies)
    lvl.enemies;
  List.iteri
    (fun i enemy ->
      if not (Enemy.is_alive enemy) then
        lvl.enemies <- remove_index i lvl.enemies
      else Enemy.update enemy lvl.width (is_collision lvl) (Player.pos player))
    lvl.enemies

let init path =
  let csv_orig = Csv.load path in
  if csv_orig = [] then empty ()
  else
    let csv = ref csv_orig in
    let acc =
      let fst_r = List.nth (List.nth !csv 0) in
      ref
        (if fst_r 0 |> String.lowercase_ascii = "d" then (
           try
             csv := List.tl !csv;
             empty
               ~w:(fst_r 1 |> int_of_string)
               ~h:(fst_r 2 |> int_of_string)
               ()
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
                acc := add_enemy !acc (Enemy.init (Point.init x y))
              else if String.starts_with ~prefix:"P" c then
                acc := add_powerup !acc (Powerup.init (Point.init x y) name))
          (List.tl r))
      !csv;
    !acc

let to_csv lvl path =
  let acc = Array.init lvl.width (fun _ -> Array.make lvl.height "") in
  let iter pos_func str =
    List.iter (fun b ->
        match pos_func b |> Point.to_pair with
        | x, y -> acc.(x).(y) <- str)
  in
  iter Block.pos "B" lvl.blocks;
  iter Enemy.pos "E" lvl.enemies;
  iter Powerup.pos "P" lvl.powerups;
  Csv.save ("/level" ^ path)
    ([ "d"; string_of_int lvl.width; string_of_int lvl.height ]
    :: Array.to_list (Array.map Array.to_list acc))
