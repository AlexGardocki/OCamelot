type t = {
  blocks : Block.t list;
  mutable enemies : Enemy.t list;
  powerups : Powerup.t list;
  width : int;
  height : int;
}
(** AF: The record
    [{blocks = [b1...bn]; enemies = [e1...ei]; powerups = [p1...pj]; width = w; height = h}]
    represents a level containing the blocks [b1...bn], the enemies [e1...ei],
    and the powerups [p1...pj]. The level has a maximum x-coordinate of
    [width - 1], a maximum y-coordinate of [height - 1], and a minimum
    x-coordinate and y-coordinate of [0]. *)

(** RI: [b1...bn], [e1...ei], and [p1...pj] all have x-coordinates between [0]
    and [width - 1] and y-coordinates between [0] and [height - 1] (inclusive).
    None of these blocks or enemies represent an entity in the same position as
    any of the other blocks or enemies. None of these powerups are at the same
    position as any of the blocks or other powerups. *)

let empty ?(w = 50) ?(h = 10) () =
  { blocks = []; enemies = []; powerups = []; width = w; height = h }

let width lvl = lvl.width
let height lvl = lvl.height
let get_blocks lvl = lvl.blocks
let get_blocks_pos lvl = List.map (fun (a : Block.t) -> Block.pos a) lvl.blocks
let get_enemies lvl = lvl.enemies

let get_enemies_pos lvl =
  List.map (fun (a : Enemy.t) -> Enemy.pos a) lvl.enemies

let get_powerups lvl = lvl.powerups

let get_powerups_pos lvl =
  List.map (fun (a : Powerup.t) -> Powerup.pos a) lvl.powerups

(** [get_blocks_enemies_pos lvl] is a list of positions of both blocks and
    enemies in [lvl]. *)
let get_blocks_enemies_pos lvl =
  get_blocks_pos lvl @ get_enemies_pos lvl @ get_powerups_pos lvl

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
let is_powerup lvl p = List.exists (fun c -> Powerup.pos c = p) lvl.powerups
let is_collision lvl p = is_block lvl p || is_enemy lvl p
let add_block lvl block = { lvl with blocks = block :: lvl.blocks }
let add_enemy lvl enemy = { lvl with enemies = enemy :: lvl.enemies }
let add_powerup lvl powerup = { lvl with powerups = powerup :: lvl.powerups }

let clear_pos lvl point =
  let filter pos_func = List.filter (fun x -> point <> pos_func x) in
  {
    blocks = filter Block.pos lvl.blocks;
    enemies = filter Enemy.pos lvl.enemies;
    powerups = filter Powerup.pos lvl.powerups;
    width = lvl.width;
    height = lvl.height;
  }

let entity_at pos entities pos_func =
  let rec entity_at_aux = function
    | h :: t -> if pos_func h = pos then h else entity_at_aux t
    | [] -> raise (Failure "Not Found")
  in
  entity_at_aux entities

let enemy_at pos lvl = entity_at pos lvl.enemies Enemy.pos
let powerup_at pos lvl = entity_at pos lvl.powerups Powerup.pos

(** [move player dx dy lvl] changes the position of the player [player] in [lvl]
    by [dx] in the x direction and [dy] in the y direction if the new position
    is open. *)
let move player dx dy lvl =
  let new_pos =
    Point.bound
      (Point.translate (Player.pos player) dx dy)
      (0, width lvl)
      (0, height lvl)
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

let update_player player lvl input =
  let player_pos = Player.pos player in
  (* [on_ground] is [true] if the player at [pos] in [lvl] has a block or enemy
     beneath them, otherwise [false]. *)
  let on_ground = is_collision lvl (Point.translate player_pos 0 1) in
  if Player.is_jumping player then do_jump player lvl
  else if (* Fall if not on ground *)
          not on_ground then move player 0 1 lvl;
  (match input with
  | Input.Jump -> if on_ground then do_jump player lvl
  | Input.Left -> move player (-1) 0 lvl
  | Input.Right -> move player 1 0 lvl
  | _ -> ());
  if Player.coins player >= 3 then (
    Player.increment_lives player;
    Player.inc_coins player (-3));
  if Player.is_invulnerable player then Player.dec_invul_time player
  else if is_enemy lvl player_pos || Point.y player_pos = lvl.height then (
    Player.decrement_lives player;
    Player.make_invulnerable player)
  else if is_powerup lvl player_pos then
    let powerup = powerup_at player_pos lvl in
    if Powerup.collect powerup then
      match int_of_string_opt (Powerup.species powerup) with
      | Some x -> Player.inc_coins player x
      | None -> ()

(** [remove_enemy lvl enemy] removes [enemy] from [lvl]. *)
let remove_enemy lvl enemy =
  let rec remove_enemy_aux = function
    | h :: t -> if h = enemy then t else h :: remove_enemy_aux t
    | [] -> []
  in
  lvl.enemies <- remove_enemy_aux lvl.enemies

let update_enemies lvl player =
  List.iter
    (fun enemy ->
      if Enemy.is_shooting enemy (is_collision lvl) (width lvl) then
        (* Shoot cannon by creating projectile *)
        lvl.enemies <-
          Enemy.init_projectile
            (Point.translate (Enemy.pos enemy) (1 * Enemy.dir enemy) 0)
            (Enemy.dir enemy)
          :: lvl.enemies)
    lvl.enemies;

  List.iter
    (fun enemy ->
      let dead = Enemy.update enemy (width lvl) (is_collision lvl) player in
      if dead || Point.y (Enemy.pos enemy) >= lvl.height then
        remove_enemy lvl enemy)
    lvl.enemies

(** [init_dim csv] is a reference to an empty level with dimensions based on
    [csv]. It also removes the dimensions row from [csv]. *)
let init_dim csv =
  let fst_r = List.nth (List.nth !csv 0) in
  ref
    (if fst_r 0 |> String.lowercase_ascii = "d" then
       try
         let w = fst_r 1 |> int_of_string in
         let h = fst_r 2 |> int_of_string in
         csv := List.tl !csv;
         empty ~w ~h ()
       with _ -> empty ()
     else empty ())

let init path =
  let csv = ref (Csv.load path) in
  if !csv = [] then empty ()
  else
    let acc = init_dim csv in
    List.iter
      (fun r ->
        let y = int_of_string (List.nth r 0) in
        if y >= 0 && y < !acc.height then
          List.iteri
            (fun x c ->
              if x >= 0 && x < !acc.width then
                if String.trim c = "" then ()
                else
                  let name =
                    String.sub c 1 (String.length c - 1)
                    |> String.trim |> String.lowercase_ascii
                  in
                  if String.starts_with ~prefix:"B" c then
                    acc :=
                      add_block !acc (Block.init (Point.of_pair (x, y)) name)
                  else if String.starts_with ~prefix:"E" c then
                    if name = "frog" then
                      acc := add_enemy !acc (Enemy.init_frog (Point.init x y))
                    else if name = "cannon" then
                      acc := add_enemy !acc (Enemy.init_cannon (Point.init x y))
                    else if name = "bat" then
                      acc := add_enemy !acc (Enemy.init_bat (Point.init x y))
                    else acc := add_enemy !acc (Enemy.init (Point.init x y))
                  else if String.starts_with ~prefix:"P" c then
                    acc := add_powerup !acc (Powerup.init (Point.init x y) name))
            (List.tl r))
      !csv;
    !acc

let to_string lvl =
  let f to_string = List.fold_left (fun acc a -> acc ^ "\n" ^ to_string a) "" in
  "Blocks:"
  ^ f Block.to_string lvl.blocks
  ^ "\nEnemies:"
  ^ f Enemy.to_string lvl.enemies
  ^ "\nPowerups:"
  ^ f Powerup.to_string lvl.powerups

let to_csv lvl =
  let max_x = ref 0 in
  let max_y = ref 0 in
  get_blocks_enemies_pos lvl |> List.map Point.to_pair
  |> List.iteri (fun i (x, y) ->
         if x + 1 > !max_x then max_x := x + 1;
         if y + 1 > !max_y then max_y := y + 1);
  let acc = Array.init !max_y (fun _ -> Array.make !max_x "") in
  let iter pos_func str name_func =
    List.iter (fun b ->
        match pos_func b |> Point.to_pair with
        | x, y -> acc.(y).(x) <- str ^ " " ^ name_func b |> String.trim)
  in
  iter Block.pos "B" (fun _ -> "") lvl.blocks;
  iter Enemy.pos "E" Enemy.species lvl.enemies;
  iter Powerup.pos "P" Powerup.species lvl.powerups;
  (* Csv.save ("/level" ^ path) *)
  [ "d"; string_of_int lvl.width; string_of_int lvl.height ]
  :: Array.to_list
       (Array.mapi (fun index a -> string_of_int index :: Array.to_list a) acc)
