Random.self_init ()

type species =
  | Goomba
  | Bat
  | Cannon
  | Projectile
  | Frog

(** [species] is the type of an enemy's species. [Goomba]s move back and forth
    and can be killed by stomping on them. [Bat]s are like [Goomba]s, except
    they are not affected by gravity. [Cannon]s move back and forth and shoot
    projectiles. They can be killed by stomping on them. [Projectile]s move in a
    fixed direction until dying after a fixed amount of time passes or they
    collide with something. [Frog]s move back and forth and jump periodically.
    They cannot be killed. *)

type t = {
  mutable pos : Point.t;
  mutable move_counter : int;
  mutable dir : int;
  species : species;
}
(** AF: The record [{pos = p; move_counter = c; dir = d; species = s}]
    represents an enemy at position [p] of species [s]. If [d] is greater than
    [0], it is facing to the right. If [d] is less than [0], it is facing to the
    left. [c] defines the state of movement of the enemy based on its species. *)

(** RI: Both the x-coordinate and y-coordinate of [p] must be non-negative. [c]
    must also be non-negative. *)

(* ===== SPECIES ATTRIBUTES ===== *)

(** [move_time species] is how many frames it takes for an enemy of species
    [species] to move. *)
let move_time = function
  | Goomba | Bat -> 8
  | Cannon -> 20
  | Frog -> 15
  | Projectile -> 4

(** [shoot_frequency] is how often enemies that shoot projectiles should shoot. *)
let shoot_frequency = 2

(** [projectile_life] is how many frames a projectile should last for. *)
let projectile_life = 40

(* ===== END OF SPECIES ATTRIBUTES ===== *)

(** [init_with pos species] is an enemy with position [pos], move counter [0],
    direction [1], and species [species]. *)
let init_with pos species = { pos; move_counter = 0; dir = 1; species }

let init pos = init_with pos Goomba
let init_cannon pos = init_with pos Cannon
let init_frog pos = init_with pos Frog
let init_bat pos = init_with pos Bat

let init_projectile pos dir =
  { pos; move_counter = 0; dir; species = Projectile }

let species t =
  match t.species with
  | Goomba -> "Goomba"
  | Bat -> "Bat"
  | Cannon -> "Cannon"
  | Projectile -> "Projectile"
  | Frog -> "Frog"

let to_string t =
  let pos_str = Printf.sprintf "%s" (Point.to_string t.pos) in
  Printf.sprintf "Enemy (%s) at %s" (species t) pos_str

let string_rep t =
  match t.species with
  | Goomba -> "G"
  | Bat -> "B"
  | Cannon -> "C"
  | Projectile -> "-"
  | Frog -> "F"

let pos t = t.pos
let dir t = t.dir

(** [can_shoot enemy is_collision level_width] is [true] if [enemy] can shoot
    given the collision function [is_collision] and the width of the level
    [level_width]. Otherwise, it is [false]. *)
let can_shoot t is_collision level_width =
  if t.species <> Cannon then false
  else
    let spawn_x = Point.x t.pos + t.dir in
    let spawn_pos = Point.init spawn_x (Point.y t.pos) in
    spawn_x >= 0 && spawn_x < level_width && not (is_collision spawn_pos)

let is_shooting t is_collision level_width =
  t.species = Cannon
  && Random.int 100 < shoot_frequency
  && can_shoot t is_collision level_width

(** [try_horizontal_move t level_width is_collision dx] attempts to move enemy
    [t] horizontally by [dx], checking bounds and collisions. If possible,
    updates [t.pos]. Returns [true] if moved, [false] otherwise. *)
let try_horizontal_move t level_width is_collision dx =
  let new_x = Point.x t.pos + dx in
  let new_pos = Point.init new_x (Point.y t.pos) in
  if is_collision new_pos || new_x < 0 || new_x >= level_width then false
  else (
    t.pos <- new_pos;
    true)

(** [try_vertical_move t is_collision dy] attempts to move enemy [t] vertically
    by [dy], checking collisions. No need to check width bounds here since
    vertical move doesn't change x. Returns [true] if moved, [false] otherwise. *)
let try_vertical_move t is_collision dy =
  let new_y = Point.y t.pos + dy in
  let new_pos = Point.init (Point.x t.pos) new_y in
  if is_collision new_pos || new_y < 0 then false
  else (
    t.pos <- new_pos;
    true)

(** [is_stomped enemy player_pos] is [true] if [enemy] will be stomped by the
    player at [player_pos]. Otherwise, it is [false]. *)
let is_stomped enemy player_pos = Point.translate enemy.pos 0 (-1) = player_pos

(** [do_standard_mvmt enemy level_width is_collision] moves [enemy] based on a
    standard movement pattern: the enemy moves in a direction until hitting an
    object, after which it changes directions. *)
let do_standard_mvmt enemy level_width is_collision =
  if enemy.move_counter = 0 then
    let blocked =
      (* Try to move *)
      not (try_horizontal_move enemy level_width is_collision enemy.dir)
    in
    if blocked then (* Turn around if blocked *)
      enemy.dir <- -enemy.dir

(** [update_goomba enemy level_width is_collision player_pos] updates [enemy]
    and is [true] if [enemy] died. Otherwise, it is [false]. Requires [enemy] is
    a goomba. *)
let update_goomba enemy level_width is_collision player_pos =
  enemy.move_counter <- enemy.move_counter mod move_time Goomba;

  (* Gravity check: if no block under enemy, move it down *)
  let fell = try_vertical_move enemy is_collision 1 in
  if not fell then do_standard_mvmt enemy level_width is_collision;

  (* Return whether player stomped on [enemy] *)
  is_stomped enemy player_pos

(** [update_bat enemy level_width is_collision player_pos] updates [enemy] and
    is [true] if [enemy] died. Otherwise, it is [false]. Requires [enemy] is a
    goomba. *)
let update_bat enemy level_width is_collision player_pos =
  enemy.move_counter <- enemy.move_counter mod move_time Bat;
  do_standard_mvmt enemy level_width is_collision;
  (* Return whether player stomped on [enemy] *)
  is_stomped enemy player_pos

(** [update_cannon enemy level_width is_collision player_pos] updates [enemy]
    and is [true] if [enemy] died. Otherwise, it is [false]. Requires [enemy] is
    a cannon. *)
let update_cannon enemy level_width is_collision player_pos =
  enemy.move_counter <- enemy.move_counter mod move_time Cannon;

  (* Gravity check: if no block under enemy, move it down *)
  let fell = try_vertical_move enemy is_collision 1 in
  if not fell then do_standard_mvmt enemy level_width is_collision;

  (* Return whether player stomped on [enemy] *)
  is_stomped enemy player_pos

(** [update_frog enemy level_width is_collision player_pos] updates [enemy] and
    is [true] if [enemy] died. Otherwise, it is [false]. Requires [enemy] is a
    frog. *)
let update_frog enemy level_width is_collision player_pos =
  enemy.move_counter <- enemy.move_counter mod move_time Frog;

  (* Gravity check: if no block under frog, move it down *)
  let fell =
    enemy.move_counter mod 4 = 0 && try_vertical_move enemy is_collision 1
  in

  (* Only jump if on ground *)
  if (not fell) && enemy.move_counter = 0 then (
    let above =
      Point.init (Point.x enemy.pos) (max 0 (Point.y enemy.pos - 1))
    in
    if not (is_collision above) then (* Jump up *)
      enemy.pos <- above;

    (* Then try horizontal move *)
    do_standard_mvmt enemy level_width is_collision);
  false

let update t level_width is_collision player =
  let player_pos = Player.pos player in
  t.move_counter <- t.move_counter + 1;
  let enemy_died =
    match t.species with
    | Goomba -> update_goomba t level_width is_collision player_pos
    | Bat -> update_bat t level_width is_collision player_pos
    | Cannon -> update_cannon t level_width is_collision player_pos
    | Projectile ->
        (* If projectile life exceeded, die *)
        if t.move_counter > projectile_life then true
          (* If the projectile hits the player, die *)
        else if t.pos = player_pos then true
        else
          (* Attempt to move horizontally every frame now *)
          let blocked =
            not (try_horizontal_move t level_width is_collision t.dir)
          in
          if blocked then
            (* If we can't move forward due to a wall or boundary, die *)
            true
          else false
    | Frog -> update_frog t level_width is_collision player_pos
  in
  if player_pos = t.pos && not (Player.is_invulnerable player) then (
    Player.decrement_lives player;
    Player.make_invulnerable player);
  enemy_died
