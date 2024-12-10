Random.self_init ()

type species =
  | Goomba
  | Cannon
  | Projectile
  | Frog

(** [species] is the type of an enemy's species. [Goomba]s move back and forth
    and can be killed by stomping on them. [Cannon]s move back and forth and
    shoot projectiles. They can be killed by stomping on them. [Projectile]s
    move in a fixed direction until dying after a fixed amount of time passes or
    they collide with something. [Frog]s move back and forth and jump
    periodically. They cannot be killed. *)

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

(** [shoot_frequency] is how often enemies that shoot projectiles should shoot. *)
let shoot_frequency = 2

(** [goomba_move_time] is how many frames it takes for a goomba to move. *)
let goomba_move_time = 8

(** [cannon_move_time] is how many frames it takes for a cannon to move. *)
let cannon_move_time = 20

(** [frog_move_time] is how many frames it takes for a frog to move. *)
let frog_move_time = 6

(** [projectile_life] is how many frames a projectile should last for. *)
let projectile_life = 40

(** [init_with pos species] is an enemy with position [pos], move counter [0],
    direction [1], species [species], and is currently alive. *)
let init_with pos species = { pos; move_counter = 0; dir = 1; species }

let init pos = init_with pos Goomba
let init_cannon pos = init_with pos Cannon
let init_frog pos = init_with pos Frog

let init_projectile pos dir =
  { pos; move_counter = 0; dir; species = Projectile }

let to_string t =
  let pos_str = Printf.sprintf "%s" (Point.to_string t.pos) in
  let species_str =
    match t.species with
    | Goomba -> "Goomba"
    | Cannon -> "Cannon"
    | Projectile -> "Projectile"
    | Frog -> "Frog"
  in
  Printf.sprintf "Enemy (%s) at %s" species_str pos_str

let string_rep t =
  match t.species with
  | Goomba -> "G"
  | Cannon -> "C"
  | Projectile -> "-"
  | Frog -> "F"

let pos t = t.pos
let dir t = t.dir
let is_shooting t = t.species = Cannon && Random.int 100 < shoot_frequency

(** [try_horizontal_move t level_width is_collision dx] attempts to move enemy
    [t] horizontally by [dx], checking bounds and collisions. If possible,
    updates [t.pos]. Returns [true] if moved, [false] otherwise. *)
let try_horizontal_move t level_width is_collision dx =
  let new_x = Point.x t.pos + dx in
  if new_x >= 0 && new_x < level_width then
    let new_pos = Point.init new_x (Point.y t.pos) in
    if not (is_collision new_pos) then (
      t.pos <- new_pos;
      true)
    else false
  else false

(** [try_vertical_move t is_collision dy] attempts to move enemy [t] vertically
    by [dy], checking collisions. No need to check width bounds here since
    vertical move doesn't change x. Returns [true] if moved, [false] otherwise. *)
let try_vertical_move t is_collision dy =
  let new_y = Point.y t.pos + dy in
  if new_y >= 0 then
    let new_pos = Point.init (Point.x t.pos) new_y in
    if not (is_collision new_pos) then (
      t.pos <- new_pos;
      true)
    else false
  else false

(** [is_stomped enemy player_pos] is [true] if [enemy] will be stomped by the
    player at [player_pos]. Otherwise, it is [false]. *)
let is_stomped enemy player_pos = Point.translate enemy.pos 0 (-1) = player_pos

(** [update_goomba enemy level_width is_collision player_pos] updates [enemy]
    and is [true] if [enemy] died. Otherwise, it is [false]. Requires [enemy] is
    a goomba. *)
let update_goomba enemy level_width is_collision player_pos =
  enemy.move_counter <- enemy.move_counter mod goomba_move_time;
  (if enemy.move_counter = 0 then
     let blocked =
       (* Try to move *)
       not (try_horizontal_move enemy level_width is_collision enemy.dir)
     in
     if blocked then (* Turn around if blocked *)
       enemy.dir <- -enemy.dir);
  (* Return whether player stomped on [enemy] *)
  is_stomped enemy player_pos

(** [update_frog enemy level_width is_collision player_pos] updates [enemy] and
    is [true] if [enemy] died. Otherwise, it is [false]. Requires [enemy] is a
    frog. *)
let update_frog t level_width is_collision player_pos =
  t.move_counter <- t.move_counter mod frog_move_time;
  let is_jump_turn = t.move_counter = 0 in

  (* Gravity check: if no block under frog, move it down *)
  let below = Point.translate t.pos 0 1 in
  if not (is_collision below) then (* Move down one cell *)
    t.pos <- below
  else if (* If on ground, check jump turn *)
          is_jump_turn then (
    let above = Point.init (Point.x t.pos) (max 0 (Point.y t.pos - 1)) in
    if not (is_collision above) then (* Jump up *)
      t.pos <- above;

    (* Then try horizontal move *)
    let blocked = not (try_horizontal_move t level_width is_collision t.dir) in
    if blocked then t.dir <- -t.dir);
  false

let update t level_width is_collision player_pos =
  t.move_counter <- t.move_counter + 1;
  match t.species with
  | Goomba -> update_goomba t level_width is_collision player_pos
  | Cannon ->
      t.move_counter <- t.move_counter mod cannon_move_time;
      if t.move_counter = 0 then
        if not (try_horizontal_move t level_width is_collision t.dir) then
          t.dir <- -t.dir;
      is_stomped t player_pos
  | Projectile ->
      (* FIXME: Player and projectile can phase through each other *)
      if t.move_counter > projectile_life then true
      else if t.pos = player_pos then true
      else if t.move_counter mod 4 = 0 then
        not (try_horizontal_move t level_width is_collision t.dir)
      else false
  | Frog -> update_frog t level_width is_collision player_pos
