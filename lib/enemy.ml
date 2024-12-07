type species =
  | Goomba
  | Cannon
  | Projectile
  | Frog

type t = {
  mutable pos : Point.t;
  mutable move_counter : int;
  mutable dir : int;
  species : species;
  mutable is_alive : bool;
}

let init pos =
  { pos; move_counter = 0; dir = 1; species = Cannon; is_alive = true }

let init_frog pos =
  { pos; move_counter = 0; dir = 1; species = Frog; is_alive = true }

let init_projectile pos dir =
  { pos; move_counter = 0; dir; species = Projectile; is_alive = true }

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
  | Cannon -> "W"
  | Projectile -> "-"
  | Frog -> "F"

let pos t = t.pos
let dir t = t.dir
let shoots_projectiles t = t.species = Cannon
let is_alive t = t.is_alive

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

let update t level_width is_collision player_pos =
  match t.species with
  | Goomba ->
      t.move_counter <- t.move_counter + 1;
      if t.move_counter mod 8 = 0 then
        if not (try_horizontal_move t level_width is_collision t.dir) then
          t.dir <- -t.dir
  | Cannon ->
      t.move_counter <- t.move_counter + 1;
      print_endline (Point.to_string player_pos);
      print_endline (Point.to_string t.pos);
      if Point.init (Point.x t.pos + 1) (Point.y t.pos) = player_pos then
        t.is_alive <- false
      else if Point.init (Point.x t.pos) (Point.y t.pos - 1) = player_pos then
        t.is_alive <- false
      else if t.move_counter mod 20 = 0 && t.is_alive then
        if not (try_horizontal_move t level_width is_collision t.dir) then
          t.dir <- -t.dir
  | Projectile ->
      t.move_counter <- t.move_counter + 1;
      if t.move_counter < 30 && t.is_alive = true then
        if t.move_counter mod 4 = 0 then
          if
            Point.x t.pos = Point.x player_pos
            && Point.y t.pos = Point.y player_pos
          then t.is_alive <- false
          else
            let new_x = Point.x t.pos + t.dir in
            if new_x >= 0 && new_x < level_width then
              let new_pos = Point.init new_x (Point.y t.pos) in
              if not (is_collision new_pos) then t.pos <- new_pos
              else t.is_alive <- false
            else t.is_alive <- false
        else ()
      else t.is_alive <- false
  | Frog ->
      t.move_counter <- t.move_counter + 1;
      let is_jump_turn = t.move_counter mod 4 = 0 in

      (* Gravity check: if no block under frog, move it down *)
      let below = Point.init (Point.x t.pos) (Point.y t.pos + 1) in
      if not (is_collision below) then (* Move down one cell *)
        t.pos <- below
      else if (* If on ground, check jump turn *)
              is_jump_turn then (
        let above = Point.init (Point.x t.pos) (Point.y t.pos - 1) in
        if not (is_collision above) then (* Jump up *)
          t.pos <- above;

        (* Then try horizontal move *)
        let new_x = Point.x t.pos + t.dir in
        if new_x < 0 || new_x >= level_width then t.dir <- -t.dir
        else
          let new_pos = Point.init new_x (Point.y t.pos) in
          if is_collision new_pos then t.dir <- -t.dir else t.pos <- new_pos)
