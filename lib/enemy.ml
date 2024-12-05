type species =
  | Goomba
  | Cannon
  | Projectile

type t = {
  mutable pos : Point.t;
  mutable move_counter : int;
  mutable dir : int;
  species : species;
  mutable is_alive : bool;
}

let init pos =
  { pos; move_counter = 0; dir = 1; species = Cannon; is_alive = true }

let init_projectile pos dir =
  { pos; move_counter = 0; dir; species = Projectile; is_alive = true }

let to_string t =
  let pos_str = Printf.sprintf "%s" (Point.to_string t.pos) in
  Printf.sprintf "Enemy at %s" pos_str

let string_rep t =
  match t.species with
  | Goomba -> "G"
  | Cannon -> "W"
  | Projectile -> "-"

let pos t = t.pos
let dir t = t.dir
let shoots_projectiles t = t.species = Cannon
let is_alive t = t.is_alive

let update t level_width is_collision player_pos =
  match t.species with
  | Goomba ->
      t.move_counter <- t.move_counter + 1;
      if t.move_counter mod 8 = 0 then
        let new_x = Point.x t.pos + t.dir in
        if new_x >= 0 && new_x < level_width then
          let new_pos = Point.init new_x (Point.y t.pos) in
          if not (is_collision new_pos) then t.pos <- new_pos
          else t.dir <- -1 * t.dir
        else t.dir <- -1 * t.dir
  | Cannon ->
      t.move_counter <- t.move_counter + 1;
      print_endline (Point.to_string player_pos);
      print_endline (Point.to_string t.pos);
      if Point.init (Point.x t.pos+1) (Point.y t.pos) = player_pos then
        t.is_alive <- false
      else if Point.init (Point.x t.pos) (Point.y t.pos - 1) = player_pos then
        t.is_alive <- false
      else if t.move_counter mod 20 = 0 && t.is_alive = true then
        let new_x = Point.x t.pos + t.dir in
        if new_x >= 0 && new_x < level_width then
          let new_pos = Point.init new_x (Point.y t.pos) in
          if not (is_collision new_pos) then t.pos <- new_pos
          else t.dir <- -1 * t.dir
        else t.dir <- -1 * t.dir
  | Projectile ->
      t.move_counter <- t.move_counter + 1;
      if t.move_counter < 30 && t.is_alive = true then
        if t.move_counter mod 4 = 0 then
          let new_x = Point.x t.pos + t.dir in
          if (Point.x t.pos = Point.x player_pos) && (Point.y t.pos = Point.y player_pos) then
            t.is_alive <- false
          else if new_x >= 0 && new_x < level_width then
            let new_pos = Point.init new_x (Point.y t.pos) in
            if not (is_collision new_pos) then t.pos <- new_pos
            else t.is_alive <- false
          else t.is_alive <- false
        else ()
      else t.is_alive <- false
