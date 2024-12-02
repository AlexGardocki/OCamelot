type t = {
  mutable pos : Point.t;
  mutable move_counter : int;
}

let init pos = { pos; move_counter = 0 }

let to_string t =
  let pos_str = Printf.sprintf "(%d,%d)" t.pos.x t.pos.y in
  Printf.sprintf "Enemy at %s" pos_str

let pos t = t.pos

let update t level_width is_collision =
  t.move_counter <- t.move_counter + 1;
  if t.move_counter mod 2 = 0 then
    let dir = if Random.bool () then 2 else -2 in
    let new_x = t.pos.x + dir in
    if new_x >= 0 && new_x < level_width then
      let new_pos = { t.pos with x = new_x } in
      if not (is_collision new_pos) then t.pos <- new_pos
