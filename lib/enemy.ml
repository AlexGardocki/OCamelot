type t = { pos : Point.t (* TODO *) }

let init pos b = { pos } (* TODO *)

let to_string a =
  let pos_str = Printf.sprintf "(%d,%d)" a.pos.x a.pos.y in
  Printf.sprintf "Enemy at %s" pos_str

let pos enemy = enemy.pos
(* TODO *)
