type t = { pos : Point.t (* TODO *) }

let init pos b = { pos } (* TODO *)
let to_string a = Printf.sprintf "Enemy at %s" (Point.to_string a.pos)
let pos enemy = enemy.pos
(* TODO *)
