type t = {
  pos : Point.t;
  name : string;
}

let init pos name = { pos; name }

let to_string t =
  Printf.sprintf "pos: %s; name: %s" (Point.to_string t.pos) t.name

let pos block = block.pos
