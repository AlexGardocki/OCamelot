type t = {
  pos : Point.t;
  name : string;
}

let init pos name = { pos; name }

let to_string t =
  "pos: (" ^ string_of_int t.pos.x ^ "," ^ string_of_int t.pos.y ^ "); name: "
  ^ t.name

let pos block = block.pos
