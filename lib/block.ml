type t = {
  pos : Point.t;
  name : string;
}
(** AF: The record [{pos = p; name = n}] represents a block at position [p] with
    name [n]. The name is not relevant to its behavior other than its string
    representation. *)

(** RI: Both the x-coordinate and y-coordinate of [p] must be non-negative. *)

let init pos name = { pos; name }

let to_string t =
  Printf.sprintf "pos: %s; name: %s" (Point.to_string t.pos) t.name

let pos block = block.pos
