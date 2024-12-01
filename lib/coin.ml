type t = {
  pos : Point.t;
  value : int;
  collected : bool ref;
}
(** AF: The record [{pos = p; value = v; collected = ref c}] represents a coin
    at position [p] with a value of [value]. If [c] is [true], then the coin has
    been collected. Otherwise, [c] has not been collected. *)

(** RI: Both the x-coordinate and y-coordinate of [p] must be non-negative. *)

let init pos value = { pos; value; collected = ref false }

let to_string t =
  Printf.sprintf "pos: %s; value: %i" (Point.to_string t.pos) t.value

let pos coin = coin.pos

let collect coin =
  if not !(coin.collected) then (
    coin.collected := true;
    true)
  else false

let value coin = coin.value
let reset coin = coin.collected := false
