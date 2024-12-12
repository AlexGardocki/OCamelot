type species =
  | Coin of int
  | Slow_enemies
  | Double_coins
  | Double_jump

type t = {
  pos : Point.t;
  species : species;
  collected : bool ref;
}
(** AF: The record [{pos = p; species = s; collected = ref c}] represents a
    powerup of species [s] at position [p]. If [c] is [true], then the powerup
    has been collected. Otherwise, [c] has not been collected. *)

(** RI: Both the x-coordinate and y-coordinate of [p] must be non-negative. *)

let init pos ?(value = 1) species_str =
  {
    pos;
    species =
      (match String.lowercase_ascii species_str with
      | "coin" -> Coin value
      | "slow_enemies" -> Slow_enemies
      | "double_coins" -> Double_coins
      | "double_jump" -> Double_jump
      | _ -> failwith "Powerup.init: invalid species");
    collected = ref false;
  }

let pos powerup = powerup.pos

let species powerup =
  match powerup.species with
  | Coin _ -> "Coin"
  | Slow_enemies -> "Slow_enemies"
  | Double_coins -> "Double_coins"
  | Double_jump -> "Double_jump"

let value powerup =
  match powerup.species with
  | Coin v -> v
  | _ -> failwith "Powerup.value: invalid species"

let to_string powerup =
  "pos: "
  ^ Point.to_string powerup.pos
  ^ "; species: " ^ species powerup
  ^
  match powerup.species with
  | Coin v -> "; value: " ^ string_of_int v
  | _ -> ""

let string_rep t =
  if !(t.collected) then " "
  else
    match t.species with
    | Coin v -> string_of_int v
    | Slow_enemies -> "S"
    | Double_coins -> "C"
    | Double_jump -> "J"

let collect powerup =
  if not !(powerup.collected) then (
    powerup.collected := true;
    true)
  else false

let reset powerup = powerup.collected := false
