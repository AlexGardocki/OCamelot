type t = {
  pos : Point.t ref;
  coins : int ref;
  lives : int ref;
  jump_diff : int ref;
  mutable is_invulnerable: bool;
  mutable vulnerability_timer: int;
}
(** AF: The record [{pos = p; coins = ref c; lives = ref x; jump_diff = ref j}]
    represents a player at position [p] which has collected [c] coins and
    currently has [x] lives. If [j] is [jump_height], then the player is not
    currently jumping. Otherwise, [j] is the vertical distance upwards that the
    player has traveled during the player's current jump. *)

(** RI: Both the x-coordinate and y-coordinate of [p] must be non-negative. [c],
    [x], and [j] must also be non-negative. *)

let jump_height = 4

let init pos lives =
  {
    pos = ref pos;
    coins = ref 0;
    lives = ref lives;
    jump_diff = ref jump_height;
    is_invulnerable = false;
    vulnerability_timer = 10;

  }

let coins player = !(player.coins)
let lives player = !(player.lives)
let pos player = !(player.pos)
let vulnerability player = (player.is_invulnerable)
let change_vulnerability player = player.is_invulnerable <- not player.is_invulnerable
let player_vulnerability_time player = player.vulnerability_timer
let decrement_timer player = player.vulnerability_timer <- player.vulnerability_timer - 1
let reset_timer player = player.vulnerability_timer <- player.vulnerability_timer + 10
let set_pos player pos = player.pos := pos
let decrement_lives player = player.lives := !(player.lives) - 1
let set_lives player lives = player.lives := lives
let jump_diff player = !(player.jump_diff)
let set_jump_diff player v = player.jump_diff := v
let jump_height _ = jump_height
let is_jumping player = !(player.jump_diff) < jump_height player

let jump player =
  if is_jumping player then player.jump_diff := !(player.jump_diff) + 1
  else (* Start jump if [player] is not jumping yet *)
    player.jump_diff := 1

let end_jump player = player.jump_diff := jump_height player
