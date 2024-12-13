type t = {
  mutable pos : Point.t;
  mutable coins : int;
  mutable lives : int;
  mutable jump_diff : int;
  mutable invul_timer : int;
}
(** AF: The record
    [{pos = p; coins = c; lives = x; jump_diff = j; invul_timer = i}] represents
    a player at position [p] which has collected [c] coins, has [x] lives, and
    has [i] frames of invulnerability left. If [i] is [0], the player is
    vulnerable (can die). If [j] is [jump_height], then the player is not
    currently jumping. Otherwise, [j] is the vertical distance upwards that the
    player has traveled during the player's current jump. *)

(** RI: Both the x-coordinate and y-coordinate of [p] must be non-negative. [c],
    [x], [i], and [j] must also be non-negative. [i] is less than or equal to
    [invulnerability_max]. [j] is less than or equal to [jump_height]. *)

let jump_height = 4
let invul_max = 10

let init pos lives =
  { pos; coins = 0; lives; jump_diff = jump_height; invul_timer = 0 }

let coins player = player.coins
let lives player = player.lives
let pos player = player.pos
let is_invulnerable player = not (player.invul_timer = 0)
let make_invulnerable player = player.invul_timer <- invul_max
let invul_time player = player.invul_timer

let dec_invul_time player =
  if player.invul_timer > 0 then player.invul_timer <- player.invul_timer - 1

let set_pos player pos = player.pos <- pos

let decrement_lives player =
  if player.lives > 0 then player.lives <- player.lives - 1

let increment_lives player = player.lives <- player.lives + 1
let set_lives player lives = player.lives <- lives
let jump_height _ = jump_height
let is_jumping player = player.jump_diff < jump_height player

let jump player =
  player.jump_diff <-
    (if is_jumping player then player.jump_diff + 1
     else (* Start jump if [player] is not jumping yet *)
       1)

let end_jump player = player.jump_diff <- jump_height player
let inc_coins player coins = player.coins <- player.coins + coins
let reset_coins player = player.coins <- 0
