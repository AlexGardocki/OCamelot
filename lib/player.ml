type t = {
  pos : Point.t ref;
  coins : int ref;
  lives : int ref;
  jump_diff : int ref;
}
(** AF: TODO *)

(** RI: TODO *)

let jump_height = 4

let init pos lives =
  {
    pos = ref pos;
    coins = ref 0;
    lives = ref lives;
    jump_diff = ref jump_height;
  }

let coins player = !(player.coins)
let lives player = !(player.lives)
let pos player = !(player.pos)
let set_pos player pos = player.pos := pos
let decrement_lives player = player.lives := !(player.lives) - 1

let set_lives player lives = player.lives := lives
let jump_diff player = !(player.jump_diff)
let set_jump_diff player v = player.jump_diff := v
let jump_height _ = jump_height
let end_jump player = player.jump_diff := jump_height player
