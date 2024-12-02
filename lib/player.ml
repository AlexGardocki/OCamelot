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
let jump_diff player = !(player.jump_diff)

(** [move pos dx dy lvl] changes the position of the player at [pos] in [lvl] by
    [dx] in the x direction and [dy] in the y direction if the new position is
    open. *)
let move (pos : Point.t ref) dx dy lvl =
  let new_pos =
    Point.bound
      (Point.translate !pos dx dy)
      (0, Level.width lvl - 1)
      (0, Level.height lvl - 1)
  in
  if not (Level.is_collision lvl new_pos) then pos := new_pos

let jump_height _ = jump_height
let end_jump player = player.jump_diff := jump_height player

let update_player player lvl input =
  (* [on_ground] is [true] if the player at [pos] in [lvl] has a block beneath
     them, otherwise [false]. *)
  let on_ground = Level.is_collision lvl (Point.translate (pos player) 0 1) in
  if !(player.jump_diff) < jump_height player then (
    player.jump_diff := !(player.jump_diff) + 1;
    (* negative-y is the upwards direction *)
    move player.pos 0 (-1) lvl)
  else if on_ground then end_jump player
  else move player.pos 0 1 lvl;
  match input with
  | Input.Jump ->
      if on_ground then (
        player.jump_diff := 1;
        move player.pos 0 (-1) lvl)
  | Input.Left -> move player.pos (-1) 0 lvl
  | Input.Right -> move player.pos 1 0 lvl
  | _ -> ()
