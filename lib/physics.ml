open Display

let jump_height = 4

(** [jump_diff] is how far upwards the player has traveled after jumping. Equal
    to [jump_height] if the player is not currently jumping. *)
let jump_diff = ref jump_height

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

let end_jump () = jump_diff := jump_height

let update_player (pos : Point.t ref) lvl input =
  (* [on_ground] is [true] if the player at [pos] in [lvl] has a block beneath
     them, otherwise [false]. *)
  let on_ground = Level.is_collision lvl (Point.translate !pos 0 1) in
  if !jump_diff < jump_height then (
    jump_diff := !jump_diff + 1;
    (* negative-y is the upwards direction *)
    move pos 0 (-1) lvl)
  else if on_ground then end_jump ()
  else move pos 0 1 lvl;
  match input with
  | Input.Jump ->
      if on_ground then (
        jump_diff := 1;
        move pos 0 (-1) lvl)
  | Input.Left -> move pos (-1) 0 lvl
  | Input.Right -> move pos 1 0 lvl
  | _ -> ()
