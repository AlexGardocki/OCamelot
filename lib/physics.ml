open Display

(** [jump_height] is the maximum height the player can jump. *)
let jump_height = 4

(** [jump_diff] is how far upwards the player has traveled after jumping. Equal
    to [jump_height] if the player is not currently jumping. *)
let jump_diff = ref jump_height

(* TODO: Change hard-coded bounds *)

(** [max_x] is the largest allowed x-coordinate. *)
let max_x = 40

(** [max_y] is the largest allowed y-coordinate. *)
let max_y = 10

(** [move pos dx dy lvl] changes the position of the player at [pos] in [lvl] by
    [dx] in the x direction and [dy] in the y direction if the new position is
    open. *)
let move (pos : Point.t ref) dx dy lvl =
  match !pos with
  | { x; y } ->
      if not (Level.is_collision lvl { x = x + dx; y = y + dy }) then
        pos :=
          {
            x = x + dx |> max 0 |> min (max_x - 1);
            y = y + dy |> max 0 |> min (max_y - 1);
          }

let end_jump () = jump_diff := jump_height

let update_player (pos : Point.t ref) lvl input =
  match !pos with
  | { x; y } -> (
      (* [on_ground] is [true] if the player at [pos] in [lvl] has a block
         beneath them, otherwise [false]. *)
      let on_ground = Level.is_collision lvl { x; y = y + 1 } in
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
      | _ -> ())
