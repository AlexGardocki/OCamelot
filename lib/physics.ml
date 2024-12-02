open Display

let jump_height = 4

(** [jump_diff] is how far upwards the player has traveled after jumping. Equal
    to [jump_height] if the player is not currently jumping. *)
let jump_diff = ref jump_height

(** [move pos dx dy lvl] changes the position of the player at [pos] in [lvl] by
    [dx] in the x direction and [dy] in the y direction if the new position is
    open. *)
let move (pos : Point.t ref) dx dy lvl =
  match !pos with
  | { x; y } ->
      if not (Level.is_collision lvl { x = x + dx; y = y + dy }) then
        pos :=
          {
            x = x + dx |> max 0 |> min (Level.width lvl - 1);
            y = y + dy |> max 0 |> min (Level.height lvl - 1);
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

let update_enemies lvl =
  let is_collision = Level.is_collision lvl in
  let level_width = Level.width lvl in
  let enemies = Level.get_enemies lvl in
  List.iter (fun enemy -> Enemy.update enemy level_width is_collision) enemies
