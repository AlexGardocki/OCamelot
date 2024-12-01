open ANSITerminal

(** [draw_level_string storage player_pos window_width window_height] generates
    a string representation of game level centered on the players position. 'P'
    represents the player, '#' represents collision objects, and '.' represents
    empty spaces. Function displays the viewable area defined by the level's
    size and the viewable window ([window_width], [window_height]). *)
let draw_level_string (storage : Level.t) (player_pos : Point.t) window_width
    window_height =
  let level_string = ref "" in
  (* [size] is the size of each block in characters. *)
  let size = 4 in
  let half_window_w = window_width / 2 in
  let half_window_h = window_height / 2 in
  let start_x = max 0 (Point.x player_pos - half_window_w) in
  let end_x =
    min (Level.width storage - 1) (Point.x player_pos + half_window_w - 1)
  in
  let start_y = max 0 (Point.y player_pos - half_window_h) in
  let end_y =
    min (Level.height storage - 1) (Point.y player_pos + half_window_h - 1)
  in
  for y = start_y to end_y do
    for current_i = 1 to size do
      for x = start_x to end_x do
        for current_j = 1 to size do
          if x = Point.x player_pos && y = Point.y player_pos then
            level_string := !level_string ^ sprintf [ Foreground Green ] "P"
          else if Level.is_collision storage (Point.of_pair (x, y)) then
            level_string := !level_string ^ sprintf [ Foreground Red ] "#"
          else
            level_string := !level_string ^ sprintf [ Foreground Default ] "."
        done
      done;
      level_string := !level_string ^ "\n"
    done
  done;
  !level_string

let draw_level storage (player_pos : Point.t) window_width window_height =
  erase Screen;
  print_string []
    (draw_level_string storage player_pos window_width window_height);
  flush stdout
