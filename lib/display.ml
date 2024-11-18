open Level
open ANSITerminal

let draw_level storage (player_pos : Point.t) grid_width grid_height =
  erase Screen;
  let window_width = 20 in
  let window_height = 20 in
  let half_window_w = window_width / 2 in
  let half_window_h = window_height / 2 in
  let start_x = max 0 (player_pos.x - half_window_w) in
  let end_x = min (grid_width - 1) (player_pos.x + half_window_w) in
  let start_y = max 0 (player_pos.y - half_window_h) in
  let end_y = min (grid_height - 1) (player_pos.y + half_window_h) in
  for y = start_y to end_y do
    for x = start_x to end_x do
      if x = player_pos.x && y = player_pos.y then
        print_string [ Foreground Green ] "P"
      else if Level.is_collision storage { x; y } then
        print_string [ Foreground Red ] "#"
      else print_string [ Foreground Default ] "."
    done;
    print_newline ()
  done;
  flush stdout
