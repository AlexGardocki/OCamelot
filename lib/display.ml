open ANSITerminal

(**[draw_level_string storage player_pos grid_width grid_height] generates a
   string representation of game level centered on the players position. 'P'
   represents the player, '#' represents collision objects, and '.' represents
   empty spaces. Function displays the viewable aread defined by the level's
   window size, ([storage.w], [storage.h]) and the grid dimensions
   ([grid_width], [grid_height]) *)
let draw_level_string (storage : Level.t) (player_pos : Point.t) grid_width
    grid_height =
  let level_string = ref "" in
  let size = 3 in
  (* Size of player *)
  let window_width = storage.w in
  let window_height = storage.h in
  let half_window_w = window_width / 2 in
  let half_window_h = window_height / 2 in
  let start_x = max 0 (player_pos.x - half_window_w) in
  let end_x = min (grid_width - 1) (player_pos.x + half_window_w) in
  let start_y = max 0 (player_pos.y - half_window_h) in
  let end_y = min (grid_height - 1) (player_pos.y + half_window_h) in
  for y = start_y to end_y do
    for current_i = 1 to size do
      (* 3 is the height *)
      for x = start_x to end_x do
        if x = player_pos.x && y = player_pos.y then
          for current_j = 1 to size do
            level_string := !level_string ^ sprintf [ Foreground Green ] "P"
          done
        else if Level.is_collision storage { x; y } then
          for current_j = 1 to size do
            level_string := !level_string ^ sprintf [ Foreground Red ] "#"
          done
        else
          for current_j = 1 to size do
            level_string := !level_string ^ sprintf [ Foreground Default ] "."
          done
      done;
      level_string := !level_string ^ "\n"
    done
  done;
  !level_string

let draw_level storage (player_pos : Point.t) grid_width grid_height =
  erase Screen;
  print_string [] (draw_level_string storage player_pos grid_width grid_height);
  flush stdout
