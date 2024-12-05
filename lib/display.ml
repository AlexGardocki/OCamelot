open ANSITerminal

let draw_level_string (storage : Level.t) (player : Player.t) window_width
    window_height =
  let level_string = ref "" in
  let player_pos = Player.pos player in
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
          let pos = Point.init x y in
          let within_enemy =
            Level.is_enemy storage pos
            && current_i > (size / 2) - 1
            && current_i <= (size / 2) + 1
            && current_j > (size / 2) - 1
            && current_j <= (size / 2) + 1
          in
          let char_to_add =
            if x = Point.x player_pos && y = Point.y player_pos then
              sprintf [ Foreground Green ] "P"
            else if Level.is_block storage pos then
              sprintf [ Foreground Red ] "#"
            else if within_enemy then
              let rep =
                Enemy.string_rep
                  (Level.enemy_at (Point.init x y) (Level.get_enemies storage))
              in
              sprintf [ Foreground Blue ] "%s" rep
            else sprintf [ Foreground Default ] " "
          in
          level_string := !level_string ^ char_to_add
        done
      done;
      level_string := !level_string ^ "\n"
    done
  done;
  !level_string

let level_editor_string (lvl : Level.t) (cam_pos : Point.t)
    (cursor_pos : Point.t) window_width window_height =
  let level_string = ref "" in
  (* [size] is the size of each block in characters. *)
  let size = 4 in
  let half_window_w = window_width / 2 in
  let half_window_h = window_height / 2 in
  let start_x = max 0 (Point.x cam_pos - half_window_w) in
  let end_x = min (Level.width lvl - 1) (Point.x cam_pos + half_window_w - 1) in
  let start_y = max 0 (Point.y cam_pos - half_window_h) in
  let end_y =
    min (Level.height lvl - 1) (Point.y cam_pos + half_window_h - 1)
  in
  for y = start_y to end_y do
    for current_i = 1 to size do
      for x = start_x to end_x do
        for current_j = 1 to size do
          let pos = Point.init x y in
          let within_enemy =
            Level.is_enemy lvl pos
            && current_i > (size / 2) - 1
            && current_i <= (size / 2) + 1
            && current_j > (size / 2) - 1
            && current_j <= (size / 2) + 1
          in
          let char_to_add =
            if
              x = Point.x cam_pos + Point.x cursor_pos - half_window_w
              && y = Point.y cam_pos + Point.y cursor_pos - half_window_h
              && current_i <= 3 && current_i >= 2 && current_j <= 3
              && current_j >= 2
            then sprintf [ Foreground Default ] "."
            else if Level.is_block lvl pos then sprintf [ Foreground Red ] "#"
            else if within_enemy then
              let rep =
                Enemy.string_rep
                  (Level.enemy_at (Point.init x y) (Level.get_enemies lvl))
              in
              sprintf [ Foreground Blue ] "%s" rep
            else sprintf [ Foreground Default ] " "
          in
          level_string := !level_string ^ char_to_add
        done
      done;
      level_string := !level_string ^ "\n"
    done
  done;
  !level_string

let draw_level storage (player : Player.t) window_width window_height =
  erase Screen;
  print_string [] (draw_level_string storage player window_width window_height);
  print_newline ();
  Printf.printf "%d\n" (Player.lives player);

  flush stdout

let draw_level_editor (lvl : Level.t) (cam_pos : Point.t) (cursor_pos : Point.t)
    window_width window_height =
  erase Screen;
  print_string []
    (level_editor_string
       (lvl : Level.t)
       (cam_pos : Point.t)
       (cursor_pos : Point.t)
       window_width window_height);
  print_newline ();
  print_endline ("Cam:" ^ Point.to_string cam_pos);
  print_endline ("Cursor:" ^ Point.to_string cursor_pos);

  flush stdout
