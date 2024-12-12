open ANSITerminal

(**[gen_rep_str n str] is a helper method that returns a string with [n] repeats
   of string [str]*)
let rec gen_rep_string n str =
  if n = 0 then "" else str ^ gen_rep_string (n - 1) str

let draw_level_string (level : Level.t) (player : Player.t) window_width
    window_height =
  let level_string = ref "" in
  let player_pos = Player.pos player in
  (* [size] is the size of each block in characters. *)
  let size = 4 in
  let half_window_w = window_width / 2 in
  let half_window_h = window_height / 2 in
  let start_x = max 0 (Point.x player_pos - half_window_w) in
  let end_x =
    min (Level.width level + 4) (Point.x player_pos + half_window_w - 1)
  in
  let start_y = max 0 (Point.y player_pos - half_window_h) in
  let end_y =
    min (Level.height level - 1) (Point.y player_pos + half_window_h - 1)
  in
  for y = start_y to end_y do
    for current_i = 1 to size do
      for x = start_x to end_x do
        for current_j = 1 to size do
          let pos = Point.init x y in
          let within_enemy =
            Level.is_enemy level pos
            && current_i > (size / 2) - 1
            && current_i <= (size / 2) + 1
            && current_j > (size / 2) - 1
            && current_j <= (size / 2) + 1
          in
          let char_to_add =
            if x = Point.x player_pos && y = Point.y player_pos then
              sprintf [ Foreground Green ] "P"
            else if Level.is_block level pos then sprintf [ Foreground Red ] "#"
            else if within_enemy then
              let rep = Enemy.string_rep (Level.enemy_at pos level) in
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

(** [draw_editor_char lvl cam_pos cursor_pos x y i j size] is the character
    representing the object at [(x, y)] in [lvl] in the level editor screen.
    [(i, j)] is the coordinate of the character within the block. [size] is how
    many characters each block is across. [camp_pos] is the location the camera
    is centered around. [cursor_pos] is the position the cursor is pointing at. *)
let draw_editor_char lvl cam_pos cursor_pos x y i j size =
  let player_pos = Point.init 1 1 in
  let pos = Point.init x y in
  let within_enemy =
    Level.is_enemy lvl pos
    && i > size / 4
    && i <= size - (size / 4)
    && j > size / 4
    && j <= size - (size / 4)
  in
  if (x = -1 && j = size) || (x = Level.width lvl && j = 1) then
    sprintf [ blue ] "|"
  else if (y = -1 && i = size) || (y = Level.height lvl && i = 1) then
    sprintf [ blue ] "-"
  else if pos = cursor_pos && (i = 1 || i = size) && (j = 1 || j = size) then
    sprintf [ Foreground Default ] "."
  else if
    pos = cam_pos
    && i >= (size + 1) / 2
    && i <= (size / 2) + 1
    && j >= (size + 1) / 2
    && j <= (size / 2) + 1
  then sprintf [ green ] "+"
  else if Level.is_block lvl pos then sprintf [ Foreground Red ] "#"
  else if within_enemy then
    let rep = Enemy.string_rep (Level.enemy_at pos lvl) in
    sprintf [ Foreground Blue ] "%s" rep
  else if pos = player_pos then sprintf [ green ] "P"
  else sprintf [ Foreground Default ] " "

let level_editor_string (lvl : Level.t) (cam_pos : Point.t)
    (cursor_pos : Point.t) window_width window_height =
  let level_string = ref "" in
  (* [size] is the size of each block in characters. *)
  let size = 3 in
  let window_width = window_width / size in
  let window_height = window_height / size in
  (* [start_x] is the left-most displayed x-coordinate *)
  let start_x = Point.x cam_pos - (window_width / 2) in
  (* [end_x] is the right-most displayed x-coordinate *)
  let end_x = Point.x cam_pos + window_width - (window_width / 2) - 1 in
  (* [start_y] is the top-most displayed y-coordinate *)
  let start_y = Point.y cam_pos - (window_height / 2) in
  (* [end_x] is the bottom-most displayed y-coordinate *)
  let end_y = Point.y cam_pos + window_height - (window_height / 2) - 1 in
  for y = start_y to end_y do
    for i = 1 to size do
      for x = start_x to end_x do
        for j = 1 to size do
          level_string :=
            !level_string ^ draw_editor_char lvl cam_pos cursor_pos x y i j size
        done
      done;
      level_string := !level_string ^ "\n"
    done
  done;
  !level_string

let draw_level storage (player : Player.t) window_width window_height =
  erase Screen;

  print_string [] (draw_level_string storage player window_width window_height);
  print_endline
    (sprintf [ Foreground Yellow ] "Lives: %s"
       (gen_rep_string (Player.lives player) "* "));
  print_newline ();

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

  flush stdout
