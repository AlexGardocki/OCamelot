open ANSITerminal

(** [within_interior i j size] is [true] if the internal pixel [(i, j)] is in
    the interior of a block if each block is [size] characters across.
    Otherwise, it is [false]. *)
let within_interior i j size =
  j > size / 4
  && j <= size - (size / 4)
  && i > size / 4
  && i <= size - (size / 4)

(** [within_cam_pointer i j size] is [true] if the internal pixel [(i, j)] is at
    the center of the block if each block is [size] characters across.
    Otherwise, it is [false]. *)
let within_center i j size =
  j >= (size + 1) / 2
  && j <= (size / 2) + 1
  && i >= (size + 1) / 2
  && i <= (size / 2) + 1

(** [gen_rep_str n str] is a helper method that returns a string with [n]
    repeats of string [str]. *)
let rec gen_rep_string n str =
  if n = 0 then "" else str ^ gen_rep_string (n - 1) str

(** [level_char level player_pos cam_pos cursor_pos x y i j size editor_mode] is
    the character that should be drawn at position [(x, y)] in [level] with the
    player at [player_pos], the camera at [cam_pos], and the cursor at
    [cursor_pos]. [(i, j)] is the coordinate of the character within the block.
    [size] is how many characters each block is across. The camera indicator and
    cursor are not drawn if [editor_mode] is [false]. *)
let level_char level player_pos cam_pos cursor_pos x y i j size editor_mode =
  let pos = Point.init x y in
  let within_enemy = Level.is_enemy level pos && within_interior i j size in
  let within_powerup = Level.is_powerup level pos && within_center i j size in
  let within_cam = pos = cam_pos && within_center i j size in
  let at_cursor =
    pos = cursor_pos && (j = 1 || j = size) && (i = 1 || i = size)
  in

  if x = Level.width level && y < Level.height level && y >= 0 then
    sprintf [ cyan ] "/"
  else if
    ((x = -1 && i = size) || (x = Level.width level + 1 && i = 1))
    && y <= Level.height level
    && y >= -1
  then sprintf [ blue ] "|"
  else if
    ((y = -1 && j = size) || (y = Level.height level && j = 1))
    && x <= Level.width level
    && x >= -1
  then sprintf [ blue ] "-"
  else if at_cursor && editor_mode then sprintf [ Foreground Default ] "."
  else if within_cam && editor_mode then sprintf [ green ] "+"
  else if pos = player_pos then sprintf [ Foreground Green ] "P"
  else if Level.is_block level pos then sprintf [ Foreground Red ] "#"
  else if within_enemy then
    let rep = Enemy.string_rep (Level.enemy_at pos level) in
    sprintf [ Foreground Blue ] "%s" rep
  else if within_powerup then
    let rep = Powerup.string_rep (Level.powerup_at pos level) in
    sprintf [ yellow ] "%s" rep
  else sprintf [ Foreground Default ] " "

(** [display_string level player_pos cam_pos cursor_pos size window_width
    window_height editor_mode]
    is a string representation centered around [cam_pos] of the level [level]
    containing a player at [player]. If [editor_mode] is true, it also shows the
    camera indicator at [cam_pos] and the cursor at [cursor_pos]. [size] is how
    many characters each block is across, and [(window_width, window_height)] is
    the dimensions of the display area on the terminal, measured in blocks. *)
let display_string level player_pos cam_pos cursor_pos size window_width
    window_height editor_mode =
  let level_string = ref "" in
  (* [start_x] is the left-most displayed x-coordinate *)
  let start_x = Point.x cam_pos - (window_width / 2) in
  (* [end_x] is the right-most displayed x-coordinate *)
  let end_x = Point.x cam_pos + window_width - (window_width / 2) - 1 in
  (* [start_y] is the top-most displayed y-coordinate *)
  let start_y = Point.y cam_pos - (window_height / 2) in
  (* [end_x] is the bottom-most displayed y-coordinate *)
  let end_y = Point.y cam_pos + window_height - (window_height / 2) - 1 in
  for y = start_y to end_y do
    for j = 1 to size do
      for x = start_x to end_x do
        for i = 1 to size do
          level_string :=
            !level_string
            ^ level_char level player_pos cam_pos cursor_pos x y i j size
                editor_mode
        done
      done;
      level_string := !level_string ^ "\n"
    done
  done;
  !level_string

let level_editor_string (lvl : Level.t) (cam_pos : Point.t)
    (cursor_pos : Point.t) size window_width window_height =
  let window_width = window_width / size in
  let window_height = window_height / size in
  display_string lvl (Point.init 1 1) cam_pos cursor_pos size window_width
    window_height true

let draw_level_string level player size window_width window_height =
  let window_width = window_width / size in
  let window_height = window_height / size in
  let player_pos = Player.pos player in
  let cam_pos =
    Point.bound player_pos
      ( window_width / 2,
        Level.width level + 4 - (window_width - (window_width / 2)) )
      ( window_height / 2,
        Level.height level - (window_height - (window_height / 2)) )
  in
  display_string level player_pos cam_pos (Point.init (-1) (-1)) size
    window_width window_height false

let draw_level level player size window_width window_height =
  erase Screen;
  print_string []
    (draw_level_string level player size window_width window_height);
  Printf.printf "%s\n%s\n"
    (sprintf [ Foreground Yellow ] "Lives: %s"
       (gen_rep_string (Player.lives player) "* "))
    (sprintf [ Foreground Yellow ] "Coins: %s"
       (string_of_int (Player.coins player)));
  print_newline ();

  flush stdout

let draw_level_editor (lvl : Level.t) (cam_pos : Point.t) (cursor_pos : Point.t)
    size window_width window_height =
  erase Screen;
  print_string []
    (level_editor_string lvl cam_pos cursor_pos size window_width window_height);
  flush stdout
