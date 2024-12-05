open Lwt.Syntax
open Cs3110Project

(** [cur_lvl] is the level that is currently loaded. *)
let cur_lvl = ref (Level.init "data/test.csv")

(** [editor_lvl] is the level modified by the level editor. *)
let editor_lvl = ref (Level.empty ~w:30 ~h:20 ())

(** [player] is the current player. *)
let player = Player.init (Point.init 1 1) 10

(** [window_width] is the width of the displayed window. *)
let window_width = 20

(** [window_height] is the height of the displayed window. *)
let window_height = 12

(* ===== I/O ===== *)
(* Adapted from
   https://stackoverflow.com/questions/13410159/how-to-read-one-character-at-a-time-from-user-input-at-each-keystroke-without/13410456#13410456,
   lines 1-8, accessed 11/18/2024 *)

(** [original_termio] is the original settings for terminal I/O *)
let original_termio = Unix.tcgetattr Unix.stdin

(* Change I/O settings to get individual keystrokes *)
let () =
  let new_termio =
    { original_termio with Unix.c_icanon = false; c_echo = false }
  in
  Unix.tcsetattr Unix.stdin Unix.TCSANOW new_termio

(* Resize terminal *)
let () = ANSITerminal.resize (window_width * 4) (window_height * 4)

(** [restore_terminal ()] restores terminal settings to their original settings *)
let restore_terminal () = Unix.tcsetattr Unix.stdin Unix.TCSANOW original_termio
(* ===== END OF I/O ===== *)

(** [frames] is how many frames have been displayed this second. It loops back
    to 0 after each second. *)
let frames = ref 0

(** [fps] is the number of frames per second. *)
let fps = 20

(** [frame_time] is the number of seconds between each frame. *)
let frame_time = 1. /. float_of_int fps

(** [quit ()] quits the game and resets the terminal settings. *)
let quit () =
  ANSITerminal.(erase Screen);
  restore_terminal ();
  exit 0

(* ===== MENU HELPERS ===== *)

(** [spaces num] prints [num] spaces. *)
let spaces num =
  for x = 0 to num - 1 do
    print_char ' '
  done

(** [new_lines num] prints [num] new lines. *)
let new_lines num =
  for x = 0 to num - 1 do
    print_newline ()
  done

(** [print_button selected text] prints [text] and highlights it if [selected]
    is [true]. *)
let print_button selected text =
  let open ANSITerminal in
  if selected then
    printf [ Blink; on_white; black ] "> %s"
      (sprintf [ Reset; Bold; on_white; black ] "%s " text)
  else printf [ Reset; Bold ] "  %s " text

(** [nav_msg] is instructions on how to navigate the menus. *)
let nav_msg = "Use `WASD` to navigate the menu. Press `Enter` to select."

(** [print_back] prints the back button. If [selected] is [true], the button
    will be highlighted. *)
let print_back selected =
  let open ANSITerminal in
  if selected then
    printf [ Blink; black; on_white ] "> %s"
      (sprintf [ Reset; Bold; on_white; black ] "Back ")
  else printf [ Hidden ] "  %s" (sprintf [ Reset; Bold; white ] "Back ");
  print_newline ()

(* Adapted from https://ocaml.org/docs/file-manipulation, lines 12-26, accessed
   11/30/2024 *)

(** [get_file path] is all the text in the file located at [path]. *)
let get_file path =
  let input = open_in path in
  let rec print_file_aux () =
    try
      let x = input_line input in
      "\n" ^ x ^ print_file_aux ()
    with
    | End_of_file ->
        close_in_noerr input;
        ""
    | _ ->
        close_in_noerr input;
        "Error reading from file " ^ path
  in
  print_file_aux ()

(* ===== END OF MENU HELPERS ===== *)

(* ===== MAIN MENU ===== *)

(** [menu_items] is the list of labels for the menu items. *)
let menu_items = [ "Start"; "Levels"; "Settings"; "Info"; "Credits"; "Quit" ]

(** [title] is the stylized title of the game displayed in the main menu. Each
    element is a new line. *)
let title =
  [
    "####  ####  ####  ##  ##  ####  #     ####  #####";
    "#  #  #     #  #  # ## #  #     #     #  #    #  ";
    "#  #  #     ####  # ## #  ####  #     #  #    #  ";
    "#  #  #     #  #  #    #  #     #     #  #    #  ";
    "####  ####  #  #  #    #  ####  ####  ####    #  ";
  ]

(** [print_menu cursor] prints the menu screen with item number [cursor]
    selected. *)
let print_menu cursor =
  let open ANSITerminal in
  erase Screen;
  print_newline ();
  List.iter
    (fun line ->
      spaces ((window_width * 2) - 24);
      printf [ Reset; green; on_blue ] "%s" line;
      print_newline ())
    title;
  new_lines 2;
  List.iteri
    (fun num text ->
      spaces ((window_width * 2) - 7);
      print_button (cursor = num) text;
      new_lines 2)
    menu_items;
  new_lines ((window_height * 2) - 16);
  spaces ((window_width * 2) - 29);
  print_string [ Reset; white ] nav_msg;
  print_newline ();
  flush stdout

(* ===== END OF MAIN MENU ===== *)

(* ===== SETTINGS ===== *)

(** [settings_csv] is a csv describing all game settings. The first row is the
    names of all settings. The second row contains the default for each setting.
    The third row contains descriptions for each setting. *)
let settings_csv = Csv.load "data/menu/settings.csv"

(** [setting_names] is a list of the names of each setting. *)
let setting_names = List.tl (List.hd settings_csv)

(** [setting_defaults] is a list of the default options for each setting. *)
let setting_defaults = List.tl (List.nth settings_csv 1)

(** [setting_descriptions] is a list of the descriptions for each setting. *)
let setting_descriptions = List.tl (List.nth settings_csv 2)

(** [cur_settings] is a list of the setting options selected by the user. *)
let cur_settings = Array.make (List.length setting_names) false

(** [reset_settings ()] resets the current settings to their defaults. *)
let reset_settings () =
  let rec reset_settings_aux num = function
    | h :: t ->
        cur_settings.(num) <-
          (match h with
          | "ON" -> true
          | "OFF" -> false
          | _ -> false);
        reset_settings_aux (num + 1) t
    | [] -> ()
  in
  reset_settings_aux 0 setting_defaults

let () = reset_settings ()

(** [settings_button indicator selected cursor text] is a formatted string
    representing a button labeled [text]. [indicator] is whether the text should
    be brightened because the indicator is on that line. [selected] is whether
    this button should be underlined as the currently selected option. [cursor]
    is whether the button should be highlighted since the cursor is on it. *)
let settings_button indicator selected cursor text =
  let open ANSITerminal in
  if cursor && indicator then
    (* Highlight item where cursor is *)
    sprintf
      [ Bold; on_white; (if selected then magenta else black) ]
      " %s " text
  else
    sprintf [] " %s "
      (if selected then sprintf [ Bold; Underlined; magenta ] "%s" text
       else
         sprintf
           [ Bold; (if indicator then Foreground Default else white) ]
           "%s" text)

(** [print_settings_item cursor_x cursor_y num text] prints [text] as item
    number [num], and indicates if [cursor_y] is equal to [num]. It highlights
    the option corresponding to [cursor_x]. *)
let print_settings_item cursor_x cursor_y num text =
  let open ANSITerminal in
  (* Use brighter color if selected *)
  let color = if num = cursor_y then Foreground Default else white in
  (* Print indicator arrow if selected *)
  let indicator =
    if num = cursor_y then sprintf [ Blink; Bold; color ] "> " else "  "
  in
  printf [ Bold; color ] "%s%s %s\n\n" indicator
    (sprintf [ Bold; color ] "%s" text)
    (* (if num = cursor_y then *)
    (sprintf [] "<%s|%s>"
       (settings_button (num = cursor_y) cur_settings.(num) (cursor_x = 0) "ON")
       (settings_button (num = cursor_y)
          (not cur_settings.(num))
          (cursor_x = 1) "OFF"))

(** [print_settings cursor] prints the settings screen with item number [cursor]
    selected. *)
let print_settings cursor_x cursor_y =
  let open ANSITerminal in
  erase Screen;
  print_string [ Reset; Bold; blue; on_white ] "   SETTINGS   ";
  new_lines 2;
  print_string [ Reset; white ] nav_msg;
  new_lines 2;
  List.iteri (print_settings_item cursor_x cursor_y) setting_names;
  new_lines ((window_height * 4) - 13 - (3 * List.length setting_names));
  print_button (cursor_y = List.length setting_names) "Reset Defaults";
  new_lines 3;
  if cursor_y < List.length setting_descriptions then
    printf [ Reset; Bold; white ] "Description: %s"
      (sprintf [ Reset; white ] "%s" (List.nth setting_descriptions cursor_y))
  else if cursor_y = List.length setting_descriptions then
    printf [ Reset; Bold; white ] "Description: %s"
      (sprintf [ Reset; white ] "Resets all settings to their defaults");
  new_lines 4;
  print_back (cursor_y = List.length setting_names + 1);
  flush stdout
(* ===== END OF SETTINGS ===== *)

(* ===== GAME OVER SCREEN ===== *)

(** [game_over_msg] is the stylized title used on the game over screen. Each
    element is a new line. *)
let game_over_msg =
  [
    "####  ####  #   #  #####    #### #       # #####  ####   ";
    "#     #  #  ## ##  #        #  #  #     #  #      #   #  ";
    "# ##  ####  # # #  #####    #  #   #   #   #####  ####   ";
    "#  #  #  #  # # #  #        #  #    # #    #      # #    ";
    "####  #  #  # # #  #####    ####     #     #####  #  #   ";
  ]

(** [print_game_over] prints the game over screen. *)
let print_game_over () =
  let open ANSITerminal in
  erase Screen;
  print_endline "";
  List.iter
    (fun line ->
      spaces ((window_width * 2) - 24);
      printf [ Reset; green; on_blue ] "%s" line;
      print_newline ())
    game_over_msg;
  spaces ((window_width * 2) - 29);
  Unix.sleep 2;
  flush stdout;
  raise (Failure "Game Over")
(* ===== END OF GAME OVER SCREEN ===== *)

(* ===== LEVELS SCREEN ===== *)

(** [levels_screen_cols] is the number of columns of levels to display on the
    levels screen. *)
let levels_screen_cols = 3

(** [level_screen_rows] is the number of rows of levels to display on the levels
    screen. *)
let levels_screen_rows = 2

(** [print_levels_screen cursor_x cursor_y] prints the levels screen with the
    item at [cursor_x] and [cursor_y] highlighted.*)
let print_levels_screen cursor_x cursor_y =
  let open ANSITerminal in
  erase Screen;
  spaces ((2 * window_width) - 6);
  print_string [ Reset; Bold; blue; on_white ] "   LEVELS   ";
  new_lines 4;
  let x_spacing =
    ((4 * window_width) - (levels_screen_cols * 10)) / (levels_screen_cols + 1)
  in
  for y = 0 to levels_screen_rows - 1 do
    spaces x_spacing;
    for x = 0 to levels_screen_cols - 1 do
      let selected = cursor_x = x && cursor_y = y in
      print_button selected
        (Printf.sprintf "Level %i" ((y * levels_screen_cols) + x + 1));
      spaces x_spacing
    done;
    new_lines 5
  done;
  spaces ((2 * window_width) - 8);
  print_button (cursor_y = levels_screen_rows) "Level Editor";
  new_lines 12;
  print_back (cursor_y = levels_screen_rows + 1)

(* ===== END OF LEVELS SCREEN ===== *)

(* ===== NARRATOR ===== *)

(* ===== END OF NARRATOR ===== *)

(** [info] displays basic information about the game and how to play. *)
let rec info () =
  let open ANSITerminal in
  erase Screen;
  print_string [ Reset; Bold; blue; on_white ] "   INFO   ";
  new_lines 1;
  print_endline (get_file "data/menu/info.txt");
  new_lines 2;
  new_lines ((window_height * 4) - 11);
  print_back true;
  flush stdout;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' | 'b' | 'B' -> menu 3
  | 'q' | 'Q' -> quit ()
  | _ -> info ()

(** [credits ()] displays the credits screen. *)
and credits () =
  let open ANSITerminal in
  erase Screen;
  print_string [ Reset; Bold; blue; on_white ] "   CREDITS   ";
  new_lines 1;
  print_endline (get_file "data/menu/credits.txt");
  new_lines 2;
  new_lines ((window_height * 4) - 19);
  print_back true;
  flush stdout;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' | 'b' -> menu 4
  | 'q' | 'Q' -> quit ()
  | _ -> credits ()

(** [settings cursor_x cursor_y] displays the settings with the cursor pointing
    towards item number [cursor_y] and the button corresponding to [cursor_x]
    highlighted. *)
and settings cursor_x cursor_y =
  print_settings cursor_x cursor_y;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' ->
      if cursor_y = 1 + List.length setting_names then
        (* Back button returns to menu *)
        menu 2
      else if cursor_y = List.length setting_names then (
        (* Reset buttons resets settings to defaults *)
        reset_settings ();
        settings cursor_x cursor_y)
      else (
        (match cursor_x with
        | 0 -> cur_settings.(cursor_y) <- true
        | 1 -> cur_settings.(cursor_y) <- false
        | _ -> ());
        settings cursor_x cursor_y)
  | 'q' | 'Q' -> quit ()
  | 's' | 'S' | 'B' ->
      settings cursor_x (min (cursor_y + 1) (List.length setting_names + 1))
  | 'w' | 'W' | 'A' -> settings cursor_x (max 0 (cursor_y - 1))
  | 'a' | 'D' -> settings (max 0 (cursor_x - 1)) cursor_y
  | 'd' | 'C' -> settings (min 1 (cursor_x + 1)) cursor_y
  | 'b' -> menu 2
  | _ -> settings cursor_x cursor_y

(** [level_screen cursor_x cursor_y] displays the level screen with the cursor
    pointing towards the item at [cursor_x] and [cursor_y]. *)
and levels_screen cursor_x cursor_y =
  print_levels_screen cursor_x cursor_y;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' ->
      if cursor_y = levels_screen_rows + 1 then
        (* Back button returns to menu *)
        menu 1
      else if cursor_y = levels_screen_rows then
        (* Level editor *)
        level_editor (window_width / 2) (window_height / 2) (window_width / 2)
          (window_height / 2)
      else
        let level_num = 1 + cursor_x + (cursor_y * levels_screen_cols) in
        (* Only level 1 is currently implemented *)
        if level_num = 1 then (
          cur_lvl :=
            Level.init (Printf.sprintf "data/levels/level%i.csv" level_num);
          Player.set_pos player (Point.init 1 1));
        game_loop ()
  | 'q' | 'Q' -> quit ()
  | 's' | 'S' | 'B' ->
      levels_screen cursor_x (min (cursor_y + 1) (levels_screen_rows + 1))
  | 'w' | 'W' | 'A' -> levels_screen cursor_x (max 0 (cursor_y - 1))
  | 'a' | 'D' -> levels_screen (max 0 (cursor_x - 1)) cursor_y
  | 'd' | 'C' ->
      levels_screen (min (cursor_x + 1) (levels_screen_cols - 1)) cursor_y
  | 'b' -> menu 1
  | _ -> levels_screen cursor_x cursor_y

(** [level_editor cursor_x cursor_y cam_x cam_y] displays the level editor with
    the cursor at [cursor_x] and [cursor_y] and the camera centered at [cam_x]
    and [cam_y] in the editor level. *)
and level_editor cursor_x cursor_y cam_x cam_y =
  let window_height = window_height - 2 in
  let level_pos =
    Point.init
      (cam_x + cursor_x - (window_width / 2))
      (cam_y + cursor_y - (window_height / 2))
  in
  Display.draw_level_editor !editor_lvl (Point.init cam_x cam_y)
    (Point.init cursor_x cursor_y)
    window_width window_height;
  print_back true;
  print_endline "Press `b` to go back. Press `c` to clear the level.";
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' ->
      if cursor_y = window_height + 1 then
        (* Back button returns to levels screen *)
        levels_screen 0 levels_screen_rows
      else (
        if Level.is_enemy !editor_lvl level_pos then
          (* TODO: Remove enemy *)
          editor_lvl := Level.add_block !editor_lvl (Block.init level_pos "")
        else
          (* TODO: Remove block *)
          editor_lvl := Level.add_enemy !editor_lvl (Enemy.init level_pos);
        level_editor cursor_x cursor_y cam_x cam_y)
  | 's' | 'S' | 'B' ->
      if cursor_y + 1 = window_height then
        level_editor cursor_x cursor_y cam_x
          (min (cam_y + 1) (Level.height !editor_lvl - (window_height / 2)))
      else level_editor cursor_x (cursor_y + 1) cam_x cam_y
  | 'w' | 'W' | 'A' ->
      if cursor_y - 1 = -1 then
        level_editor cursor_x cursor_y cam_x
          (max (cam_y - 1) (window_height / 2))
      else level_editor cursor_x (cursor_y - 1) cam_x cam_y
  | 'a' | 'D' ->
      if cursor_x - 1 = -1 then
        level_editor cursor_x cursor_y
          (max (cam_x - 1) (window_width / 2))
          cam_y
      else level_editor (cursor_x - 1) cursor_y cam_x cam_y
  | 'd' | 'C' ->
      if cursor_x + 1 = window_width then
        level_editor cursor_x cursor_y
          (min (cam_x + 1) (Level.width !editor_lvl - (window_width / 2)))
          cam_y
      else level_editor (cursor_x + 1) cursor_y cam_x cam_y
  | 'q' | 'Q' -> quit ()
  | 'b' -> levels_screen 0 levels_screen_rows
  | 'c' ->
      editor_lvl := Level.empty ~w:30 ~h:20 ();
      level_editor cursor_x cursor_y cam_x cam_y
  | _ -> level_editor cursor_x cursor_y cam_x cam_y

(** [narrator file] displays the text from [file] using a typewriter effect. *)
and narrator file =
  let open ANSITerminal in
  let text = get_file file in
  (* [narrator_aux sub] prints the first [chars] characters of [text], then
     prints the first [chars + 1], etc. until all of [text] has been printed. *)
  let rec narrator_aux chars =
    (* Adapted from https://discuss.ocaml.org/t/lwt-now-has-let-syntax/5651,
       lines 8-22, accessed 12/5/24 *)
    let pause =
      let* () =
        Lwt_unix.sleep (if text.[chars - 1] = '\n' then 0.7 else 0.02)
      in
      Lwt.return_none
    in
    let key_stroke =
      let* x = Lwt_io.(read_char stdin) in
      Lwt.return (Some x)
    in
    let* input = Lwt.pick [ pause; key_stroke ] in
    match input with
    | None -> (
        erase Screen;
        print_string [] (String.sub text 0 chars);
        new_lines 10;
        printf [ Blink; white ] "> %s"
          (sprintf [ Reset; white ] "Press any key to continue");
        new_lines 3;
        if String.length text > chars then narrator_aux (chars + 1)
        else
          let* x = Lwt_io.(read_char stdin) in
          match x with
          | 'q' | 'Q' -> quit ()
          | 'b' -> menu 0
          | _ -> Lwt.return_unit)
    | Some x -> (
        match x with
        | 'q' | 'Q' -> quit ()
        | 'b' -> menu 0
        | _ -> (
            if String.length text > chars then narrator_aux (String.length text)
            else
              let* x = Lwt_io.(read_char stdin) in
              match x with
              | 'q' | 'Q' -> quit ()
              | 'b' -> menu 0
              | _ -> Lwt.return_unit))
  in
  narrator_aux 1

(** [menu cursor] displays the main menu with the cursor pointing towards item
    number [cursor]. *)
and menu cursor =
  print_menu cursor;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' -> (
      match cursor with
      | 0 ->
          let* () = narrator "data/narrator/level1.txt" in
          game_loop ()
      | 1 -> levels_screen 0 0
      | 2 -> settings 0 0
      | 3 -> info ()
      | 4 -> credits ()
      | 5 -> quit ()
      | _ -> menu cursor)
  | 'q' | 'Q' -> quit ()
  | 's' | 'S' | 'B' -> menu ((cursor + 1) mod List.length menu_items)
  | 'w' | 'W' | 'A' ->
      menu (if cursor - 1 < 0 then List.length menu_items - 1 else cursor - 1)
  | _ -> menu cursor

(** [game_loop ()] steps forward the main game loop that occurs every frame. *)
and game_loop () =
  try
    (* Print game over screen if the player has reached 0 lives*)
    let curr_lives = Player.lives player in
    if curr_lives = -1 || curr_lives < -1 then print_game_over ();

    (* Adapted from https://discuss.ocaml.org/t/lwt-now-has-let-syntax/5651,
       lines 8-22, accessed 12/5/24 *)
    (* Waiting to draw next frame *)
    let frame_pause = Lwt_unix.sleep frame_time in
    (* Waiting for user input *)
    let input_pause =
      let* () = Lwt_unix.sleep frame_time in
      Lwt.return None
    in
    (* [key_stroke] is the user's input keystroke, if any *)
    let key_stroke =
      let* x = Lwt_io.(read_char stdin) in
      Lwt.return (Some x)
    in

    let* () = frame_pause in
    Display.draw_level !cur_lvl player window_width window_height;
    (* Print extras if developer mode is on *)
    if cur_settings.(0) then (
      Printf.printf "Player Position: %s\n"
        (Point.to_string (Player.pos player));
      print_endline ("Frame: " ^ string_of_int !frames));
    frames := (1 + !frames) mod fps;
    (* [input] is some character if there was input, otherwise [None]. *)
    let* input = Lwt.pick [ input_pause; key_stroke ] in
    match Input.parse_input input with
    | Quit -> quit ()
    | Back -> menu 0
    | x ->
        Level.update_player player !cur_lvl x;
        Level.update_enemies !cur_lvl player;
        game_loop ()
  with Failure _ -> quit ()

(* Run program *)
let () =
  Random.self_init ();
  try Lwt_main.run (menu 0) with
  | End_of_file -> restore_terminal ()
  | e -> restore_terminal ()
