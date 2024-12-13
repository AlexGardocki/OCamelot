open Lwt.Syntax
open Cs3110Project

(** [window_width] is the width of the terminal window. *)
let window_width = 80

(** [window_height] is the height of the terminal window. *)
let window_height = 35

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
let () = ANSITerminal.resize window_width window_height

(** [restore_terminal ()] restores terminal settings to their original settings *)
let restore_terminal () = Unix.tcsetattr Unix.stdin Unix.TCSANOW original_termio

(* Adapted from https://discuss.ocaml.org/t/lwt-now-has-let-syntax/5651, lines
   8-22, accessed 12/5/24 *)

(** [get_input delay] is a list of promises. The first waits for [delay] seconds
    before fulfilling with [None]. The second fulfills with the user's input
    keystroke, if any. This function should be paired with [Lwt.pick] in order
    to execute regularly timed background operations (like updating the game
    state) while waiting for player input. *)
let get_input delay =
  (* Waiting for user input *)
  let input_pause =
    let* () = Lwt_unix.sleep delay in
    Lwt.return_none
  in
  (* [key_stroke] is the user's input keystroke, if any *)
  let key_stroke =
    let* x = Lwt_io.(read_char stdin) in
    Lwt.return (Some x)
  in
  [ input_pause; key_stroke ]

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

(** [terminal_width ()] is the terminal's width. *)
let terminal_width () = fst (ANSITerminal.size ())

(** [terminal_height ()] is the terminal's height. *)
let terminal_height () = snd (ANSITerminal.size ())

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
      spaces ((terminal_width () / 2) - 24);
      printf [ Reset; green; on_blue ] "%s" line;
      print_newline ())
    title;
  new_lines 2;
  List.iteri
    (fun num text ->
      spaces ((terminal_width () / 2) - 7);
      print_button (cursor = num) text;
      new_lines 2)
    menu_items;
  new_lines ((terminal_height () / 2) - 16);
  spaces ((terminal_width () / 2) - 29);
  print_string [ Reset; white ] nav_msg;
  print_newline ();
  flush stdout

(* ===== END OF MAIN MENU ===== *)

(* ===== SETTINGS ===== *)

(** [settings_csv] is a csv describing all game settings. The first row is the
    names of all settings. The second row contains the default and bounds for
    each setting. For numerical settings, the format is "<default> <min> <max>".
    The third row contains descriptions for each setting. *)
let settings_csv = Csv.load "data/menu/settings.csv"

(** [setting_names] is a list of the names of each setting. *)
let setting_names = List.tl (List.hd settings_csv)

(** [setting_defaults] is a list of the default options for each setting. *)
let setting_defaults = List.tl (List.nth settings_csv 1)

(** [setting_descriptions] is a list of the descriptions for each setting. *)
let setting_descriptions = List.tl (List.nth settings_csv 2)

(** [make_setting default] is a setting with characteristics specified by
    [default]. If the default is not correctly defined, the setting is made as a
    switch that defaults to `off`. If the bounds of a numerical setting are not
    defined, the min is [1] and the max is [10]. *)
let make_setting default =
  try
    let num_params = String.split_on_char ' ' default in
    let len = List.length num_params in
    let default =
      if len >= 1 then int_of_string (List.hd num_params)
      else failwith "No default"
    in
    let min_val =
      if len >= 2 then
        match int_of_string_opt (List.nth num_params 1) with
        | Some x -> x
        | None -> 1
      else 1
    in
    let max_val =
      if len >= 3 then
        match int_of_string_opt (List.nth num_params 2) with
        | Some x -> x
        | None -> 10
      else 10
    in
    Settings.num default min_val max_val
  with Failure _ -> (
    match default with
    | "ON" -> Settings.switch true
    (* Default is switch set to `off` *)
    | "OFF" | _ -> Settings.switch false)

(** [cur_settings] is an array of the setting options selected by the user. It
    is initiated to match the defaults specified in [settings_csv]. *)
let cur_settings =
  let rec make_settings = function
    | h :: t -> make_setting h :: make_settings t
    | [] -> []
  in
  make_settings setting_defaults

(* Aliases for settings to make code more readable *)

(** [dev_mode] is a setting that indicates whether or not to display extra
    debuggin information like the player position, framecount, etc. when running
    the game loop. *)
let dev_mode = List.nth cur_settings 0

(** [default_lives] is a setting representing the number of lives the player
    should start off with. *)
let default_lives = List.nth cur_settings 1

(** [narrator_on] is a setting that indicates whether or not to display narrator
    text before levels. *)
let narrator_on = List.nth cur_settings 2

(** [block_size] is a setting describing how many characters across each block
    should be. *)
let block_size = List.nth cur_settings 3

(** [reset_settings ()] resets the current settings to their defaults. *)
let reset_settings () =
  let rec reset_settings_aux = function
    | h :: t ->
        Settings.reset h;
        reset_settings_aux t
    | [] -> ()
  in
  reset_settings_aux cur_settings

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
  (* [color] is a brighter color if the item is selected. *)
  let color = if num = cursor_y then Foreground Default else white in
  (* [indicator_str] is the indicator arrow if the item is selected. Otherwise,
     it is whitespace. *)
  let indicator_str =
    if num = cursor_y then sprintf [ Blink; Bold; color ] "> " else "  "
  in
  (* [setting] is the setting being displayed *)
  let setting = List.nth cur_settings num in
  printf [ Bold; color ] "%s%s %s\n\n" indicator_str
    (sprintf [ Bold; color ] "%s" text)
    (if Settings.is_switch setting then
       (* Print switch if setting is a switch *)
       sprintf [] "<%s|%s>"
         (settings_button (num = cursor_y) (Settings.is_on setting)
            (cursor_x = 0) "ON")
         (settings_button (num = cursor_y)
            (not (Settings.is_on setting))
            (cursor_x = 1) "OFF")
     else
       (* Print numerical if setting is numerical *)
       sprintf [] " %s %i %s "
         (settings_button (num = cursor_y) false (cursor_x = 0) "<")
         (Settings.value setting)
         (settings_button (num = cursor_y) false (cursor_x = 1) ">"))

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
  new_lines (terminal_height () - 13 - (3 * List.length setting_names));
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

(** [change_setting selected cursor_x] changes [selected] based on the button
    corresponding to [cursor_x]. *)
let change_setting selected = function
  | 0 ->
      if Settings.is_num selected then Settings.dec selected
      else if Settings.is_switch selected then Settings.turn_on selected
  | 1 ->
      if Settings.is_num selected then Settings.inc selected
      else if Settings.is_switch selected then Settings.turn_off selected
  | _ -> ()

(* ===== END OF SETTINGS ===== *)

(* ===== GAME OVER/WIN SCREEN ===== *)

(** [game_over_msg] is the stylized title used on the game over screen. Each
    element is a new line. *)
let game_over_msg =
  [
    " ####  ####  #   #  #####    #### #       # #####  ####  ";
    " #     #  #  ## ##  #        #  #  #     #  #      #   # ";
    " # ##  ####  # # #  #####    #  #   #   #   #####  ####  ";
    " #  #  #  #  # # #  #        #  #    # #    #      # #   ";
    " ####  #  #  # # #  #####    ####     #     #####  #  #  ";
  ]

(** [win_msg] is the stylized title used on the win screen. Each element is a
    new line. *)
let win_msg =
  [
    " #   #  ####  #  #    #   #  #####  #   #  # ";
    " #   #  #  #  #  #    #   #    #    ##  #  # ";
    "  ###   #  #  #  #    # # #    #    # # #  # ";
    "   #    #  #  #  #    ## ##    #    #  ##    ";
    "   #    ####  ####    #   #  #####  #   #  # ";
  ]

(** [print_game_over win] prints the game over screen if [win] is [false], or
    the win screen if [win] is [true]. *)
let print_game_over win =
  let open ANSITerminal in
  erase Screen;
  print_newline ();
  List.iter
    (fun line ->
      spaces ((terminal_width () - if win then 45 else 57) / 2);
      printf [ Reset; green; on_blue ] "%s" line;
      print_newline ())
    (if win then win_msg else game_over_msg);
  new_lines ((terminal_height () - 10) / 2);
  spaces ((terminal_width () / 2) - 27);
  print_string [ white ]
    "Press `B` to return to main menu, or press `Q` to quit";
  new_lines 4;
  flush stdout

(* ===== END OF GAME OVER/WIN SCREEN ===== *)

(* ===== LEVEL COMPLETE SCREEN ===== *)

(** [level_complete_msg] is the stylized title used on the level complete
    screen. Each element is a new line. *)
let level_complete_msg =
  [
    " #     ####  #       #  ####  #     ";
    " #     #      #     #   #     #     ";
    " #     ####    #   #    ####  #     ";
    " #     #        # #     #     #     ";
    " ####  ####      #      ####  ##### ";
    "";
    "";
    " ####  ####  #   #  #####  #     #####  #####  #### ";
    " #     #  #  ## ##  #   #  #     #        #    #    ";
    " #     #  #  # # #  #####  #     #####    #    #### ";
    " #     #  #  # # #  #      #     #        #    #    ";
    " ####  ####  # # #  #      ####  #####    #    #### ";
  ]

(** [print_level_complete] prints the game over screen. *)
let print_level_complete cursor =
  let open ANSITerminal in
  erase Screen;
  print_newline ();
  List.iteri
    (fun i line ->
      spaces
        (if i <= 4 then (terminal_width () - 36) / 2
         else (terminal_width () - 52) / 2);
      printf [ Reset; green; on_blue ] "%s" line;
      print_newline ())
    level_complete_msg;
  new_lines 4;
  spaces ((terminal_width () - 13) / 2);
  print_button (cursor = 0) "Next Level";
  new_lines 3;
  spaces ((terminal_width () - 9) / 2);
  print_button (cursor = 1) "Replay";
  new_lines ((terminal_height () - 22) / 2);
  spaces ((terminal_width () - 7) / 2);
  print_back (cursor = 2);
  new_lines 2;
  flush stdout

(* ===== END OF LEVEL COMPLETE SCREEN ===== *)

(* ===== LEVELS SCREEN ===== *)

(** [levels_screen_cols] is the number of columns of levels to display on the
    levels screen. *)
let levels_screen_cols = 3

(** [levels_screen_rows] is the number of rows of levels to display on the
    levels screen. *)
let levels_screen_rows = 2

(** [print_levels_screen cursor_x cursor_y] prints the levels screen with the
    item at [cursor_x] and [cursor_y] highlighted.*)
let print_levels_screen cursor_x cursor_y =
  let open ANSITerminal in
  erase Screen;
  spaces ((terminal_width () / 2) - 6);
  print_string [ Reset; Bold; blue; on_white ] "   LEVELS   ";
  new_lines 2;
  spaces ((terminal_width () / 2) - 35);
  print_string [ white ]
    "Choose a level to play, or select the level editor to create your own.";
  new_lines 4;
  let x_spacing =
    (terminal_width () - (levels_screen_cols * 10)) / (levels_screen_cols + 1)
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
  spaces ((terminal_width () / 2) - 11);
  print_button (cursor_y = levels_screen_rows) "Play Editor Level";
  new_lines 3;
  spaces ((terminal_width () / 2) - 8);
  print_button (cursor_y = levels_screen_rows + 1) "Level Editor";
  new_lines 8;
  print_back (cursor_y = levels_screen_rows + 2)

(* ===== END OF LEVELS SCREEN ===== *)

(* ===== LEVEL EDITOR ===== *)

(** [editor_lvl] is the level modified by the level editor. *)
let editor_lvl = ref (Level.init "data/levels/editor_level.csv")

(** [tool_bar_1] is a list of the names of the tools available in the first tool
    bar of the level editor. *)
let tool_bar_1 = [ "Block"; "Goomba"; "Bat"; "Cannon"; "Frog" ]

(** [tool_bar_2] is a list of the names of the tools available in the second
    tool bar of the level editor. *)
let tool_bar_2 = [ "Coin"; "???"; "???"; "???"; "Delete" ]

(** [print_tool_bar selected] prints the level editor tool bar with the tool
    corresponding to [selected] selected. *)
let print_tool_bar selected =
  let open ANSITerminal in
  let print_tool_bar_aux tool_bar offset =
    let spacing =
      (terminal_width () - String.length (List.fold_left ( ^ ) "" tool_bar))
      / (List.length tool_bar + 1)
      - 3
    in
    List.iteri
      (fun i label ->
        spaces spacing;
        let num = (i + offset) mod 10 in
        printf
          (if selected = num then [ on_white; black; Bold ] else [ Bold ])
          "%i. %s" num label)
      tool_bar;
    print_newline ()
  in
  print_tool_bar_aux tool_bar_1 1;
  print_tool_bar_aux tool_bar_2 6

(** [print_lvl_editor cursor_x cursor_y cam_x cam_y tool] prints the level
    screen, including the toolbar, with the camera centered at [(cam_x, cam_y)],
    the cursor pointing at [cursor], and the tool corresponding to [tool]
    highlighted. *)
let print_lvl_editor cursor cam_x cam_y tool =
  let open ANSITerminal in
  let width, height = size () in
  erase Screen;
  print_string []
    (Display.level_editor_string !editor_lvl (Point.init cam_x cam_y) cursor
       (Settings.value block_size)
       width (height - 8));
  for x = 1 to width do
    print_string [ blue ] "-"
  done;
  print_newline ();
  printf [] "Camera: (%i,%i), Cursor: %s" cam_x cam_y (Point.to_string cursor);
  print_newline ();
  print_tool_bar tool;
  print_endline
    "Use the number keys to select a tool, and press `enter` to place.\n\
     Press `b` to return to menu. Press `c` to clear the level.\n";
  flush stdout

(** [edit_lvl cursor_x cursor_y tool] modifies the editor level at [cursor_pos]
    based on [tool]. *)
let edit_lvl cursor_pos tool =
  (* Cannot place entities on top of player start position *)
  if cursor_pos <> Point.init 1 1 then (
    (* TODO: Remove anything at [cursor_pos] *)
    editor_lvl := Level.clear_pos !editor_lvl cursor_pos;
    editor_lvl :=
      match tool with
      | 1 -> Level.add_block !editor_lvl (Block.init cursor_pos "")
      | 2 -> Level.add_enemy !editor_lvl (Enemy.init cursor_pos)
      | 3 -> Level.add_enemy !editor_lvl (Enemy.init_bat cursor_pos)
      | 4 -> Level.add_enemy !editor_lvl (Enemy.init_cannon cursor_pos)
      | 5 -> Level.add_enemy !editor_lvl (Enemy.init_frog cursor_pos)
      | 6 -> Level.add_powerup !editor_lvl (Powerup.init cursor_pos "Coin")
      | _ ->
          (* Delete button: deletion should have already occurred *)
          !editor_lvl)

(* ===== END OF LEVEL EDITOR ===== *)

(* ===== NARRATOR ===== *)

(** [print_narrator text] prints the narrator screen displaying [text]. *)
let print_narrator text =
  let open ANSITerminal in
  erase Screen;
  print_string [] text;
  new_lines 10;
  printf [ Blink; white ] "> %s"
    (sprintf [ Reset; white ] "Press any key to continue");
  new_lines 3

(** [fit_text text] adds line breaks to [text] so that it will properly fit the
    screen. *)
let fit_text text =
  let rec fit_text_aux acc = function
    | cur_word :: words -> (
        match acc with
        | cur_line :: lines ->
            (* [newline] is whether to print a newline because of ["\n"] *)
            let newline = String.starts_with ~prefix:"\n" cur_word in
            if
              String.length cur_line + 1 + String.length cur_word
              < terminal_width ()
              && not newline
            then
              (* Append to current line *)
              let new_acc = (cur_line ^ " " ^ cur_word) :: lines in
              fit_text_aux new_acc words
            else
              (* Make new line *)
              fit_text_aux (String.trim cur_word :: acc) words
        | [] -> fit_text_aux [ cur_word ] words)
    | [] -> List.rev acc
  in
  let lines = fit_text_aux [] (String.split_on_char ' ' text) in
  List.fold_left (fun x y -> x ^ "\n" ^ y) "" lines

(* ===== END OF NARRATOR ===== *)

(* ===== GAMEPLAY ===== *)

(** [cur_level] is the level that is currently loaded. *)
let cur_level = ref (Level.init "data/levels/level1.csv")

(** [player] is the current player. *)
let player = Player.init (Point.init 1 1) (Settings.value default_lives)

(** [reset_game ()] resets the level back to the starting level and resets
    player attributes like their position and number of lives. *)
let reset_game () =
  cur_level := Level.init "data/levels/level1.csv";
  Player.set_lives player (Settings.value default_lives);
  Player.reset_coins player;
  Player.set_pos player (Point.init 1 1)

(** [print_dev_info ()] prints extra information for developers. *)
let print_dev_info () =
  Printf.printf "Player Position: %s\n" (Point.to_string (Player.pos player));
  print_endline ("Frame: " ^ string_of_int !frames)

(** [draw_level lvl player] draws the level [lvl] with player [player]. *)
let draw_level level player =
  let open ANSITerminal in
  erase Screen;
  print_string []
    (Display.draw_level_string level player
       (Settings.value block_size)
       (terminal_width ())
       (terminal_height () - if Settings.is_on dev_mode then 6 else 3));
  print_endline (Display.player_info_string player);
  print_newline ();

  flush stdout

(* ===== END OF GAMEPLAY ===== *)

(* ===== INFO ===== *)

(** [color_string msg] is a formatted version of [msg] based on formatting
    characters at the start of [msg]. *)
let color_string msg =
  let msg = String.trim msg in
  let open ANSITerminal in
  if String.starts_with ~prefix:"`" msg then sprintf [ green ] "%s" msg
  else if String.starts_with ~prefix:"[" msg then
    sprintf [ Bold; magenta ] "%s" msg
  else if msg = "BB" || msg = "GG" || msg = "FF" || msg = "CC" || msg = "--"
  then sprintf [ blue ] "%s" msg
  else if
    msg = "Goombas" || msg = "Frogs" || msg = "Cannons" || msg = "Projectiles"
    || msg = "Bats"
  then sprintf [ cyan ] "%s" msg
  else if String.starts_with ~prefix:"OCamelot" msg then
    sprintf [] "%s%s"
      (sprintf [ green; on_blue; Bold ] "OCamelot")
      (String.sub msg 8 (String.length msg - 8))
  else if msg = "11" then sprintf [ yellow ] "%s" msg
  else msg

(** [info_pages ()] is a list of pages for the info screen. Each page consists
    of a list of lines to print on that page. *)
let info_pages () =
  let text = String.split_on_char ' ' (get_file "data/menu/info.txt") in
  let rec make_pages (acc : string list list) = function
    | cur_word :: words -> (
        match acc with
        | cur_page :: pages -> (
            match cur_page with
            | cur_line :: lines ->
                (* [newline] is whether to print a newline because of ["\n"] *)
                let newline = String.starts_with ~prefix:"\n" cur_word in
                let newpage = cur_word = "\\new_page" in
                let cur_word = if newpage then "" else String.trim cur_word in
                if
                  String.length cur_word + 1 + String.length (List.hd cur_page)
                  < terminal_width ()
                  && (not newline) && not newpage
                then
                  (* If word does not overflow screen and does not start with a
                     new line, add to line *)
                  make_pages
                    (((cur_line ^ " " ^ cur_word) :: lines) :: pages)
                    words
                else if
                  List.length cur_page + 1 < terminal_height () - 4
                  && not newpage
                then
                  (* If new line does not overflow screen, make new line *)
                  make_pages ((cur_word :: cur_page) :: pages) words
                else
                  (* Make new page *)
                  make_pages ([ cur_word ] :: List.rev cur_page :: pages) words
            | [] -> make_pages ([ cur_word ] :: pages) words)
        | [] -> make_pages [ [ "" ] ] (cur_word :: words))
    | [] -> (
        match acc with
        | cur_page :: pages -> List.rev (List.rev cur_page :: pages)
        | [] -> [])
  in
  make_pages [ [ "" ] ] text

(** [print_info page cursor_x cursor_y] prints [page] of the info screen with
    the button corresponding to [(cursor_x, cursor_y)] highlighted. *)
let print_info page cursor_x cursor_y =
  let open ANSITerminal in
  erase Screen;
  print_string [ Reset; Bold; blue; on_white ] "   INFO   ";
  new_lines 1;
  let lines =
    List.fold_left
      (fun acc line ->
        let line = String.split_on_char ' ' line in
        List.iter (fun word -> printf [] "%s " (color_string word)) line;
        print_newline ();
        acc - 1)
      (terminal_height () - 5)
      (List.nth (info_pages ()) page)
  in
  new_lines lines;
  spaces ((terminal_width () - 20) / 2);
  print_button (cursor_x = 0 && cursor_y = 0) "Prev";
  spaces 6;
  print_button (cursor_x = 1 && cursor_y = 0) "Next";
  new_lines 2;
  spaces ((terminal_width () - 7) / 2);
  print_back (cursor_y = 1);
  flush stdout

(* ===== END OF INFO ===== *)

(** [info page cursor_x cursor_y] displays [page] of the info screen with the
    button correpsonding to [(cursor_x, cursor_y)] highlighted. It contains
    basic information about the game and how to play. *)
let rec info page cursor_x cursor_y =
  print_info page cursor_x cursor_y;
  (* Reprint every second in case terminal has resized *)
  let* input = Lwt.pick (get_input 1.0) in
  match input with
  | Some x -> (
      match x with
      | '\n' ->
          if cursor_y = 1 then menu 3
          else if cursor_x = 0 then info (max 0 (page - 1)) cursor_x cursor_y
          else
            info
              (min (List.length (info_pages ()) - 1) (page + 1))
              cursor_x cursor_y
      | ' ' | 'b' -> menu 3
      | 'q' | 'Q' -> quit ()
      | 's' | 'S' | 'B' -> info page cursor_x (min 1 (cursor_y + 1))
      | 'w' | 'W' | 'A' -> info page cursor_x (max 0 (cursor_y - 1))
      | 'a' | 'D' -> info page (max (cursor_x - 1) 0) cursor_y
      | 'd' | 'C' -> info page (min 1 (cursor_x + 1)) cursor_y
      | _ -> info page cursor_x cursor_y)
  | None -> info page cursor_x cursor_y

(** [credits ()] displays the credits screen. *)
and credits () =
  let open ANSITerminal in
  erase Screen;
  print_string [ Reset; Bold; blue; on_white ] "   CREDITS   ";
  new_lines 1;
  print_endline (get_file "data/menu/credits.txt");
  new_lines 2;
  new_lines (terminal_height () - 19);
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
        change_setting (List.nth cur_settings cursor_y) cursor_x;
        settings cursor_x cursor_y)
  | 'q' | 'Q' -> quit ()
  | 's' | 'S' | 'B' ->
      settings cursor_x (min (cursor_y + 1) (List.length setting_names + 1))
  | 'w' | 'W' | 'A' -> settings cursor_x (max 0 (cursor_y - 1))
  | 'a' | 'D' -> settings (max 0 (cursor_x - 1)) cursor_y
  | 'd' | 'C' -> settings (min 1 (cursor_x + 1)) cursor_y
  | 'b' -> menu 2
  | _ -> settings cursor_x cursor_y

(** [levels_screen cursor_x cursor_y] displays the level screen with the cursor
    pointing towards the item at [cursor_x] and [cursor_y]. *)
and levels_screen cursor_x cursor_y =
  print_levels_screen cursor_x cursor_y;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' -> (
      if cursor_y = levels_screen_rows + 2 then
        (* Back button returns to menu *)
        menu 1
      else if cursor_y = levels_screen_rows + 1 then (
        (* Level editor *)
        editor_lvl := Level.init "data/levels/editor_level.csv";
        level_editor (Point.init 15 10) 15 10 1)
      else
        let level_num = 1 + cursor_x + (cursor_y * levels_screen_cols) in
        reset_game ();
        if cursor_y = levels_screen_rows then (
          editor_lvl := Level.init "data/levels/editor_level.csv";
          cur_level := !editor_lvl;
          game_loop (-1))
        else
          (* Only levels 1 and 2 are currently implemented *)
          match level_num with
          | 1 | 2 | 3 | 4 | 5 | 6 ->
              cur_level :=
                Level.init (Printf.sprintf "data/levels/level%i.csv" level_num);
              let* () =
                narrator (Printf.sprintf "data/narrator/level%i.txt" level_num)
              in
              game_loop (-1)
          | _ -> game_loop (-1))
  | 'q' | 'Q' -> quit ()
  | 's' | 'S' | 'B' ->
      levels_screen cursor_x (min (cursor_y + 1) (levels_screen_rows + 2))
  | 'w' | 'W' | 'A' -> levels_screen cursor_x (max 0 (cursor_y - 1))
  | 'a' | 'D' -> levels_screen (max 0 (cursor_x - 1)) cursor_y
  | 'd' | 'C' ->
      levels_screen (min (cursor_x + 1) (levels_screen_cols - 1)) cursor_y
  | 'b' -> menu 1
  | _ -> levels_screen cursor_x cursor_y

(** [level_editor cursor cam_x cam_y] displays the level editor with the cursor
    at [cursor] and the camera centered at [cam_x] and [cam_y] in the editor
    level. *)
and level_editor cursor cam_x cam_y tool =
  print_lvl_editor cursor cam_x cam_y tool;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' ->
      edit_lvl cursor tool;
      level_editor cursor cam_x cam_y tool
  | 's' | 'S' | 'B' -> move_editor_cursor cursor cam_x cam_y tool 0 1
  | 'w' | 'W' | 'A' -> move_editor_cursor cursor cam_x cam_y tool 0 (-1)
  | 'a' | 'D' -> move_editor_cursor cursor cam_x cam_y tool (-1) 0
  | 'd' | 'C' -> move_editor_cursor cursor cam_x cam_y tool 1 0
  | 'z' | 'Z' ->
      Settings.inc block_size;
      level_editor cursor cam_x cam_y tool
  | 'x' | 'X' ->
      Settings.dec block_size;
      level_editor cursor cam_x cam_y tool
  | 'q' | 'Q' ->
      Csv.save "data/levels/editor_level.csv" (Level.to_csv !editor_lvl);
      quit ()
  | 'b' ->
      Csv.save "data/levels/editor_level.csv" (Level.to_csv !editor_lvl);
      levels_screen 0 (levels_screen_rows + 1)
  | 'c' ->
      editor_lvl := Level.empty ~w:50 ~h:20 ();
      Csv.save "data/levels/editor_level.csv" (Level.to_csv !editor_lvl);
      level_editor cursor cam_x cam_y tool
  | x -> (
      match int_of_string_opt (Char.escaped x) with
      | Some num -> level_editor cursor cam_x cam_y num
      | None -> level_editor cursor cam_x cam_y tool)

(** [move_editor_cursor cursor cam_x cam_y tool dx dy] moves the cursor in the
    level editor by [dx] in the x-direction and [dy] in the y-direction. *)
and move_editor_cursor cursor cam_x cam_y tool dx dy =
  let window_width = terminal_width () / Settings.value block_size in
  let window_height = (terminal_height () - 8) / Settings.value block_size in
  (* [start_x] is the left-most displayed x-coordinate *)
  let start_x = cam_x - (window_width / 2) in
  (* [end_x] is the right-most displayed x-coordinate *)
  let end_x = cam_x + window_width - (window_width / 2) - 1 in
  (* [start_y] is the top-most displayed y-coordinate *)
  let start_y = cam_y - (window_height / 2) in
  (* [end_x] is the bottom-most displayed y-coordinate *)
  let end_y = cam_y + window_height - (window_height / 2) - 1 in
  let new_cursor =
    Point.(
      bound (translate cursor dx dy)
        (0, Level.width !editor_lvl - 1)
        (0, Level.height !editor_lvl - 1))
  in
  let cursor_x, cursor_y = Point.to_pair new_cursor in
  let new_cam_x =
    if cursor_x < start_x then cam_x + (cursor_x - start_x)
    else if cursor_x > end_x then cam_x + (cursor_x - end_x)
    else cam_x
  in
  let new_cam_y =
    if cursor_y < start_y then cam_y + (cursor_y - start_y)
    else if cursor_y > end_y then cam_y + (cursor_y - end_y)
    else cam_y
  in
  level_editor new_cursor new_cam_x new_cam_y tool

(** [narrator file] displays the text from [file] using a typewriter effect. *)
and narrator file =
  let check_escape x f =
    match x with
    | 'q' | 'Q' -> quit ()
    | 'b' -> menu 0
    | _ -> f
  in
  let text = fit_text (get_file file) in
  (* [narrator_aux sub] prints the first [chars] characters of [text], then
     prints the first [chars + 1], etc. until all of [text] has been printed. *)
  let rec narrator_aux chars =
    let input =
      get_input
        (if
           (* Wait longer at the end of a sentence *)
           text.[chars - 1] = '.'
           || text.[chars - 1] = ']'
           || text.[chars - 1] = '!'
         then 0.7
         else 0.04)
    in
    (* Print while waiting for input *)
    print_narrator (String.sub text 0 chars);
    let* input = Lwt.pick input in
    if String.length text > chars then
      match input with
      | None -> narrator_aux (chars + 1)
      | Some x -> check_escape x (narrator_aux (String.length text))
    else
      let* x = Lwt_io.(read_char stdin) in
      check_escape x Lwt.return_unit
  in
  if Settings.is_on narrator_on then narrator_aux 2 else Lwt.return_unit

(** [game_over win] displays the win screen if [win] is [true]. Otherwise, it
    diesplays the game over screen. *)
and game_over win =
  print_game_over win;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | 'b' | 'B' -> menu 0
  | 'q' | 'Q' -> quit ()
  | _ -> game_over win

(** [level_complete cursor level_num] displays the level complete screen with
    [cursor] highlighted, [level_num] as the level to be replayed, and
    [level_num + 1] as the next level. *)
and level_complete cursor level_num =
  if level_num >= 6 then game_over true
  else (
    print_level_complete cursor;
    let* key_stroke = Lwt_io.(read_char stdin) in
    match key_stroke with
    | '\n' | ' ' -> (
        Player.set_pos player (Point.init 1 1);
        match cursor with
        | 0 ->
            if level_num = -1 then levels_screen 0 levels_screen_rows
            else (
              cur_level :=
                Level.init
                  (Printf.sprintf "data/levels/level%i.csv" (level_num + 1));
              let* () =
                narrator
                  (Printf.sprintf "data/narrator/level%i.txt" (level_num + 1))
              in
              game_loop (level_num + 1))
        | 1 ->
            cur_level :=
              Level.init (Printf.sprintf "data/levels/level%i.csv" level_num);
            let* () =
              narrator (Printf.sprintf "data/narrator/level%i.txt" level_num)
            in
            game_loop (-1)
        | _ -> menu 0)
    | 's' | 'S' | 'B' -> level_complete ((cursor + 1) mod 3) level_num
    | 'w' | 'W' | 'A' ->
        level_complete (if cursor - 1 < 0 then 2 else cursor - 1) level_num
    | 'b' -> menu 0
    | 'q' | 'Q' -> quit ()
    | _ -> level_complete cursor level_num)

(** [menu cursor] displays the main menu with the cursor pointing towards item
    number [cursor]. *)
and menu cursor =
  print_menu cursor;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' -> (
      match cursor with
      | 0 ->
          reset_game ();
          let* () = narrator "data/narrator/level1.txt" in
          game_loop 1
      | 1 -> levels_screen 0 0
      | 2 -> settings 0 0
      | 3 -> info 0 0 0
      | 4 -> credits ()
      | 5 -> quit ()
      | _ -> menu cursor)
  | 'q' | 'Q' -> quit ()
  | 's' | 'S' | 'B' -> menu ((cursor + 1) mod List.length menu_items)
  | 'w' | 'W' | 'A' ->
      menu (if cursor - 1 < 0 then List.length menu_items - 1 else cursor - 1)
  | _ -> menu cursor

(** [game_loop level_num] steps forward the main game loop that occurs every
    frame. [level_num] tracks the level that is currently loaded. It is [-1] if
    the level should not be revisited. *)
and game_loop level_num =
  (* Waiting to draw next frame *)
  let frame_pause = Lwt_unix.sleep frame_time in
  let input = get_input frame_time in

  let* () = frame_pause in
  draw_level !cur_level player;
  (* Print extras if developer mode is on *)
  if Settings.is_on dev_mode then print_dev_info ();
  frames := (1 + !frames) mod fps;
  (* [input] is some character if there was input, otherwise [None]. *)
  let* input = Lwt.pick input in
  match Input.parse_input input with
  | Quit -> quit ()
  | Back -> menu 0
  | x ->
      if x = Zoom_In then Settings.inc block_size
      else if x = Zoom_Out then Settings.dec block_size;
      let start_lives = Player.lives player in
      Level.update_player player !cur_level x;
      Level.update_enemies !cur_level player;
      if Point.x (Player.pos player) = Level.width !cur_level then
        if level_num = -1 then levels_screen 0 levels_screen_cols
        else level_complete 0 level_num
      else if Player.lives player <= 0 then
        (* Print game over screen if the player has reached 0 lives *)
        game_over false
      else if start_lives > Player.lives player then (
        let* () = Lwt_unix.sleep 1.0 in
        (* DO LIFE ANIMATION HERE *)
        Player.set_pos player (Point.init 1 1);
        game_loop level_num)
      else game_loop level_num

(* Run program *)
let () =
  Random.self_init ();
  try Lwt_main.run (menu 0) with
  | End_of_file -> restore_terminal ()
  | e -> restore_terminal ()
