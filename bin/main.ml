open Cs3110Project.Display
open Lwt.Syntax
open Cs3110Project

(** [storage] is a default level for testing *)
let storage = Level.init "data/test.csv"

(** [player_pos] is the player's current position. *)
let player_pos = ref ({ x = 1; y = 1 } : Point.t)

let window_width = 20
let window_height = 10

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

(** [game_loop] is the main game loop that occurs every frame. *)
let rec game_loop () =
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
  draw_level storage !player_pos window_width window_height;
  Printf.printf "X:%i,Y:%i\n" !player_pos.x !player_pos.y;
  print_endline (string_of_int !frames);
  frames := (1 + !frames) mod fps;
  (* [input] is some character if there was input, otherwise [None]. *)
  let* input = Lwt.pick [ input_pause; key_stroke ] in
  (match Input.parse_input input with
  | Quit -> quit ()
  | x -> Physics.update_player player_pos storage x);
  Physics.update_enemies storage;
  game_loop ()

(* ===== MENU SCREEN ===== *)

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

(** [print_item cursor num text] prints [text] as item number [num], and
    indicates if [cursor] is equal to [num] by highlighting the item. *)
let print_item cursor num text =
  let open ANSITerminal in
  spaces ((window_width * 2) - 5);
  if num = cursor then
    printf [] "%s%s\n\n"
      (sprintf [ Blink; on_white; black ] "> ")
      (sprintf [ Bold; on_white; black ] "%s" text)
  else
    printf [ Hidden ] "  %s\n\n"
      (sprintf [ Reset; Bold; on_black; white ] "%s" text)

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
  List.iteri (print_item cursor) menu_items;
  new_lines ((window_height * 2) - 14);
  spaces ((window_width * 2) - 29);
  printf [ Reset; white ]
    "Use `WASD` to navigate the menu. Press `Enter` to select.";
  print_newline ();
  flush stdout

let settings_items = [ "Block Size"; "Back" ]

(** [print_file path] prints the entirety of the file located at [path]. *)
let print_file path =
  let ic = open_in path in
  let rec print_file_aux () =
    try
      print_endline (input_line ic);
      print_file_aux ()
    with
    | End_of_file -> close_in_noerr ic
    | _ ->
        close_in_noerr ic;
        print_endline ("Error reading from file " ^ path)
  in
  print_file_aux ()

(** [print_settings cursor] prints the settings screen with item number [cursor]
    selected. *)
let print_settings cursor =
  let open ANSITerminal in
  erase Screen;
  spaces ((window_width * 2) - 4);
  print_string [ Reset; Bold; blue; on_white ] " SETTINGS ";
  new_lines 3;
  List.iteri (print_item cursor) settings_items;
  new_lines ((window_height * 2) - 14);
  spaces ((window_width * 2) - 29);
  printf [ Reset; white ]
    "Use `WASD` to navigate the menu. Press `Enter` to select.";
  print_newline ();
  flush stdout

(** [info] displays basic information about the game and how to play. *)
let rec info () =
  let open ANSITerminal in
  erase Screen;
  print_string [ Reset; Bold; blue; on_white ] " INFO ";
  new_lines 2;
  print_file "data/menu/info.txt";
  new_lines 2;
  new_lines ((window_height * 4) - 8);
  printf [ Blink; black; on_white ] "> %s"
    (sprintf [ Reset; Bold; black; on_white ] "Back");
  print_newline ();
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
  print_string [ Reset; Bold; blue; on_white ] " CREDITS ";
  new_lines 2;
  print_file "data/menu/credits.txt";
  new_lines 2;
  new_lines ((window_height * 4) - 17);
  printf [ Blink; black; on_white ] "> %s"
    (sprintf [ Reset; Bold; black; on_white ] "Back");
  print_newline ();
  flush stdout;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' | 'b' -> menu 4
  | 'q' | 'Q' -> quit ()
  | _ -> credits ()

(** [settings cursor] displays the settings with the cursor pointing towards
    item number [cursor]. *)
and settings cursor =
  print_settings cursor;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' -> (
      match cursor with
      | 0 -> settings cursor
      | 1 -> menu 2
      | _ -> settings cursor)
  | 'q' | 'Q' -> quit ()
  | 's' | 'S' | 'B' -> settings ((cursor + 1) mod List.length settings_items)
  | 'w' | 'W' | 'A' ->
      settings
        (if cursor - 1 < 0 then List.length settings_items - 1 else cursor - 1)
  | 'b' -> menu 2
  | _ -> settings cursor

(** [menu cursor] displays the main menu with the cursor pointing towards item
    number [cursor]. *)
and menu cursor =
  print_menu cursor;
  let* key_stroke = Lwt_io.(read_char stdin) in
  match key_stroke with
  | '\n' | ' ' -> (
      match cursor with
      | 0 -> game_loop ()
      | 2 -> settings 0
      | 3 -> info ()
      | 4 -> credits ()
      | 5 -> quit ()
      | _ -> menu cursor)
  | 'q' | 'Q' -> quit ()
  | 's' | 'S' | 'B' -> menu ((cursor + 1) mod List.length menu_items)
  | 'w' | 'W' | 'A' ->
      menu (if cursor - 1 < 0 then List.length menu_items - 1 else cursor - 1)
  | _ -> menu cursor

(* ===== END OF MENU SCREEN ===== *)
let () =
  Random.self_init ();
  try Lwt_main.run (menu 0) with
  | End_of_file -> restore_terminal ()
  | e -> restore_terminal ()

let () =
  try Lwt_main.run (menu 0) with
  | End_of_file -> restore_terminal ()
  | e -> restore_terminal ()
