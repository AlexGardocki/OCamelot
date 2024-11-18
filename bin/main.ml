open Cs3110Project.Display
open Lwt.Syntax
open Cs3110Project

(** [storage] is a default level for testing *)
let storage = Level_gen.level_gen "data/test.csv"

(** [player_pos] is the player's current position. *)
let player_pos = ref ({ x = 1; y = 1 } : Point.t)

let grid_width = 40
let grid_height = 10

(* ===== I/O Code ===== *)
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

(** [restore_terminal ()] restores terminal settings to their original settings *)
let restore_terminal () = Unix.tcsetattr Unix.stdin Unix.TCSANOW original_termio
(* ===== End of I/O Code ===== *)

(** [frames] is how many frames have been displayed this second. It loops back
    to 0 after each second. *)
let frames = ref 0

(** [fps] is the number of frames per second. *)
let fps = 10

(** [frame_time] is the number of seconds between each frame. *)
let frame_time = 1. /. float_of_int fps

(** [game_loop] is the main game loop that occurs every frame *)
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
  draw_level storage !player_pos grid_width grid_height;
  Printf.printf "X:%i,Y:%i\n" !player_pos.x !player_pos.y;
  print_endline (string_of_int !frames);
  frames := (1 + !frames) mod fps;
  (* [input] is some character if there was input, otherwise [None]. *)
  let* input = Lwt.pick [ input_pause; key_stroke ] in
  (match Input.parse_input input with
  | Quit ->
      restore_terminal ();
      exit 0
  | x -> Physics.update_player player_pos storage x);
  game_loop ()

let () =
  try Lwt_main.run (game_loop ()) with
  | End_of_file -> restore_terminal ()
  | e -> restore_terminal ()
