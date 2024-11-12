open ANSITerminal
open Cs3110Project.Level
open Cs3110Project.Display
open Cs3110Project.Level_gen
open Lwt.Syntax

(** [storage] is a default level for testing *)
let storage =
  (* Cs3110Project.Level.add_block (Cs3110Project.Level.add_block
     (Cs3110Project.Level.add_block (Cs3110Project.Level.add_block
     Cs3110Project.Level.empty ((20, 8), "Block")) ((15, 7), "Block")) ((10, 6),
     "Block")) ((5, 5), "Block") *)
  level_gen "data/empty_level.csv"

(** [player_pos] is the location of the player's current position *)
let player_pos = ref { x = 1; y = 1 }

let grid_width = 40
let grid_height = 10

(* Adapted from
   https://stackoverflow.com/questions/13410159/how-to-read-one-character-at-a-time-from-user-input-at-each-keystroke-without/13410456#13410456 *)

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

(* TODO: Delete this after MS2 demo *)
let frames = ref 0

(** [game_loop] is the main game loop that occurs every frame *)
let rec game_loop () =
  (* Waiting to draw next frame *)
  let frame_pause = Lwt_unix.sleep 0.04 in
  (* Waiting for user input *)
  let input_pause =
    let* () = Lwt_unix.sleep 0.05 in
    Lwt.return None
  in
  (* [key_stroke] is the user's input keystroke, if any *)
  let key_stroke =
    let* x = Lwt_io.(read_char stdin) in
    Lwt.return (Some x)
  in

  let* () = frame_pause in
  draw_level storage !player_pos grid_width grid_height;
  print_endline (string_of_int !frames);
  frames := (1 + !frames) mod 20;
  (* [input] is some character if there was input, otherwise none *)
  let* input = Lwt.pick [ input_pause; key_stroke ] in
  match input with
  | None -> game_loop ()
  | Some key ->
      let new_player_pos =
        match key with
        | 'q' ->
            restore_terminal ();
            exit 0
        | 'w' -> { !player_pos with y = max 0 (!player_pos.y - 1) }
        | 'a' -> { !player_pos with x = max 0 (!player_pos.x - 1) }
        | 's' ->
            { !player_pos with y = min (grid_height - 1) (!player_pos.y + 1) }
        | 'd' ->
            { !player_pos with x = min (grid_width - 1) (!player_pos.x + 1) }
        | _ -> !player_pos
      in
      (* Check for collision *)
      if
        not
          (Cs3110Project.Level.is_collision storage
             (new_player_pos.x, new_player_pos.y))
      then player_pos := new_player_pos;
      game_loop ()

let () =
  try Lwt_main.run (game_loop ()) with
  | End_of_file -> restore_terminal ()
  | e -> restore_terminal ()
