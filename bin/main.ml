open ANSITerminal
open Cs3110Project.Level
open Cs3110Project.Display

let () =
  let storage = Cs3110Project.Level.empty in
  (* Add some blocks to the level for testing *)
  let storage = Cs3110Project.Level.add_block storage ((5, 5), "Block") in
  let storage = Cs3110Project.Level.add_block storage ((10, 6), "Block") in
  let storage = Cs3110Project.Level.add_block storage ((15, 7), "Block") in
  let storage = Cs3110Project.Level.add_block storage ((20, 8), "Block") in

  (* Initialize player position *)
  let player_pos = ref { x = 1; y = 1 } in
  let grid_width = 40 in
  let grid_height = 10 in

  (* Set up terminal to read individual key presses *)
  let original_termio = Unix.tcgetattr Unix.stdin in
  let new_termio =
    { original_termio with Unix.c_icanon = false; c_echo = false }
  in
  Unix.tcsetattr Unix.stdin Unix.TCSANOW new_termio;

  (* Function to restore terminal settings *)
  let restore_terminal () =
    Unix.tcsetattr Unix.stdin Unix.TCSANOW original_termio
  in

  let rec game_loop () =
    draw_level storage !player_pos grid_width grid_height;
    (* Handle user input *)
    let input_char = try input_char stdin with End_of_file -> 'q' in
    let new_player_pos =
      match input_char with
      | 'a' -> { !player_pos with x = max 0 (!player_pos.x - 1) }
      | 'd' -> { !player_pos with x = min (grid_width - 1) (!player_pos.x + 1) }
      | 'w' -> { !player_pos with y = max 0 (!player_pos.y - 1) }
      | 's' ->
          { !player_pos with y = min (grid_height - 1) (!player_pos.y + 1) }
      | 'q' ->
          restore_terminal ();
          exit 0
      | _ -> !player_pos
    in
    (* Check for collision *)
    if
      not
        (Cs3110Project.Level.is_collision storage
           (new_player_pos.x, new_player_pos.y))
    then player_pos := new_player_pos;
    game_loop ()
  in

  try game_loop () with
  | End_of_file -> restore_terminal ()
  | e ->
      restore_terminal ();
      raise e
