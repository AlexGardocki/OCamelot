type input =
  | Jump
  | Left
  | Right
  | Quit
  | Back
  | Zoom_In
  | Zoom_Out
  | None
      (** [input] is the type of a player's keyboard input. It may be [Jump],
          [Left], [Right], [Quit], [Back], [Zoom_In], [Zoom_Out], or [None] if
          no input was given. *)

let last = ref (None : input)

let parse_input (key : char option) =
  let out =
    match key with
    | Some 'q' | Some 'Q' -> Quit
    | Some 'b' -> Back
    | Some 'w' | Some 'W' | Some ' ' | Some 'A' -> Jump
    | Some 'a' | Some 'D' -> Left
    | Some 'd' | Some 'C' -> Right
    | Some 'z' | Some 'Z' -> Zoom_In
    | Some 'x' | Some 'X' -> Zoom_Out
    | None | _ -> None
  in
  if !last <> out then (
    last := out;
    out)
  else (
    last := None;
    None)

let to_string = function
  | Jump -> "jump"
  | Left -> "left"
  | Right -> "right"
  | Quit -> "quit"
  | Back -> "back"
  | Zoom_In -> "zoom_in"
  | Zoom_Out -> "zoom_out"
  | None -> "none"
