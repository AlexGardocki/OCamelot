type input =
  | Jump
  | Left
  | Right
  | Quit
  | None

let parse_input (key : char option) =
  match key with
  | Some 'q' -> Quit
  | Some 'w' | Some ' ' -> Jump
  | Some 'a' -> Left
  | Some 'd' -> Right
  | None | _ -> None
