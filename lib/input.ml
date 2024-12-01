type input =
  | Jump
  | Left
  | Right
  | Quit
  | None

let last = ref (None : input)

let parse_input (key : char option) =
  let out =
    match key with
    | Some 'q' -> Quit
    | Some 'w' | Some ' ' -> Jump
    | Some 'a' -> Left
    | Some 'd' -> Right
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
  | None -> "none"
