type input =
  | Jump
  | Left
  | Right
  | Quit
  | None

let last = ref (None : char option)

let parse_input (key : char option) =
  let out =
    match key with
    | Some 'q' -> Quit
    | Some 'w' | Some ' ' -> Jump
    | Some 'a' -> Left
    | Some 'd' -> Right
    | None | _ -> None
  in
  if !last <> key then (
    last := key;
    out)
  else (
    last := None;
    None)
