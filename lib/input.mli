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

val parse_input : char option -> input
(** [parse_input key] is the input corresponding to the keystroke [key]. If it
    is the same as the last input, it is [None] (to reduce duplicated input). *)

val to_string : input -> string
(** [to_string input] is a string representation of [input]. *)
