type t =
  | Switch of bool ref * bool
  | Num of int ref * (int * int) * int

(** AF: [Switch (ref x, default)] represents a switch setting that is currently
    on if [x] is [true]. Otherwise, it is currently off. If [default] is [true],
    then its default setting is on. Otherwise, its default setting is off.
    [Num (ref x, (min_val, max_val), default)] represents a numerical setting.
    Its current value is [x], and its default value is [default]. *)

(** RI: For a numerical setting, both [default] and [x] must be between
    [min_val] and [max_val] (inclusive), and [max_val] must be greater than or
    equal to [min_val]. *)

let expected_num () = invalid_arg "Expected numerical setting"
let expected_switch () = invalid_arg "Expected switch setting"
let switch default = Switch (ref default, default)
let num default min_val max_val = Num (ref default, (min_val, max_val), default)

let is_on = function
  | Switch (x, _) -> !x
  | Num _ -> expected_switch ()

let value = function
  | Switch _ -> expected_num ()
  | Num (x, _, _) -> !x

let inc = function
  | Switch _ -> expected_num ()
  | Num (x, (min_x, max_x), _) -> if !x < max_x then x := !x + 1

let dec = function
  | Switch _ -> expected_num ()
  | Num (x, (min_x, max_x), _) -> if !x > min_x then x := !x - 1

(** [set_switch b setting] sets [setting] to [b]. Raises [Invalid_arg] if
    [setting] is not a switch. *)
let set_switch b = function
  | Switch (x, _) -> x := b
  | Num _ -> expected_switch ()

let turn_on = set_switch true
let turn_off = set_switch false

let is_switch = function
  | Switch _ -> true
  | Num _ -> false

let is_num = function
  | Switch _ -> false
  | Num _ -> true

let reset = function
  | Switch (x, default) -> x := default
  | Num (x, _, default) -> x := default
