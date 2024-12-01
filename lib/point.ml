type t = {
  x : int;
  y : int;
}
(** AF: The record [{x = a; y = b}] represents a point with x-coordinate [a] and
    y-coordinate [b]. *)

(** RI: None (any pair of integers is a valid point). *)

let init x y = { x; y }

let of_pair = function
  | x, y -> { x; y }

let to_pair = function
  | { x; y } -> (x, y)

let x = function
  | { x; _ } -> x

let y = function
  | { y; _ } -> y

let to_string = function
  | { x; y } -> Printf.sprintf "(%i,%i)" x y

let translate p dx dy = { x = p.x + dx; y = p.y + dy }

let bound p (min_x, max_x) (min_y, max_y) =
  { x = p.x |> max min_x |> min max_x; y = p.y |> max min_y |> min max_y }
