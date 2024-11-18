type t = {
  x : int;
  y : int;
}
(** [t] is the type of a point. It consists of an x-coordinate and a
    y-coordinate. *)

val of_pair : int * int -> t
(** [of_pair (x, y)] is a point with x-coordinate [x] and y-coordinate [y]. *)
