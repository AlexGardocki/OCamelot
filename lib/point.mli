type t
(** [t] is the type of a point. It consists of an x-coordinate and a
    y-coordinate. *)

val init : int -> int -> t
(** [init x y] is a point with x-coordinate [x] and y-coordinate [y]. *)

val of_pair : int * int -> t
(** [of_pair (x, y)] is a point with x-coordinate [x] and y-coordinate [y]. *)

val x : t -> int
(** [x p] is the x-coordinate of [p]. *)

val y : t -> int
(** [y p] is the y-coordinate of [p]. *)

val to_pair : t -> int * int
(** [to_pair p] is the pair [(x, y)] where [x] is the x-coordinate of [p] and
    [y] is the y-coordinate of [p]. *)

val to_string : t -> string
(** [to_string p] is a string representation of [p]. *)

val translate : t -> int -> int -> t
(** [translate p dx dy] is a point with an x-coordinate [dx] away from [p] and a
    y-coordinate [dy] away from [p]. *)

val bound : t -> int * int -> int * int -> t
(** [bound p (min_x, max_x) (min_y, max_y)] is [p] but its x-coordinate is
    bounded between [min_x] and [max_x] and its y-coordinate is bounded between
    [min_y] and [max_y]. Example: if [p] is a point with x-coordinate [10] and
    y-coordinate [2], then [bound p (0, 6) (0, 5)] is a point with x-coordinate
    [6] and y-coordinate [2]. *)
