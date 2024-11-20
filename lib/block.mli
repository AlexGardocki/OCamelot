type t
(** stores the position and name of a block. *)

val init : Point.t -> string -> t
(** [init pos name] is a block with position [pos] and name [name]. *)

val to_string : t -> string
(** [to_string t] is a string representation of [t]. *)

val pos : t -> Point.t
(** [pos block] is the position of [block]. *)
