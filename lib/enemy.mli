type t

val init : Point.t -> 'a -> t
val to_string : t -> string
val pos : t -> Point.t
