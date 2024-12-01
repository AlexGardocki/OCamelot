type t
(** [t] is the type of a coin. It stores the position and value. *)

val init : Point.t -> int -> t
(** [init pos value] is a coin with position [pos] and value [value]. *)

val to_string : t -> string
(** [to_string coin] is a string representation of [coin]. *)

val pos : t -> Point.t
(** [pos coin] is the position of [coin]. *)

val collect : t -> bool
(** [collect coin] is [true] if [coin] was successfully collected. Otherwise, it
    is [false]. [coin] cannot be collected again until it is reset. *)

val value : t -> int
(** [value coin] is the value of [coin]. *)

val reset : t -> unit
(** [reset coin] resets [coin] so that it can be collected again. *)
