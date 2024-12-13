type t
(** [t] is the type of a powerup. It stores the position, species, and whether
    it has been collected. *)

val init : Point.t -> string -> t
(** [init pos species_str] is a powerup of species [species_str] with position
    [pos]. If [species_str] is a number, the powerup is a coin with value
    [string_of_int species_str]. Raises
    [Failure "Powerup.init: invalid species"] if [species_str] does not
    correspond to any species. *)

val pos : t -> Point.t
(** [pos powerup] is the position of [powerup]. *)

val species : t -> string
(** [species powerup] is the species of [powerup]. *)

val value : t -> int
(** [value coin] is the value of [coin]. Raises
    [Failure "Powerup.value: invalid species"] if [species coin <> "Coin"]. *)

val to_string : t -> string
(** [to_string powerup] is a string representation of [powerup]. *)

val string_rep : t -> string
(** [string_rep powerup] is a string to be displayed onto the terminal to
    represent [powerup]. *)

val collect : t -> bool
(** [collect powerup] collects [powerup]. It is [true] if [powerup] was
    successfully collected, and [false] otherwise. [powerup] cannot be collected
    again until it is reset. *)

val reset : t -> unit
(** [reset powerup] resets [powerup] so that it can be collected again. *)
