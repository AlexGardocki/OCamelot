type t
(** [t] is the type of a setting. It may be a numerical setting or a switch
    setting. A setting has a current value and a default value. *)

val switch : bool -> t
(** [switch default] is a switch setting that is on if [default] is [true].
    Otherwise, it is off. Its default is its current setting. *)

val num : int -> int -> int -> t
(** [num default min max] is a numerical setting with value [default], a minimum
    value of [min], a maximum value of [max], and a default of [default].
    Requires [min] is less than [max], and [default] is between [min] and [max]. *)

val is_on : t -> bool
(** [is_on setting] is [true] if [setting] is set to on and [false] if [setting]
    is set to off. Raises [Invalid_argument] if [setting] is not a switch
    setting. *)

val value : t -> int
(** [value setting] is the value that [setting] is set to. Raises
    [Invalid_argument] if [setting] is not a numerical setting. *)

val inc : t -> unit
(** [inc setting] increments the value of [setting] by [1], or does nothing if
    [setting] has reached its max value. Raises [Invalid_argument] if [setting]
    is not a numerical setting. *)

val dec : t -> unit
(** [dec setting] decrements the value of [setting] by [1], or does nothing if
    [setting] has reached its minimum value. Raises [Invalid_argument] if
    [setting] is not a numerical setting. *)

val turn_on : t -> unit
(** [turn_on setting] sets [setting] to on. Raises [Invalid_argument] if
    [setting] is not a switch setting. *)

val turn_off : t -> unit
(** [turn_off setting] sets [setting] to off. Raises [Invalid_argument] if
    [setting] is not a switch setting. *)

val is_switch : t -> bool
(** [is_switch setting] is [true] if [setting] is a switch setting. Otherwise,
    it is [false]. *)

val is_num : t -> bool
(** [is_num setting] is [true] if [setting] is a numerical setting. Otherwise,
    it is [false]. *)

val reset : t -> unit
(** [reset setting] resets [setting] back to its default. *)
