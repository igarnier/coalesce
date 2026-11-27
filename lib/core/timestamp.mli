(** UTC timestamps with second precision, in the canonical form
    [YYYY-MM-DDTHH:MM:SSZ]. Lexicographic order is chronological order. *)

type t

val of_string : string -> (t, string) result
val of_string_exn : string -> t
(** A time in seconds since the epoch (the caller's clock), UTC, to the
    second: the one conversion (xmtg3j0s). *)
val of_unix_seconds : float -> t

val to_string : t -> string

(** Seconds since the epoch: for durations ([of_unix_seconds]'s inverse,
    to the second). *)
val to_unix_seconds : t -> float

val make :
  year:int -> month:int -> day:int -> hour:int -> minute:int -> second:int ->
  (t, string) result

val compare : t -> t -> int
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
