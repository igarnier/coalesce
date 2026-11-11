(** UTC timestamps with second precision, in the canonical form
    [YYYY-MM-DDTHH:MM:SSZ]. Lexicographic order is chronological order. *)

type t

val of_string : string -> (t, string) result
val of_string_exn : string -> t
val to_string : t -> string

val make :
  year:int -> month:int -> day:int -> hour:int -> minute:int -> second:int ->
  (t, string) result

val compare : t -> t -> int
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
