(** Calendar dates [YYYY-MM-DD] (used for [due]). *)

type t

val of_string : string -> (t, string) result
val of_string_exn : string -> t
val to_string : t -> string
val valid_ymd : year:int -> month:int -> day:int -> bool
val compare : t -> t -> int
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
