(** Principal handles (SPEC §1.1): [[a-z][a-z0-9-]{1,31}]. *)

type t

val of_string : string -> (t, string) result
val of_string_exn : string -> t
val to_string : t -> string
val compare : t -> t -> int
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit

val is_handle_char : char -> bool
(** Characters allowed after the first one. *)

module Set : Set.S with type elt = t
module Map : Map.S with type key = t
