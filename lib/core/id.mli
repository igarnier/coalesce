(** Task identifiers (SPEC §3.1): 8 lowercase Crockford base32 characters,
    generated at random. *)

type t

val length : int

val of_string : string -> (t, string) result
val of_string_exn : string -> t
val to_string : t -> string

val generate : Random.State.t -> t

val is_valid_prefix : string -> bool
(** [is_valid_prefix p] holds when [p] could be a prefix of some id. *)

val has_prefix : prefix:string -> t -> bool

val compare : t -> t -> int
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit

module Set : Set.S with type elt = t
module Map : Map.S with type key = t
