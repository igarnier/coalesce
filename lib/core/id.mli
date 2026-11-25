(** Task identifiers (SPEC §3.1): 8 lowercase Crockford base32 characters,
    generated at random. *)

type t

val length : int

(** Crockford base32, lowercase (no i, l, o, u): the one alphabet of the
    task ids, the entries' key suffixes and the server's random ids
    (xmtg3j0s). *)
val alphabet : string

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

(** The one task among [ids] that [prefix] names (xmtg3j0s: one resolution
    for the server, the CLI's and the web's): an id among them ([mem]), or
    a prefix of exactly one of them. [`Ambiguous]: the ids it prefixes, in
    [ids]' order. *)
val resolve_prefix :
  mem:(t -> bool) -> t Seq.t -> string -> (t, [ `Not_found | `Ambiguous of t list ]) result
