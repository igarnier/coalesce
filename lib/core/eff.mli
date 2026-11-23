(** Effective status (SPEC §3.3), derived from the stored ones: an internal
    task's from its descendants. Never stored. *)

type t = Todo | In_progress | In_review | Done | Cancelled

val to_string : t -> string

(** Done or cancelled. *)
val is_terminal : t -> bool

val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
