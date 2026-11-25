(** Effective status (SPEC §3.3), derived from the stored ones: an internal
    task's from its descendants. Never stored. *)

type t = Todo | In_progress | In_review | Done | Cancelled

val to_string : t -> string

(** Every effective status, in this order (frpf4jfv): what a filter offers,
    so that a new one is offered by construction. *)
val all : t list

(** Its position in {!all}: an exhaustive match, so a new status must be
    placed (and the core test checks [all] against it). *)
val index : t -> int

(** Done or cancelled. *)
val is_terminal : t -> bool

val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
