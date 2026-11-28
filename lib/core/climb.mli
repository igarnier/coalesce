(** Today's rule's climb (SPEC §10.4), one definition for its two users:
    Workstreams, which says which sandbox a task is in (the host, the web
    UI), and core's check of which tasks may hold a sandbox's mark (O14).
    So that the two never disagree about where a slot's root is
    (xmtg3j0s). *)

(** Not terminal: the one meaning of "open" in the climb. *)
val open_ : Eff.t -> bool

(** Whether a climb that started at a task of [owner]'s ([start_open]: that
    task open) goes on from a task to its parent: the parent is [owner]'s
    too, and open, or the climb started at a closed task (its export, kept
    for it). Otherwise it stops: the task reached is the root. *)
val continues : owner:Handle.t -> start_open:bool -> parent_owner:Handle.t -> parent_open:bool -> bool

(** A task as the climb reads it. *)
type node = { owner : Handle.t; open_ : bool; parent : Id.t option; pin : Id.t option }

(** The root whose sandbox a task is in by today's rule, climbing as its
    owner: from the task through {!continues}'s parents, the first pin met
    given as it is (never followed); otherwise the topmost reached. A task
    [find] does not know is its own root. *)
val root : find:(Id.t -> node option) -> Id.t -> Id.t
