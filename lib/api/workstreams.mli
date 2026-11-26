(** A principal's workstreams (SPEC §10.4), over task views: the agent
    host's rule (its sandboxes) and the web UI's Agents page (what it
    shows), one definition so that the two never disagree about which
    sandbox a task is in (xmtg3j0s). Pure.

    The invariant (twfe5hap): a task's work stays in the sandbox where it
    began; the tree decides only for tasks not yet worked. Where it began
    is the task's pin, [host.workspace]: the root of the sandbox its first
    session was opened in. *)

open Coalesce_core

(** Not terminal. *)
val open_ : V1.Task_view.t -> bool

(** The workstreams of [me] over one pass's views: built once, from those
    views, and handed down; nothing outlives the pass. Every question about
    which sandbox a task is in goes through it, so that no caller climbs
    the parent chain for this on its own. *)
type t

val index : me:Handle.t -> V1.Task_view.t Id.Map.t -> t

(** The views it was built from. *)
val views : t -> V1.Task_view.t Id.Map.t

(** The root whose sandbox a task is in. Another principal's task (a
    visit: a review, an answer) is its own sandbox's, wherever it sits. A
    task of [me]'s climbs from itself through [me]'s own tasks (open ones;
    for a closed task, closed ones too): the first with a pin gives the
    pin, as it is (pins do not chain); otherwise the topmost reached. A
    task not in the views is its own. *)
val root_of : t -> Id.t -> Id.t

(** The open workstreams: each root with its members ([me]'s open tasks
    whose root it is), roots in id order, members in id order with the
    root first when it is one. A root named by a pin may be done, deleted
    or another's: it is listed all the same while it has members. *)
val list : t -> (Id.t * V1.Task_view.t list) list

(** [me]'s open tasks whose root is [r]. *)
val members : t -> Id.t -> V1.Task_view.t list

(** Whether some done task of [me]'s whose root is [r] has no
    [host.export]: work to export from [r]'s sandbox, kept for it
    (0s9a39pm). *)
val holds : t -> Id.t -> bool

(** Pins that break the rule that a pin names a root (a task of [me]'s
    named by a pin pins itself, if at all): (task, its pin). Read as they
    are, never climbed twice; for the caller to report. *)
val broken_pins : t -> (Id.t * Id.t) list
