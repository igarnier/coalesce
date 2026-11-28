(** A principal's workstreams (SPEC §10.4), over task views: the agent
    host's rule (its sandboxes) and the web UI's Agents page (what it
    shows), one definition so that the two never disagree about which
    sandbox a task is in (xmtg3j0s). Pure.

    The invariant (twfe5hap): a task's work stays in the sandbox where it
    began; the tree decides only for tasks not yet worked. Where it began
    is the task's pin: the root of the sandbox its first session was
    opened in. *)

open Coalesce_core

(** Not terminal. *)
val open_ : V1.Task_view.t -> bool

(** Where a pin is read: today's [host.workspace] field, or the typed
    value's [pin] (g028244k's model, step 3). Each caller says which, so
    that no default changes meaning under it. *)
type pin_source = Workspace_field | Hosted_pin

(** The workstreams of [me] over one pass's views: built once, from those
    views, and handed down; nothing outlives the pass. Every question about
    which sandbox a task is in goes through it, so that no caller climbs
    the parent chain for this on its own. *)
type t

val index : pin:pin_source -> me:Handle.t -> V1.Task_view.t Id.Map.t -> t

(** The views it was built from. *)
val views : t -> V1.Task_view.t Id.Map.t

(** The root whose sandbox a task is in. Another principal's task (a
    visit: a review, an answer) is its own sandbox's, wherever it sits. A
    task of [me]'s climbs from itself through [me]'s own tasks (open ones;
    for a closed task, closed ones too): the first with a pin gives the
    pin, as it is, never followed (a pinned root may pin elsewhere itself,
    its own work having begun elsewhere); otherwise the topmost reached.
    A task not in the views is its own. *)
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
    (0s9a39pm). Not one whose push waits from the host's mirror
    ([host.export_pending] at stage [Mirror], t56b6ag3): its work is out
    of the sandbox, whose volume stays. *)
val holds : t -> Id.t -> bool

(** A push to start over from the sandbox ([host.export_pending] at stage
    [sandbox]), not given up ([host.export] [failed] or [none]): beside
    no [host.export] or beside a head (g37xypk7). *)
val export_from_sandbox : V1.Task_view.t -> bool

(** [me]'s tasks whose pin is no task's id: (task, its text). Read as no
    pin (the tree decides), the one case where it would for a task already
    worked; only the host writes the field, so it is a corrupted value, for
    the caller to report. Always [[]] from [Hosted_pin], whose pin is an
    id by its type. *)
val unreadable_pins : t -> (Id.t * string) list
