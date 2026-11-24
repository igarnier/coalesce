(** The end of a visit (SPEC §10.4, Reviews; Questions on others' tasks),
    over the bounds it owns ({!Visits}, written nowhere else).

    Invariants: a visit's turn the agent ended with what it owes still
    owed gets one more prompt, then the visit is ended; the host says so
    (an answer turned back to its asker, a review's note) within
    {!Visits.max_said} posts per thing owed; a thing owed is given up only
    once that was said (or said enough). *)

open Coalesce_api
open V1

type t

val create : Host_ctx.t -> t

(** Whether a visit may start for it (not given up; for a question, fewer
    than {!Visits.max_starts} visits). *)
val may_start : t -> Visits.owed -> bool

val started : t -> Visits.owed -> unit
val given_up : t -> Visits.owed -> bool

(** Says that a visit ended without what it owed: an answer turned back to
    its asker by a message ([local]: the host runs no sandboxes, so it
    does not answer at all), a review's note ([local]: no review either,
    asked again next round). [true] once said (or said
    enough), and then given up; [false] if the post failed. *)
val say_given_up : ?local:bool -> t -> Visits.owed -> bool

(** A review waiting for its round's push (e576j2md): said on the task,
    to the owner's sponsor (or the owner, without one), in a message marked
    as this host's and naming the round; [true] once said, now or before
    (found in the task's log, by any reviewer's host: once a round, not
    once a reviewer, and not again after a restart); [false] if the post
    failed. *)
val say_push_awaited : t -> Task_view.t -> bool

(** A visit's turn ended, the agent's, with [owed] still owed on [v]: one
    more prompt to give it ([`Prompt], which the turn loop queues: only
    Runner puts anything on a session's queue), or the visit given up and
    said, a question waiting there turned back with a verdict ([`End]:
    the session ends). *)
val unfinished : t -> Task_view.t -> Visits.owed -> [ `Prompt of Coalesce_core.Shown.t | `End ]
