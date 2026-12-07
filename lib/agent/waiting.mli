(** Waiting: what waits for a task's session (SPEC §10.4): feedback for its agent
    (review feedback, a failed push, a merge conflict, a moved head), and
    the sessions of an earlier run waiting for their agent to be
    reachable. Kept here, read and taken through these functions only. *)

open Coalesce_core

type t

val create : unit -> t

(** Feedback for the task's agent, added to what already waits. *)
val add : t -> Id.t -> Shown.t -> unit

(** What waits for the task's session, taken (given to it). *)
val take : t -> Id.t -> Shown.t option

(** What was taken and could not be given after all (its agent went): put
    back before what was added since. *)
val put_back : t -> Id.t -> Shown.t -> unit

(** The tasks with feedback waiting. *)
val waiting : t -> Id.t list

(** The task's session (of an earlier run, or one feedback waits for) to
    be resumed once its agent is reachable. The task alone: it is read
    again then ({!Starts.resume_pending}). *)
val want_resume : t -> Id.t -> unit

(** Whether it is among those still to resume. *)
val resume_wanted : t -> Id.t -> bool

(** Those, taken. *)
val take_resumes : t -> Id.t list

(** The task has no agent to resume it now: whether that is new since it was
    last {!reached}, to say it once (a question can wait for days). *)
val unreachable : t -> Id.t -> bool

(** It has one, or is dropped. *)
val reached : t -> Id.t -> unit
