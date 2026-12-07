(** Starting the agent host's sessions (SPEC §10.4): its own task's, a
    review's, an answer's, an earlier run's resumed, and stopping one; and
    feedback for a task's agent. It owns no state of its own: what waits
    is {!Waiting}'s, the sessions {!Runner}'s, the bounds {!Visit_end}'s.

    Invariants: a review or an answer starts only when it is owed, when
    its bounds allow it (Visit_end), and when the task has no session; a
    start that cannot proceed acknowledges what it was given (nothing to
    do, or it will be asked again by the follow loop) or holds it (to be
    handled again once the agent is reachable), as each says.

    At most one fiber opens a session on a task (qehtqj3c,
    {!Sessions.one_opening}), from its check that there is none to the first
    prompt queued. Another is turned away, never made to wait: what it
    brought is held, or asked for again.

    An opening may outlive its caller (416jscq6). Each function below that
    opens a session waits for it {!val-opening_wait} at most, then returns; the
    opening goes on, and still owns what it was given. If it then raises, its
    notifications are held, or the resume asked for again; what is [fatal]
    stops the host. *)

open Coalesce_core
open Coalesce_api
open V1

(** What to tell a task's agent before its next session's first prompt
    (what became of its earlier work, 76bc52rg; where its pushed work is,
    twfe5hap): [check] gives the message and what to do once it is queued
    (record it told), or nothing. [fresh]: a new session, which has no
    history, so is told whatever was told before (80f2dfbq, B4b). *)
type earlier = { check : fresh:bool -> Task_view.t -> (Shown.t * (unit -> unit)) option }

(** Tells nothing (until the host knows its mirror and forge). *)
val no_earlier : earlier

(** How long a caller waits for an opening: 30 s. Passing it loses nothing. *)
val opening_wait : float

type ctx = {
  base : Host_ctx.t;
  sw : Eio.Switch.t;  (** the host's: an opening may outlive its caller *)
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  opening_wait : float;  (** {!val-opening_wait}; shorter in tests *)
  fatal : exn -> bool;  (** what stops the host *)
  runner : Runner.t;
  sessions : Sessions.t;  (** the registry, read (Runner registers) *)
  waiting : Waiting.t;
  visit_end : Visit_end.t;
  opening : Session_open.t;
  agents : unit -> Agents.t;  (** the stack (the one cycle) *)
  poke : unit -> unit;  (** asks the sandbox reconciler for a pass *)
  push : Push_expected.t;  (** whose rounds a host will push (the reconciler refreshes it) *)
  earlier : unit -> earlier;  (** known once the workstreams' context exists (as [agents]) *)
}

type t

val create : ctx -> t

(** Feedback for the task's agent (review feedback, a failed push, a
    merge conflict, a moved head): to its own session if one is registered;
    otherwise kept until its session is resumed, which is asked for
    ({!Runner.give_feedback}). *)
val give_feedback : t -> Task_view.t -> Coalesce_core.Shown.t -> unit

(** A session on its own task, [acks] delivered by its first turn. Todo: the
    session recorded from before, if any, is cleared, the task claimed, and a
    new session prompted with the protocol; not cleared, nothing is claimed
    and [acks] are held. Not todo, with a session recorded: that one is
    resumed, as by {!resume_session}. [acks] are held, too, when a session is
    registered or being opened. *)
val start_session : t -> Id.t -> acks:string list -> unit

(** A review it owes, in the reviewed task's sandbox (hosts with
    sandboxes only). *)
val start_review_session : t -> Id.t -> acks:string list -> unit

(** An answer it owes on another's task (SPEC §10.4, Questions on others'
    tasks): a visit, or the question turned back (no sandbox here, visited
    enough, its verdict given up). *)
val start_answer_session : t -> Id.t -> acks:string list -> unit

(** Its session of an earlier run, resumed (or loaded, or a new one primed
    to read the log), [prompt] delivered first with [acks]; [None] if it
    could not be now (held, or wanted again later), also when a session is
    registered or being opened, or is not open yet after {!val-opening_wait}. *)
val resume_session : t -> Task_view.t -> prompt:Coalesce_core.Shown.t option -> acks:string list -> Sessions.session option

(** A resume asked for earlier ({!Waiting.want_resume}), its task read now:
    nothing when it is no longer this principal's, closed or gone, its
    waiting feedback dropped with it. Todo (reopened), a new session is
    started if it is ready; if not, its feedback waits for that one. *)
val resume_pending : t -> Coalesce_core.Id.t -> unit

(** A resume of the task's session, [f], unless it has one registered. What
    [f] raises is logged and the resume asked for again
    ({!Waiting.want_resume}), but for a cancellation and what is [fatal]
    (it stops the host). *)
val guarded_resume : t -> Coalesce_core.Id.t -> (unit -> unit) -> unit

(** Whether the session is the one the board names for its task, this
    principal's and open (42dfjdsj): not a visit's, nor one whose task was
    given to another since, even if it was given back. [None]: not read. *)
val rightful : t -> Sessions.session -> bool option

(** The session stopped, told why; unless it is {!rightful}, the stop being
    late: [acks] are then acknowledged. Held when that is not known, or when
    the session has ended meanwhile. *)
val stop_session : t -> Sessions.session -> reason:string -> acks:string list -> unit

(** A review of the task can still run: owed and pushed, not given up. *)
val review_runs : t -> Task_view.t -> bool
