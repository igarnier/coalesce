(** Starting the agent host's sessions (SPEC §10.4): its own task's, a
    review's, an answer's, an earlier run's resumed, and stopping one; and
    feedback for a task's agent. It owns no state of its own: what waits
    is {!Waiting}'s, the sessions {!Runner}'s, the bounds {!Visit_end}'s.

    Invariants: a review or an answer starts only when it is owed, when
    its bounds allow it (Visit_end), and when the task has no session; a
    start that cannot proceed acknowledges what it was given (nothing to
    do, or it will be asked again by the follow loop) or holds it (to be
    handled again once the agent is reachable), as each says. *)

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

type ctx = {
  base : Host_ctx.t;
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
    merge conflict, a moved head): to its live session at once; otherwise
    kept until its session is resumed, which is asked for. *)
val give_feedback : t -> Task_view.t -> Coalesce_core.Shown.t -> unit

(** The task's pin (twfe5hap): [root], the root of the sandbox its session
    is opened in, written if the task has none ([None]: a local agent, no
    sandbox). [false] when the write failed: the session is then not
    started, nor prompted, and what it was given waits for the next try. *)
val pin : Host_ctx.t -> Task_view.t -> root:Id.t option -> bool

(** A session on its own task: claimed if still todo, then prompted with
    the protocol; [acks] delivered by that first turn. *)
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
    could not be now (held, or wanted again later). *)
val resume_session : t -> Task_view.t -> prompt:Coalesce_core.Shown.t option -> acks:string list -> Sessions.session option

(** The session stopped, told why. *)
val stop_session : t -> Sessions.session -> reason:string -> acks:string list -> unit

(** A review of the task can still run: owed and pushed, not given up. *)
val review_runs : t -> Task_view.t -> bool
