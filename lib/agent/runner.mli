(** The agent host's sessions at work (SPEC §10.4): registered, each run
    by its own fiber one turn at a time, ended or abandoned; the
    notifications each turn delivers acknowledged or held; the transcript
    kept; and the turns left running, awaited by an owner of their own: an
    earlier run's, and this run's whose link was lost (tdqbpbdv).

    Invariants:
    - a task has at most one registered session: {!register} and
      {!open_and_register} raise {!Sessions.Already_registered} for a
      second (the per-notification guard then holds that notification);
      only Runner adds and removes;
    - a registered session has exactly one fiber running its turns (forked
      by {!register}, nowhere else);
    - every notification handed to a session is acknowledged or held once:
      a turn the agent ended or that failed acknowledges what it delivered,
      one whose agent went holds it, and one left running does either, by
      how it ends; an abandoned session holds what it held; a closed one
      acknowledges what was still queued;
    - feedback handed to a task's own session is in a turn the agent ended
      or that failed, or in one left running whose response came, or is put
      back to wait for the next one (zjpf72g9);
    - a session's saved state exists while it is registered, and is gone
      once it is forgotten, unless its agent went with something
      undelivered: kept then for its resume ([prompted]), until that, or
      {!drop_kept} (its resume dropped, or its task over or another's); or
      its link alone was lost, in a turn: kept with that turn's prompt;
    - only a turn the agent ended counts against a visit (Visit_end);
    - a turn left running ends by exactly one of its response
      ({!on_stale}), its agent gone ({!end_stale}; not its link lost alone,
      fgrk1yre), or its owner (its agent idle, or the timer), and its saved
      prompt is then cleared unless a session took it over.
    The first is checked at run time (Sessions.add); the others hold by the
    code's structure. *)

open Coalesce_core
open Coalesce_api
open V1

type ctx = {
  base : Host_ctx.t;
  sw : Eio.Switch.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  sessions : Sessions.t;  (** the registry: only Runner adds and removes *)
  state : Host_state.t;  (** the saved state: Runner writes it (and Permissions, a request's id) *)
  delivery : Delivery.t;
  opening : Session_open.t;
  visit_end : Visit_end.t;
  agents : unit -> Agents.t;  (** the stack (the one cycle: built after the host, read when needed) *)
  model : unit -> string option;  (** the profile's model now *)
  poke : unit -> unit;  (** asks the sandbox reconciler for a pass *)
  waiting : Waiting.t;  (** what waits for a task's session: its feedback, taken at its registration, put back if not delivered; its resume *)
  turn_ended : unit -> unit;  (** a turn over: the shadow asked for a pass (7a) *)
  awaits : float * float;
      (** a turn left running: how long it is awaited while its agent is not
          known to be in a turn, and how often that is looked at *)
  lead : fresh:bool -> root:Id.t option -> Id.t -> ((Shown.t * (unit -> unit)) option, string) result;
      (** what leads a task's prompt ({!Sessions.type-lead}), made as it goes, for
          the sandbox of [root], and what to do once the agent has taken it;
          [Error]: it cannot be told now, and the prompt is held *)
}

type t

val create : ctx -> t

(** {1 Notifications} *)

val ack : t -> string list -> unit

(** Held, to be handled again later (the retry loop). *)
val hold : t -> string -> unit

(** The retry loop, now (or as soon as it is done with its round). *)
val wake_retry : t -> unit

(** {1 Sessions} *)

(** A prompt queued for the session's next turn. If the session has ended
    since it was looked up (no longer the one registered, b33sn9wx), the
    item is kept as one it did not deliver: its notifications held, its
    feedback given again ({!give_feedback}). *)
val enqueue : t -> Sessions.session -> Sessions.item -> unit

(** Feedback for a task's agent: [`Queued] on the task's own session, if it
    is registered; else it [`Waits] for the next one, and a resume is asked
    for. *)
val give_feedback : t -> Id.t -> Shown.t -> [ `Queued | `Waits ]

(** A session registered (raising {!Sessions.Already_registered} if the
    task has one) and its fiber started (one turn at a time); its
    saved state recorded; the profile's model applied. [first], its first
    prompt, is at the head of its queue as soon as it is registered, then the
    feedback waiting for its task: what others queue comes behind (bn0saf2x).
    [None]: nothing to tell it now, or it is in a turn left running.
    [transcript] continues an earlier one. *)
val register :
  ?round:int ->
  kind:Sessions.kind ->
  ?tools:Sessions.tools ->
  t ->
  Sessions.link ->
  Id.t ->
  string ->
  transcript:string ->
  first:Sessions.item option ->
  Sessions.session

(** A new session of [kind] opened (Session_open, with that kind's tools)
    and registered, in one step; or why session/new failed. [round]: a
    review's, the one its verdict is owed on. *)
val open_and_register :
  ?round:int ->
  kind:Sessions.kind ->
  t ->
  Sessions.link ->
  Id.t ->
  cwd:string ->
  transcript:string ->
  first:Sessions.item option ->
  (Sessions.session, Session_open.failure) result

(** The profile's model on the session, if the agent offers the choice and
    it differs (from its next turn). *)
val apply_model : t -> Sessions.session -> unit

(** {1 The saved state (read)} *)

val saved : t -> Id.t -> Host_state.agent_state option

(** {!Host_state.dropped}. *)
val dropped : t -> Id.t -> session:string -> bool

val saved_tasks : t -> Id.t list

(** {!Host_state.drop_kept}. *)
val drop_kept : t -> Id.t -> unit

(** {1 The turns left running}

    By an earlier run of the host, or by this one on a link lost since. *)

(** How such a turn ended: its response came; it was lost
    (its agent gone, or given up); or its agent is idle and no response
    came, so none will (p313z66r). *)
type earlier_end = [ `Response | `Lost | `Idle ]

(** At start: each turn the saved state has in flight, awaited by an owner of
    its own, as one whose link is lost is from then on. The owner asks for its
    link, looks now and then (the link asked for again if there is none)
    whether its agent is idle ({!Agents.t}'s [idle], twice in a row), and gives
    the turn up in the end ([awaits]). *)
val await_earlier_turns : t -> unit

(** What such a turn of [task] delivered, kept from the inbox while its
    session was to be resumed after an idle agent: handled again from now.
    Nothing while the turn is awaited or the resume still to come. *)
val release_delivered : t -> Id.t -> unit

(** The response to such a turn, come as a stale one on the link to [root]'s
    sandbox: the notifications of the task whose turn it was acknowledged.
    Ended otherwise, what this run told it is told again. *)
val on_stale : t -> root:Id.t -> Yojson.Safe.t -> Yojson.Safe.t -> unit

(** Such a turn of [task]: ended, its agent gone. Never for a link lost
    alone, its agent perhaps still in it (fgrk1yre). *)
val end_stale : t -> Id.t -> unit

(** The agent of [task] is gone, whatever turn it was in: its permission
    question closed, if it is ours and open ([why], in its note), then such a
    turn of it ended. *)
val agent_gone : t -> Id.t -> why:string -> unit

(** A link is over ({!Sessions.link_gone} already said so): its sessions'
    requests released, their agent gone ({!agent_gone}) unless the link was
    only lost, with that of every such turn on its channel; and its sessions
    woken, to end. *)
val link_ended : t -> Sessions.link -> Sessions.ending -> unit

(** Such a turn of [task], if any, until it ends. *)
val stale_turn : t -> Id.t -> earlier_end Eio.Promise.t option

(** Such a turn in the workstream of [root], still awaited. *)
val stale_turn_in : t -> root_of:(Id.t -> Id.t) -> Id.t -> bool

(** Any such turn still awaited, wherever it is. *)
val any_stale_turn : t -> bool
