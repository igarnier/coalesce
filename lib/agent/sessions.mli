(** The agent host's sessions (SPEC §10.4): one per task at most, each on
    a link to an agent; the registry only (who is registered, lookups).
    What runs them is the host's. *)

open Coalesce_core

(** Whether an item's prompt is led by what became of the task's earlier work
    (76bc52rg) and where its pushed work is (twfe5hap). Only asked for here: it
    is made as the prompt goes, once the branches owed are in its sandbox
    (rtfvdnq5), once for the prompt. [fresh]: a new session, or one never
    prompted, which has no history, so is told whatever was told before
    (80f2dfbq, B4b). *)
type lead = Not_led | Led of { fresh : bool }

type item = {
  text : Shown.t;
  acks : string list;  (** the notifications it delivers *)
  feedback : Shown.t option;
      (** the feedback in [text], if any: put back ({!Waiting}) if the item is not delivered (zjpf72g9) *)
  close : bool;  (** the session ends after it *)
  lead : lead;
}

val item : ?acks:string list -> ?feedback:Shown.t -> ?close:bool -> ?lead:lead -> Shown.t -> item

(** How a link ended, as far as its agent goes: it exited; it is there no
    more without having said so (another runs in its place, its sandbox was
    removed); or only the link is known to be over, and the agent may still
    run, in its turn (fgrk1yre). *)
type ending = Exited | Gone | Lost

(** How the host knows a permission request for one of its own tools (SPEC
    §10.4, Permissions), by the agent at the link's end, as the host knows it
    (ye1r8bv2), never by what the request looks like: [By_title], the
    request's own title and kind (Claude's); [By_start], the start of the
    call it names ({!Acp.permission}'s [start]: Vibe's, whose requests name
    only the call). *)
type own_tools = By_title | By_start

(* A connection to an agent process: the one local agent (shared by every
   session), or a task's agent in its sandbox (one per task). *)
type link = private {
  conn : string;
      (** identifies the connection: the relay's channel, or a random id for
          a local agent; in the idempotency keys of tool calls (§9.2) *)
  acp : Acp.t;
  load_session : bool;  (** the agent supports session/load *)
  resume_session : bool;  (** the agent supports session/resume (preferred: no replay) *)
  mcp_mode : [ `Acp | `Http of string | `None ];
      (** how sessions reach the coalesce tools: MCP over ACP, HTTP at this
          base URL, or not at all *)
  mutable alive : bool;
  ended : ending Eio.Promise.t;  (** once not [alive], how it ended; never for a local agent's, which ends with the host *)
  ended_as : ending Eio.Promise.u;
  root : Id.t option;  (** with sandboxes: the workstream root whose sandbox this is *)
  confined : bool;
      (** in a sandbox whose egress is an allow-list (abscind's
          "allowlist"): nothing leaves it but through the host, so its tool
          calls need no approval under [`Auto] *)
  own_tools : own_tools;
      (** [By_start] for a sandbox whose control plane says it runs Vibe;
          [By_title] otherwise, a local agent's included: its command says
          nothing the host can trust of which agent it is *)
}

(** A session on one of its own tasks; reviewing someone else's (SPEC
    §10.4, Reviews: the review tools); or answering a question asked of it
    on someone else's (Questions on others' tasks: read and post only). *)
(** A session's coalesce tools: their server, with the name the session
    knows it by. *)
type tools = string * Coalesce_mcp.Mcp.t

type kind = Own | Review | Answer

(** Its toolset ({!Coalesce_mcp.Tools.mode}): one per kind, so that a
    session of a kind has that kind's tools. *)
val mode_of_kind : kind -> Coalesce_mcp.Tools.mode

(** Where a session's agent is: between turns; in a turn this host started,
    delivering those items ([taken]: whether the agent took it, settled
    once); in a turn left running, started by an earlier run of the host or
    on an earlier link (its response comes as stale). *)
type turn = Idle | In_turn of { items : item list; taken : bool Eio.Promise.u } | Stale

(** A reply to a permission question: its body, whether it closed the
    question, and the question it answers (the latest asked before it in
    the log; [None] if none). *)
type reply = { author : Handle.t; body : string; closed : bool; question : Entry.logged option }

(** A session's transcript: what was said, bounded (hyvyfy85). *)
module Transcript : sig
  type t

  (** What of a transcript is saved, at most (its end). *)
  val max : int

  val create : string -> t

  (** Append; it keeps at most twice {!max}, cut from its start at a
      character (marked "…"). *)
  val add : t -> string -> unit

  val contents : t -> string
end

(** How a permission's wait ends: a reply, or the end of the wait without
    one. [final]: the request cannot come back (the session ended for
    good: stopped, failed, its agent exited, SPEC §10.4 Permissions), so
    the host closes the question; otherwise (the link lost, the relay may
    resend it to the next host) the question stays open. *)
type answer = Replied of reply | Ended of { final : bool }

(** A permission question's answer, awaited: the resolver, and the
    question (its entry) and whom it was put to, once posted (the promise
    is made before, so that no early answer is missed). *)
type pending = { answer : answer Eio.Promise.u; mutable question : Entry.Key.t option; mutable asked : Handle.Set.t option }

type session = private {
  task : Id.t;
  sid : string;
  link : link;
  kind : kind;
  round : int option;
      (** a review's: the round it was started for, which its tools send with
          its verdict (4dpmaecz). None for the other kinds. A turn left
          running has no session: its tools have the round its sandbox is
          for (s1f4mb1t) *)
  tools : tools option;
      (** the name its coalesce tools' server was given for it, and that
          server (84jyqfmf §2.2); none without MCP *)
  queue : item Eio.Stream.t;
  transcript : Transcript.t;
  mutable turn : turn;
  asking : Eio.Mutex.t;  (** one permission question at a time (it holds one open question): a
      second request waits for the first (84jyqfmf §2.3) *)
  mutable pending : pending option;  (** the permission question waiting for its answer *)
      (** changed only by the transitions below (a turn's notifications,
          until acknowledged, are held if the session fails: 84jyqfmf §2.7) *)
}

type t

val create : log:(string -> unit) -> t

(** {1 Links and sessions} *)

val make_link :
  conn:string ->
  acp:Acp.t ->
  load_session:bool ->
  resume_session:bool ->
  mcp_mode:[ `Acp | `Http of string | `None ] ->
  root:Id.t option ->
  confined:bool ->
  own_tools:own_tools ->
  link

(** The link is over, for good, and how. *)
val link_gone : link -> ending -> unit

(** A new session, idle, its transcript so far given. *)
val make_session :
  ?round:int -> task:Id.t -> sid:string -> link:link -> kind:kind -> tools:tools option -> transcript:string -> unit -> session

(** {1 Turns}

    Each transition checked from the state it starts from (said in the log
    when it is not the expected one). *)

(** Idle → in a turn, delivering those items; resolved once it is known
    whether the agent took it ({!took}, {!not_taken}). *)
val begin_turn : t -> session -> item list -> bool Eio.Promise.t

(** Evidence that the agent took the turn this run started: an update of
    its own work, or its response. Nothing if that is settled already, or
    in no such turn. It never blocks. *)
val took : session -> unit

(** The turn failed, or its agent went: not taken, unless {!took} came
    before. *)
val not_taken : session -> unit

(** Idle → in a turn left running. *)
val begin_stale : t -> session -> unit

(** In a turn this run started → in a turn left running, its link lost: the
    items it was delivering, no longer the session's. Not taken, unless
    {!took} came before. *)
val leave_turn : t -> session -> item list

(** Back to idle: the items the turn was delivering (none for a turn left
    running). *)
val end_turn : session -> item list

(** In a turn, started on its link or left running. *)
val in_turn : session -> bool

(** {1 Its permission question} *)

(** One at a time: [f] under the session's lock. *)
val permission_lock : session -> (unit -> 'a) -> 'a

(** A question asked: its answer, when it comes, or the wait's end. *)
val await_permission : t -> session -> answer Eio.Promise.t

(** Whom the question waiting was put to: from then on, only their replies
    reach it. *)
val permission_asked : session -> question:Entry.Key.t -> Handle.Set.t -> unit

(** The answer, to the question waiting (if any): [false] if none waits,
    or the reply is by someone it was not put to (then it still waits). *)
val resolve_permission : session -> answer -> bool

(** No longer waiting (answered otherwise, or not asked after all). *)
val clear_permission : session -> unit



val awaiting_permission : session -> bool

(** Whether a registered session on [task] may await the question [key]:
    its permission question is that entry, or its pending has no entry yet
    and so may be that one: its question is being posted, or an earlier
    run's open question is about to be awaited again (a resent request).
    Such a question is live: never closed as dead (5cwtj0p0, coalesce-e8
    on d298f8c). Every pending ends, by {!resolve_permission} or
    {!clear_permission} (Permissions.ask clears it whatever ends it), so
    none counts as awaited for ever. *)
val may_await : t -> task:Id.t -> Entry.Key.t -> bool

(** [f] under [task]'s permission-question lock (5cwtj0p0): held by a
    question's post until its entry is recorded on the pending
    ({!permission_asked}), and by a closing ([Permissions.close_if_ours])
    from its read of the board to its note, so that a closing never
    resolves a question being posted. Never held across a call to
    [Permissions.close_if_ours], which takes it (an Eio mutex is not
    re-entrant: a nested take would block the fiber for good). *)
val with_question_lock : t -> Id.t -> (unit -> 'a) -> 'a

(** A session is being opened on [task] ({!one_opening}). It may be
    registered already, its model being set. *)
val being_opened : t -> Id.t -> bool

(** The opening on [task], if any, marked as asked for: someone has something
    for that session, and comes back later. What it has is held first, with no
    yield since it saw the opening. *)
val ask_opening : t -> Id.t -> unit

(** [f], which may open a session on [task], with whether it was asked for
    meanwhile ({!ask_opening}). One at a time (qehtqj3c): a session opened
    twice would be refused by {!add} only once the agent has it and the board
    names it. The caller has looked, with no yield since: it raises
    [Invalid_argument] if one is being opened. Never a wait: the opening of a
    session has no deadline. *)
val one_opening : t -> Id.t -> (unit -> 'a) -> 'a * bool

(** {1 The registry} *)

(** Raised by {!add} for a second session on a task. *)
exception Already_registered of Id.t

(** Register a session. One per task, enforced: a second session on a
    task raises {!Already_registered} (logged), the first left as it is. *)
val add : t -> session -> unit

(** Forget that very session: whether it was the one registered for its
    task (if another is by then, it is kept, said in the log, and what is
    kept by task is that other one's). *)
val remove : t -> session -> bool

val find : t -> Id.t -> session option
val mem : t -> Id.t -> bool

(** By its link's connection and its ACP session id. *)
val find_sid : t -> conn:string -> sid:string -> session option

val iter : t -> (session -> unit) -> unit
val exists : t -> (session -> bool) -> bool
