(** The agent's permission requests (SPEC §10.4, Permissions): the host's
    own tools allowed, then the policy; asked as a question on the task,
    once (a request the relay resends finds its question open, or already
    answered), the answer matched back to an option. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

(** The tool-call policy, as the operator's ceilings left it: made only
    by {!Ceiling.permissions} (d1pma4vc), so that an answer or a profile's
    field cannot be taken for it. *)
type policy = Ceiling.policy

type t = {
  client : C.t;
  poster : C.As_host.t;  (** the host's own entry writes, marked as its (SPEC §5.1) *)
  project : string;
  me : Principal.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  sessions : Sessions.t;
  state : Host_state.t;
  policy : unit -> policy;  (** the policy now (the profile can change it) *)
  log : string -> unit;
}

(** The rule that lets a tool call through without a question (84jyqfmf
    §2.2): a tool of the host's own server for that session, as the
    adapter reports it, <server> being the name the host gave the session's
    server ([tools]: none from the agent's own configuration can have it),
    <tool> one that server has. The rule is the session's agent's
    ([Sessions.own_tools]), never the other's:
    - [By_title]: the request's own kind is "other" and its own title is
      exactly [mcp__<server>__<tool>];
    - [By_start] (ye1r8bv2): the call's start, unchanged since
      ({!Acp.permission}'s [start]), has kind "other", [effect_kind] "tool"
      and [tool_name] exactly [mcp_<server>.<tool>]. Vibe's own tools, such
      as [search_tool_functions], have that kind and [effect_kind] too.

    Never a shell command (titled by the command itself, of kind
    "execute"). *)
val own_tool : Sessions.own_tools -> (string * Coalesce_mcp.Mcp.t) option -> Acp.permission -> bool

(** {1 The question's end (5cwtj0p0)}

    The invariant (SPEC §10.4 Permissions): a permission question this
    host posted is open only while a request can still be answered through
    it: its session waits on it, or (a sandboxed host) the relay may
    resend the request to the next attach. Its final ends close it with a
    note: the session stopped ([Starts.stop_session]: the task reassigned;
    a cancelled or done task's question the server closes), or failed on a
    live link (its agent was answered cancelled), the agent's exit (an
    attach ending [Exited]), a new session's start on the task (the old
    request cannot come back into it), and a local host's start (no relay:
    a local agent's requests are never resent). A lost link, and a session
    left on a dead link (a sandbox suspended or stopped), are not: the
    question stays open.

    Decided by the board, not by the host's memory: whatever ended the wait
    first, in this run or an earlier one, the task's open question is read
    and closed if it is ours, but never a question a live session of this
    host awaits (coalesce-e8 on d298f8c: a newer session's, on the same
    task, has the same author and text). *)

(** The first line of a permission question's body. The question is
    recognised by its text: this one constant, which the question's post
    and {!is_ours} share; a change to the body's first line is a change to
    this rule. *)
val intro : string

(** What the request would run, as the question shows it after {!intro}: whole,
    or said to be too long or not known, with the tool call's id. *)
val shown : Tool_calls.what -> string

(** A permission question this host posted ([me]: its principal): a
    [question], marked as a host's ([via_host], set only by the server),
    by [me] (another principal's host's question is not ours, on a task
    now ours or not), with choices (the host's one other question, a pull
    request closed, has none), its body starting with {!intro}. *)
val is_ours : me:Handle.t -> Entry.t -> bool

(** If [task]'s open question is ours ({!is_ours}) and no live session
    of this host may await it ({!Sessions.may_await}: a newer session's
    question, or one being posted, is left open), close it with a note
    saying [why] (a host's note, resolving it); otherwise nothing. Under
    the task's question lock ({!Sessions.with_question_lock}) from its read
    to its note, so a question posted meanwhile is never the one closed.
    A failure is logged. Called again, it finds the question closed: one
    note. *)
val close_if_ours : Host_ctx.t -> sessions:Sessions.t -> Id.t -> why:string -> unit

(** After a question's post (outside the question lock): if its wait has
    already ended for good ([Ended {final = true}], the end coming while
    the post was in flight, when the question's entry was not known), close
    it ({!close_if_ours}); otherwise nothing. *)
val close_if_ended : Host_ctx.t -> sessions:Sessions.t -> Id.t -> Sessions.answer Eio.Promise.t -> unit

(** {1 Which question a reply answers (ymjr1x7s)} *)

(** [entry] of a task's [log], the one a notification names, as a reply: with
    the question it answers, the latest asked before it. [None]: not in the
    log. *)
val reply_in : Entry.logged list -> entry:Entry.Key.t -> closed:bool -> Sessions.reply option

(** The first reply to [question] in [log] by one of those it was [asked]
    of, before any other question: how an earlier run's question was
    answered. *)
val answer_after : Entry.logged list -> question:Entry.Key.t -> asked:Handle.Set.t -> Sessions.reply option

(** The reply answers [question], the host's own: by one of those it was
    [asked] of, to that very entry, marked as the host's ([via_host], SPEC
    §5.1). A reply by anyone else, or to any other question (one its agent
    asked, or one asked since), does not. *)
val answers : question:Entry.Key.t -> asked:Handle.Set.t -> Sessions.reply -> bool

(** The option chosen for the request from session [sid] on connection
    [conn] ([None]: no answer, the request is abandoned). [task] is the
    workstream's root when the request comes through a sandbox's link: a
    request replayed before its session is registered again waits a while
    for it. With [`Ask], blocks until the question is answered. *)
val ask : ?task:Id.t -> t -> conn:string -> sid:string -> Acp.permission -> string option
