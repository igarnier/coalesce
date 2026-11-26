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
    adapter reports it: of kind "other", titled exactly
    [mcp__<server>__<tool>], <server> the name the host gave the session's
    server ([tools]: none from the agent's own configuration can have it),
    <tool> one that server has. Never a shell command (titled by the
    command itself). *)
val own_tool : (string * Coalesce_mcp.Mcp.t) option -> Acp.permission -> bool

(** {1 Which question a reply answers (ymjr1x7s)} *)

(** [author]'s latest entry in a task's [log], as a reply: with the question
    it answers, the latest asked before it. *)
val reply_in : Entry.logged list -> author:string -> closed:bool -> Sessions.reply option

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
