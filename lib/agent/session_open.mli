(** Opening an agent session (SPEC §10.4, §10.5): the coalesce tools'
    servers it is given (one per task, by serverId or URL secret, owned
    here and nowhere else), the session/new itself, and the tool calls
    served from those servers.

    Invariants: a session of a kind has that kind's tools
    ({!Sessions.mode_of_kind}); only a session on one of its own tasks
    ([Own]) is recorded on the task (its typed [session], B5b). *)

open Coalesce_core

type ctx = {
  base : Host_ctx.t;  (** client, project, principal, log *)
  session_kind : Id.t -> Sessions.kind option;  (** the kind of the task's live session, if any *)
  verdict_given : Id.t -> approve:bool -> string -> unit;  (** an agent's verdict, said on the pull request too *)
  opened : Id.t -> channel:string -> session:string -> unit;
      (** a session just opened, before the board records it: the host's
          saved state ([Host_state.opened], e9qa1d9t) *)
}

type t

val create : ctx -> t

(** The kind of session a task would have when nobody says (an earlier
    run's sessions, registered again as their agent is reached): its live
    session's; else from the task, failing closed (its own, [Own]; a
    verdict owed there, [Review]; anything else or unreadable, [Answer],
    the fewest tools). *)
val kind_of : t -> Id.t -> Sessions.kind

(** The task's tools registered for the agent on [conn], under its serverId (MCP over ACP), before
    its agent is reached: a relay replays the agent's unanswered tool calls
    as soon as a host attaches. [round], here and below: a review's, sent with
    its verdict ([Sessions.session]'s). *)
val register : ?round:int -> kind:Sessions.kind -> t -> conn:string -> Id.t -> unit

val registered : t -> conn:string -> Id.t -> Coalesce_mcp.Mcp.t option

(** The declarations of the task's server for session/new, /load and
    /resume (an "acp" server, or one at a secret local URL), and the
    server with the name the session was given. *)
val declare :
  ?round:int -> kind:Sessions.kind -> t -> Sessions.link -> Id.t -> Yojson.Safe.t list * Sessions.tools option

(** Why a session was not opened, or not reopened (17sz80q9):
    - [Gone]: its agent went meanwhile (its sandbox suspended or stopped, its
      channel lost). As no agent at all: what was to be told to the session
      is kept for the next one;
    - [Refused]: the agent answered an error, or something unusable. What was
      to be told is let go, or a session refused every time would be tried
      for ever. *)
type failure = Gone | Refused

(** A new ACP session for the task, of that kind: its id and its tools'
    server; or why session/new failed (logged). *)
val open_session :
  ?round:int -> kind:Sessions.kind -> t -> Sessions.link -> Id.t -> cwd:string -> (string * Sessions.tools option, failure) result

(** A session request's failure, logged and told apart; what is not a
    request's failure is raised. *)
val failed : t -> Id.t -> string -> exn -> failure

(** A server by its URL's secret (MCP over HTTP). *)
val find : t -> string -> Coalesce_mcp.Mcp.t option

(** A tool call over ACP to one of these servers, keyed for idempotency by
    the connection, the server and the request (SPEC §9.2). *)
val on_mcp :
  t -> conn:string -> server:string -> Yojson.Safe.t -> [ `Reply of Yojson.Safe.t | `No_reply | `No_server | `Failed of string ]
