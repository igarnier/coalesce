(** Opening an agent session (SPEC §10.4, §10.5): the coalesce tools'
    servers it is given (one per task, by serverId or URL secret, owned
    here and nowhere else), the session/new itself, and the tool calls
    served from those servers.

    Invariants: a session of a kind has that kind's tools
    ({!Sessions.mode_of_kind}); only a session on one of its own tasks
    ([Own]) is recorded on the task ([host.acp.session]). *)

open Coalesce_core
module C = Coalesce_client.Client

type ctx = {
  client : C.t;
  project : string;
  me : Handle.t;
  log : string -> unit;
  session_kind : Id.t -> Sessions.kind option;  (** the kind of the task's live session, if any *)
  verdict_given : Id.t -> approve:bool -> string -> unit;  (** an agent's verdict, said on the pull request too *)
}

type t

val create : ctx -> t

(** The kind of session a task would have when nobody says (an earlier
    run's sessions, registered again as their agent is reached): its live
    session's; else from the task, failing closed (its own, [Own]; a
    verdict owed there, [Review]; anything else or unreadable, [Answer],
    the fewest tools). *)
val kind_of : t -> Id.t -> Sessions.kind

(** The task's tools registered under its serverId (MCP over ACP), before
    its agent is reached: a relay replays the agent's unanswered tool calls
    as soon as a host attaches. *)
val register : kind:Sessions.kind -> t -> Id.t -> unit

val registered : t -> Id.t -> Coalesce_mcp.Mcp.t option

(** The declarations of the task's server for session/new, /load and
    /resume (an "acp" server, or one at a secret local URL), and the
    server with the name the session was given. *)
val declare :
  kind:Sessions.kind -> t -> Sessions.link -> Id.t -> Yojson.Safe.t list * (string * Coalesce_mcp.Mcp.t) option

(** A new ACP session for the task, of that kind: its id and its tools'
    server; [None] if session/new failed (logged). *)
val open_session :
  kind:Sessions.kind -> t -> Sessions.link -> Id.t -> cwd:string -> (string * (string * Coalesce_mcp.Mcp.t) option) option

(** A session request that failed: logged if the agent answered an error;
    anything else raised. *)
val failed : t -> Id.t -> string -> exn -> unit

(** A server by serverId or URL secret (MCP over HTTP). *)
val find : t -> string -> Coalesce_mcp.Mcp.t option

(** A tool call over ACP to one of these servers, keyed for idempotency by
    the connection, the server and the request (SPEC §9.2). *)
val on_mcp :
  t -> conn:string -> server:string -> Yojson.Safe.t -> [ `Reply of Yojson.Safe.t | `No_reply | `No_server | `Failed of string ]
