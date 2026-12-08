(** The coalesce tools' MCP servers the agent host serves (SPEC §10.4,
    §10.5): one per agent and task, under the serverId [coalesce:<task>]
    (MCP over ACP), or under a secret in a local URL (MCP over HTTP).
    Registered for a task before any session exists: a relay replays the
    agent's unanswered tool calls as soon as a host attaches.

    A call is answered by the tools registered for the agent it comes from,
    known by its connection ([conn], [Sessions.link]'s): never by those of
    another sandbox of the same task (s1f4mb1t: two rounds' reviews). *)

open Coalesce_core

type t

val create : unit -> t

(** [coalesce:<task>]: how a session's agent names its task's server over
    ACP. *)
val server_id : Id.t -> string

(** The task's server for the agent on [conn], under its serverId (replacing
    an earlier one of that agent's). Kept for the run: an agent attached to
    again has the same connection, and there are as few as the run's agents. *)
val register : t -> conn:string -> Id.t -> Coalesce_mcp.Mcp.t -> unit

val registered : t -> conn:string -> Id.t -> Coalesce_mcp.Mcp.t option

(** By the connection a message came on, and the serverId it names. *)
val find : t -> conn:string -> string -> Coalesce_mcp.Mcp.t option

(** A server reached over HTTP, under the secret of its URL. *)
val register_secret : t -> string -> Coalesce_mcp.Mcp.t -> unit

val find_secret : t -> string -> Coalesce_mcp.Mcp.t option
