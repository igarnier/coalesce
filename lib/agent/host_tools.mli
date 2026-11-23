(** The coalesce tools' MCP servers the agent host serves (SPEC §10.4,
    §10.5): one per task, under the serverId [coalesce:<task>] (MCP over
    ACP), or under a secret in a local URL (MCP over HTTP). Registered for
    a task before any session exists: a relay replays the agent's
    unanswered tool calls as soon as a host attaches. *)

open Coalesce_core

type t

val create : unit -> t

(** [coalesce:<task>]: how a session's agent names its task's server over
    ACP. *)
val server_id : Id.t -> string

(** The task's server, under its serverId (replacing an earlier one). *)
val register : t -> Id.t -> Coalesce_mcp.Mcp.t -> unit

val registered : t -> Id.t -> Coalesce_mcp.Mcp.t option

(** A server reached over HTTP, under the secret of its URL. *)
val register_secret : t -> string -> Coalesce_mcp.Mcp.t -> unit

(** By serverId or secret: what the agent's MCP messages name. *)
val find : t -> string -> Coalesce_mcp.Mcp.t option
