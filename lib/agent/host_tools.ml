(* The coalesce tools' MCP servers the agent host serves (SPEC §10.4,
   §10.5): one per agent and task, under the serverId coalesce:<task> (MCP
   over ACP), or under a secret in a local URL (MCP over HTTP). Registered for a task
   before any session exists: a relay replays the agent's unanswered tool
   calls as soon as a host attaches. *)

open Coalesce_core

type t = {
  acp : (string * string, Coalesce_mcp.Mcp.t) Hashtbl.t;  (** by connection and serverId *)
  http : (string, Coalesce_mcp.Mcp.t) Hashtbl.t;  (** by secret *)
}

let create () = { acp = Hashtbl.create 8; http = Hashtbl.create 8 }
let server_id task = "coalesce:" ^ Id.to_string task
let register t ~conn task server = Hashtbl.replace t.acp (conn, server_id task) server
let find t ~conn server = Hashtbl.find_opt t.acp (conn, server)
let registered t ~conn task = find t ~conn (server_id task)
let register_secret t secret server = Hashtbl.replace t.http secret server
let find_secret t secret = Hashtbl.find_opt t.http secret
