(* The coalesce tools' MCP servers the agent host serves (SPEC §10.4,
   §10.5): one per task, under the serverId coalesce:<task> (MCP over ACP),
   or under a secret in a local URL (MCP over HTTP). Registered for a task
   before any session exists: a relay replays the agent's unanswered tool
   calls as soon as a host attaches. *)

open Coalesce_core

type t = (string, Coalesce_mcp.Mcp.t) Hashtbl.t

let create () : t = Hashtbl.create 8
let server_id task = "coalesce:" ^ Id.to_string task
let register t task server = Hashtbl.replace t (server_id task) server
let registered t task = Hashtbl.find_opt t (server_id task)
let register_secret t secret server = Hashtbl.replace t secret server
let find t key = Hashtbl.find_opt t key
