(* The agent host's sessions (SPEC §10.4): one per task at most, each on a
   link to an agent; the registry only (who is registered, lookups). What
   runs them is the host's. *)

open Coalesce_core

type item = { text : string; acks : string list; close : bool }

(* A connection to an agent process: the one local agent (shared by every
   session), or a task's agent in its sandbox (one per task). *)
type link = {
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
  root : Id.t option;  (** with sandboxes: the workstream root whose sandbox this is *)
  confined : bool;
      (** in a sandbox whose egress is an allow-list (abscind's
          "allowlist"): nothing leaves it but through the host, so its tool
          calls need no approval under [`Auto] *)
}

type session = {
  task : Id.t;
  sid : string;
  link : link;
  queue : item Eio.Stream.t;
  transcript : Buffer.t;
  mutable delivering : string list;
      (** the notifications of the turn in progress, until acknowledged:
          held if the session fails (84jyqfmf §2.7) *)
}

type t = { by_task : (Id.t, session) Hashtbl.t; by_sid : (string, session) Hashtbl.t; log : string -> unit }

let create ~log = { by_task = Hashtbl.create 8; by_sid = Hashtbl.create 8; log }
let sid_key conn sid = conn ^ "\n" ^ sid

let add t s =
  (match Hashtbl.find_opt t.by_task s.task with
  | Some old when old != s ->
      (* One session per task: the callers check first; said when not. *)
      t.log (Printf.sprintf "%s: a second session (%s) registered over %s" (Id.to_string s.task) s.sid old.sid);
      Hashtbl.remove t.by_sid (sid_key old.link.conn old.sid)
  | _ -> ());
  Hashtbl.replace t.by_task s.task s;
  Hashtbl.replace t.by_sid (sid_key s.link.conn s.sid) s

let remove t s =
  (match Hashtbl.find_opt t.by_task s.task with
  | Some x when x == s -> Hashtbl.remove t.by_task s.task
  | Some _ -> t.log (Printf.sprintf "%s: session %s forgotten, but another is registered: kept" (Id.to_string s.task) s.sid)
  | None -> ());
  match Hashtbl.find_opt t.by_sid (sid_key s.link.conn s.sid) with
  | Some x when x == s -> Hashtbl.remove t.by_sid (sid_key s.link.conn s.sid)
  | _ -> ()

let find t task = Hashtbl.find_opt t.by_task task
let mem t task = Hashtbl.mem t.by_task task
let find_sid t ~conn ~sid = Hashtbl.find_opt t.by_sid (sid_key conn sid)
let to_list t = Hashtbl.fold (fun _ s acc -> s :: acc) t.by_task []
let iter t f = List.iter f (to_list t)
let exists t f = List.exists f (to_list t)
