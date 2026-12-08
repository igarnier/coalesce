(* Opening an agent session (SPEC §10.4, §10.5): the coalesce tools'
   servers it is given (one per task, by serverId or URL secret, owned
   here), the session/new itself, and the tool calls served from those
   servers. A session of a kind has that kind's tools; only a session on
   one of its own tasks is recorded on the task. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type ctx = {
  base : Host_ctx.t;
  session_kind : Id.t -> Sessions.kind option;  (** the kind of the task's live session, if any *)
  verdict_given : Id.t -> approve:bool -> string -> unit;  (** an agent's verdict, said on the pull request too *)
  opened : Id.t -> channel:string -> session:string -> unit;
      (** a session just opened, before the board records it: the host's
          saved state ([Host_state.opened], e9qa1d9t) *)
}

(* [limits]: what each task's sessions may write through the tools
   (hyvyfy85), one per task, kept across the toolsets built for it (an
   attach, a resume, a reopen): a channel dropped and back does not
   refill it. In memory: a restart of the host does. *)
type t = { ctx : ctx; servers : Host_tools.t; limits : (Id.t, Coalesce_mcp.Limits.t) Hashtbl.t }

let create ctx = { ctx; servers = Host_tools.create (); limits = Hashtbl.create 8 }

let limits t task =
  match Hashtbl.find_opt t.limits task with
  | Some l -> l
  | None ->
      let l = Coalesce_mcp.Limits.create ~now:Unix.gettimeofday () in
      Hashtbl.replace t.limits task l;
      l
let errors t what r = Host_ctx.errors t.ctx.base what r

type failure = Gone | Refused

let failed t task what = function
  | Acp.Rpc_error { message; _ } as e ->
      t.ctx.base.log (Printf.sprintf "%s: %s failed: %s" (Id.to_string task) what message);
      if Acp.is_gone e then Gone else Refused
  | e -> raise e

(* The kind of session [task] would have when nobody says (an earlier
   run's sessions, registered again as the agent is reached): its live
   session's; else from the task, failing closed: its own, Own; a verdict
   owed there, Review; anything else, or unreadable, Answer (the fewest
   tools). *)
let kind_of t task : Sessions.kind =
  match t.ctx.session_kind task with
  | Some k -> k
  | None -> (
      match C.task t.ctx.base.client t.ctx.base.project task with
      | Ok v when Handle.equal v.task.owner t.ctx.base.me -> Own
      | Ok v when Owed.awaiting_verdict ~me:t.ctx.base.me v -> Review
      | _ -> Answer)

(* The MCP server through which the session of [task] uses coalesce: the
   toolset scoped to [task], its kind's. *)
(* Calls an agent may have in flight on its session's tools at once
   (hyvyfy85); past it, refused with an error, at once. *)
let max_tool_calls = 8

let toolset ?round ~kind t task =
  let module Tools = Coalesce_mcp.Tools in
  let log = t.ctx.base.log in
  let on_event = function
    | Tools.Asked id -> log (Printf.sprintf "%s: the agent asked a question" (Id.to_string id))
    | Tools.Completed id -> log (Printf.sprintf "%s: the agent completed it" (Id.to_string id))
    | Tools.Reviewed { task; approve; body } ->
        log (Printf.sprintf "%s: the agent %s" (Id.to_string task) (if approve then "approved it" else "requested changes"));
        t.ctx.verdict_given task ~approve body
  in
  Tools.server ~mode:(Sessions.mode_of_kind kind) ~max_in_flight:max_tool_calls
    ~limits:(limits t task)
    { Tools.client = t.ctx.base.client; project = t.ctx.base.project; scope = Some task; round; on_event }

(* Over ACP, under the fixed serverId coalesce:<task>, registered before
   the agent is even reached: a relay replays the agent's unanswered tool
   calls as soon as a host attaches. *)
let register ?round ~kind t ~conn task = Host_tools.register t.servers ~conn task (toolset ?round ~kind t task)
let registered t ~conn task = Host_tools.registered t.servers ~conn task

(* The declarations of that server for session/new, /load and /resume: an
   "acp" server (MCP over ACP) or one at a secret local URL. *)
let declare ?round ~kind t (link : Sessions.link) task : Yojson.Safe.t list * Sessions.tools option =
  match link.mcp_mode with
  | `None -> ([], None)
  | `Acp ->
      register ?round ~kind t ~conn:link.conn task;
      let name = "coalesce_" ^ Secret.hex 8 in
      ( [ `Assoc [ ("type", `String "acp"); ("name", `String name); ("serverId", `String (Host_tools.server_id task)) ] ],
        Option.map (fun m -> (name, m)) (Host_tools.registered t.servers ~conn:link.conn task) )
  | `Http base ->
      let secret = Secret.hex 32 in
      let name = "coalesce_" ^ Secret.hex 8 in
      let server = toolset ?round ~kind t task in
      Host_tools.register_secret t.servers secret server;
      ( [
          `Assoc
            [
              ("type", `String "http"); ("name", `String name); ("url", `String (base ^ "/mcp/" ^ secret)); ("headers", `List []);
            ];
        ],
        Some (name, server) )

let open_session ?round ~kind t (link : Sessions.link) task ~cwd =
  let mcp_servers, tools = declare ?round ~kind t link task in
  match Acp.new_session ~mcp_servers link.acp ~cwd with
  | exception e -> Error (failed t task "session/new" e)
  | sid ->
      t.ctx.base.log (Printf.sprintf "%s: session %s in %s" (Id.to_string task) (Log_text.shown sid) cwd);
      (* Saved first, not yet prompted (e9qa1d9t): a stop anywhere from
         here to its first prompt leaves a record a resume reads as such. *)
      t.ctx.opened task ~channel:link.conn ~session:sid;
      (* Recorded on its own tasks only: a visit's task is someone
         else's. *)
      if match kind with Sessions.Own -> true | Review | Answer -> false then
        (* The typed value's session (80f2dfbq, B5b), written here, before
           the first prompt is queued and before what it is told is marked
           (Starts: the earlier work), so that a new session's write never
           drops a mark made for it. *)
        (match Hosted.line_of_string sid with
        | Ok l ->
            ignore
              (errors t "record the session"
                 (C.As_host.update_hosted t.ctx.base.poster t.ctx.base.project task [ Hosted.Set_session (Some l) ]))
        | Error e -> t.ctx.base.log (Printf.sprintf "%s: session %S not recorded: %s" (Id.to_string task) sid e));
      Ok (sid, tools)

let find t secret = Host_tools.find_secret t.servers secret

(* A tool call over ACP, keyed for idempotency by the connection, the
   server and the request (SPEC §9.2): replayed on the same connection, it
   writes nothing twice. *)
let on_mcp t ~conn ~server msg =
  (* MCP over ACP speaks the stateless revision only (the RFD's binding). *)
  match Host_tools.find t.servers ~conn server with
  | None -> `No_server
  | Some s -> (
      let handle () = Coalesce_mcp.Mcp.handle ~era:Coalesce_mcp.Mcp.Modern s msg in
      let reply =
        match msg with
        | `Assoc l -> (
            match List.assoc_opt "id" l with
            | Some (`String rid) -> C.with_idempotency (String.concat ":" [ conn; server; rid ]) handle
            | _ -> handle ())
        | _ -> handle ()
      in
      match reply with Some r -> `Reply r | None -> `No_reply)
