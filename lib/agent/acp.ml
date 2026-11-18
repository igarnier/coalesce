(* A minimal Agent Client Protocol client (agentclientprotocol.com, v1):
   JSON-RPC 2.0 over the stdio of an agent process, one message per line.
   The client offers no file-system or terminal capability: the agent uses
   its own tools. Used by the agent host (host.ml, SPEC §10.4). *)

type json = Yojson.Safe.t

exception Rpc_error of { code : int; message : string }

(** What the agent tells the client while it works. *)
type update =
  | Message_chunk of string  (** agent_message_chunk, text *)
  | Other of string  (** any other [sessionUpdate] kind, by name *)

(** A permission request: the tool call's title, and the options. The
    answer is [Some optionId] or [None] (cancelled). *)
type option_ = { option_id : string; kind : string; name : string }

type permission = { title : string; options : option_ list }

type t = {
  write_lock : Eio.Mutex.t;
  sink : Eio.Flow.sink_ty Eio.Resource.t;
  pending : (int, (json, exn) result Eio.Promise.u) Hashtbl.t;
  mutable next_id : int;
  on_update : session:string -> update -> unit;
  on_permission : session:string -> permission -> string option;
  on_mcp : server:string -> json -> json option;
      (** an MCP message for the client's server [server] (MCP over ACP):
          the MCP reply, if any *)
  log : string -> unit;
}

let member k = function `Assoc l -> List.assoc_opt k l | _ -> None
let str = function Some (`String s) -> s | _ -> ""

let send t (j : json) =
  let line = Yojson.Safe.to_string j ^ "\n" in
  Eio.Mutex.use_rw ~protect:true t.write_lock (fun () -> Eio.Flow.copy_string line t.sink)

let respond t id result = send t (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ])

let respond_error t id code message =
  send t
    (`Assoc
       [
         ("jsonrpc", `String "2.0");
         ("id", id);
         ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
       ])

(** Send a request and wait for its result. *)
let request t meth params =
  let id = t.next_id in
  t.next_id <- id + 1;
  let p, r = Eio.Promise.create () in
  Hashtbl.replace t.pending id r;
  send t (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int id); ("method", `String meth); ("params", params) ]);
  match Eio.Promise.await p with Ok j -> j | Error e -> raise e

let notify t meth params =
  send t (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String meth); ("params", params) ])

let handle_update t params =
  let session = str (member "sessionId" params) in
  match member "update" params with
  | Some u -> (
      match str (member "sessionUpdate" u) with
      | "agent_message_chunk" -> (
          match member "content" u with
          | Some c when str (member "type" c) = "text" -> t.on_update ~session (Message_chunk (str (member "text" c)))
          | _ -> ())
      | kind -> t.on_update ~session (Other kind))
  | None -> ()

let handle_permission t id params =
  let session = str (member "sessionId" params) in
  let title =
    match member "toolCall" params with Some tc -> str (member "title" tc) | None -> ""
  in
  let options =
    match member "options" params with
    | Some (`List l) ->
        List.map
          (fun o ->
            let option_id = str (member "optionId" o) in
            let name = match str (member "name" o) with "" -> option_id | n -> n in
            { option_id; kind = str (member "kind" o); name })
          l
    | _ -> []
  in
  let outcome =
    match t.on_permission ~session { title; options } with
    | Some option_id -> `Assoc [ ("outcome", `String "selected"); ("optionId", `String option_id) ]
    | None -> `Assoc [ ("outcome", `String "cancelled") ]
  in
  respond t id (`Assoc [ ("outcome", outcome) ])

(* An mcp/message: unwrap the MCP message, hand it to the client's server,
   wrap the reply ({result: <MCP result>} or the carrier's error). *)
let handle_mcp t id params =
  let server = str (member "serverId" params) in
  let inner =
    `Assoc
      ([ ("jsonrpc", `String "2.0"); ("method", Option.value (member "method" params) ~default:`Null) ]
      @ (match member "params" params with Some p -> [ ("params", p) ] | None -> [])
      @ match id with Some _ -> [ ("id", `Int 0) ] | None -> [])
  in
  match (id, t.on_mcp ~server inner) with
  | None, _ -> ()
  | Some id, None -> respond_error t id (-32603) ("no MCP server " ^ server)
  | Some id, Some reply -> (
      match (member "result" reply, member "error" reply) with
      | Some r, _ -> respond t id (`Assoc [ ("result", r) ])
      | None, Some e ->
          let code = match member "code" e with Some (`Int c) -> c | _ -> -32603 in
          respond_error t id code (str (member "message" e))
      | None, None -> respond_error t id (-32603) "empty MCP reply")

(* One line from the agent: a response, a request or a notification. *)
let dispatch t ~sw line =
  match Yojson.Safe.from_string line with
  | exception Yojson.Json_error e -> t.log ("not JSON from the agent: " ^ e)
  | j -> (
      match (member "id" j, member "method" j) with
      | Some id, Some (`String "session/request_permission") ->
          (* It may wait on a human: answer in its own fiber, so that the
             stream keeps flowing meanwhile. *)
          Eio.Fiber.fork ~sw (fun () -> handle_permission t id (Option.value (member "params" j) ~default:`Null))
      | id, Some (`String "mcp/message") ->
          (* MCP over ACP (RFD "MCP over ACP"): the agent calls a server the
             client declared with type "acp". It may block on the board:
             its own fiber. *)
          Eio.Fiber.fork ~sw (fun () -> handle_mcp t id (Option.value (member "params" j) ~default:`Null))
      | Some id, Some (`String m) -> respond_error t id (-32601) ("method not supported by this client: " ^ m)
      | None, Some (`String "session/update") -> handle_update t (Option.value (member "params" j) ~default:`Null)
      | None, Some _ -> ()
      | Some (`Int id), None -> (
          match Hashtbl.find_opt t.pending id with
          | None -> t.log (Printf.sprintf "response to unknown request %d" id)
          | Some r -> (
              Hashtbl.remove t.pending id;
              match (member "result" j, member "error" j) with
              | _, Some e ->
                  let code = match member "code" e with Some (`Int c) -> c | _ -> 0 in
                  Eio.Promise.resolve r (Error (Rpc_error { code; message = str (member "message" e) }))
              | Some res, None -> Eio.Promise.resolve r (Ok res)
              | None, None -> Eio.Promise.resolve r (Ok `Null)))
      | _ -> t.log ("unexpected message from the agent: " ^ line))

(** Start [argv] (with [env]) as an ACP agent and run the client
    until [sw] ends. [on_update] and [on_permission] are called from the
    reader fiber; [on_permission] may block (the agent waits for it). *)
let start ~sw ~process_mgr ~env ~on_update ~on_permission ?(on_mcp = fun ~server:_ _ -> None) ~log argv =
  let child_in, to_child = Eio_unix.pipe sw in
  let from_child, child_out = Eio_unix.pipe sw in
  let proc =
    Eio.Process.spawn ~sw process_mgr ~env ~stdin:child_in ~stdout:child_out ~executable:(List.hd argv) argv
  in
  Eio.Flow.close child_in;
  Eio.Flow.close child_out;
  let t =
    {
      write_lock = Eio.Mutex.create ();
      sink = (to_child :> Eio.Flow.sink_ty Eio.Resource.t);
      pending = Hashtbl.create 16;
      next_id = 0;
      on_update;
      on_permission;
      on_mcp;
      log;
    }
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let r = Eio.Buf_read.of_flow from_child ~max_size:(64 * 1024 * 1024) in
      (try
         while true do
           let line = Eio.Buf_read.line r in
           if String.trim line <> "" then dispatch t ~sw line
         done
       with End_of_file -> log "the agent closed its output");
      let e = Rpc_error { code = -1; message = "the agent exited" } in
      Hashtbl.iter (fun _ r -> Eio.Promise.resolve r (Error e)) t.pending;
      Hashtbl.reset t.pending;
      `Stop_daemon);
  (t, proc)

(* ---------- The methods ---------- *)

type agent_info = {
  load_session : bool;
  mcp_acp : bool;  (** MCP servers of type "acp" (MCP over ACP) *)
  mcp_http : bool;  (** MCP servers over HTTP *)
}

let initialize t =
  let res =
    request t "initialize"
      (`Assoc
         [
           ("protocolVersion", `Int 1);
           ( "clientCapabilities",
             `Assoc [ ("fs", `Assoc [ ("readTextFile", `Bool false); ("writeTextFile", `Bool false) ]); ("terminal", `Bool false) ] );
           ("clientInfo", `Assoc [ ("name", `String "coalesce"); ("version", `String "1") ]);
         ])
  in
  let caps = Option.value (member "agentCapabilities" res) ~default:`Null in
  let mcp = Option.value (member "mcpCapabilities" caps) ~default:`Null in
  {
    load_session = member "loadSession" caps = Some (`Bool true);
    mcp_acp = member "acp" mcp = Some (`Bool true);
    mcp_http = member "http" mcp = Some (`Bool true);
  }

let new_session ?(mcp_servers = []) t ~cwd =
  let res = request t "session/new" (`Assoc [ ("cwd", `String cwd); ("mcpServers", `List mcp_servers) ]) in
  match member "sessionId" res with
  | Some (`String s) -> s
  | _ -> raise (Rpc_error { code = 0; message = "session/new returned no sessionId" })

(** Send a prompt and wait for the end of the turn: the stop reason
    (end_turn, max_tokens, max_turn_requests, refusal, cancelled). *)
let prompt t ~session text =
  let res =
    request t "session/prompt"
      (`Assoc [ ("sessionId", `String session); ("prompt", `List [ `Assoc [ ("type", `String "text"); ("text", `String text) ] ]) ])
  in
  str (member "stopReason" res)

let cancel t ~session = notify t "session/cancel" (`Assoc [ ("sessionId", `String session) ])

(** Reattach to an earlier session; the agent replays it as updates first.
    Only when [initialize] reported [load_session]. *)
let load_session ?(mcp_servers = []) t ~session ~cwd =
  ignore
    (request t "session/load"
       (`Assoc [ ("sessionId", `String session); ("cwd", `String cwd); ("mcpServers", `List mcp_servers) ]))

