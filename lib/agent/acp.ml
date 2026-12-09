(* A minimal Agent Client Protocol client (agentclientprotocol.com, v1):
   JSON-RPC 2.0 over the stdio of an agent process, one message per line
   ({!start}), or over any message transport ({!over}: the attach
   transport, attach.ml).
   The client offers no file-system or terminal capability: the agent uses
   its own tools. Used by the agent host (host.ml, SPEC §10.4). *)

type json = Yojson.Safe.t

(* Whose a request's failure is (rgt4g15b): the agent's own error, with
   its code; the agent gone (its channel ended, or can no longer be
   written to), which only this client says; or an answer this client
   cannot use. An agent's error is never [Gone], whatever its number: it
   was an int before, -32098, which an agent could send (its turn's
   notifications then held and its session abandoned; at the start, the
   host waiting for an exit that does not come). *)
type code = Agent of int | Gone | Unusable | Silent

exception Rpc_error of { code : code; message : string }

let is_gone = function Rpc_error { code = Gone; _ } -> true | Rpc_error { code = Agent _ | Unusable | Silent; _ } | _ -> false

(** What the agent tells the client while it works. *)
type update =
  | Message_chunk of string  (** agent_message_chunk, text *)
  | Other of string  (** any other [sessionUpdate] kind, by name *)

(** A permission request: the tool call's title, and the options. The
    answer is [Some optionId] or [None] (cancelled). *)
module Stop_reason = struct
  type t =
    | End_turn
    | Max_tokens
    | Max_turn_requests
    | Refusal
    | Cancelled
    | Unknown of string

  let to_string = function
    | End_turn -> "end_turn"
    | Max_tokens -> "max_tokens"
    | Max_turn_requests -> "max_turn_requests"
    | Refusal -> "refusal"
    | Cancelled -> "cancelled"
    | Unknown s -> s

  let of_string = function
    | "end_turn" -> End_turn
    | "max_tokens" -> Max_tokens
    | "max_turn_requests" -> Max_turn_requests
    | "refusal" -> Refusal
    | "cancelled" -> Cancelled
    | s -> Unknown s
end

module Option_kind = struct
  type t =
    | Allow_once
    | Allow_always
    | Reject_once
    | Reject_always
    | Unknown of string

  let to_string = function
    | Allow_once -> "allow_once"
    | Allow_always -> "allow_always"
    | Reject_once -> "reject_once"
    | Reject_always -> "reject_always"
    | Unknown s -> s

  let of_string = function
    | "allow_once" -> Allow_once
    | "allow_always" -> Allow_always
    | "reject_once" -> Reject_once
    | "reject_always" -> Reject_always
    | s -> Unknown s
end

module Tool_kind = struct
  type t =
    | Read
    | Edit
    | Delete
    | Move
    | Search
    | Execute
    | Think
    | Fetch
    | Switch_mode
    | Other
    | Unknown of string

  let to_string = function
    | Read -> "read"
    | Edit -> "edit"
    | Delete -> "delete"
    | Move -> "move"
    | Search -> "search"
    | Execute -> "execute"
    | Think -> "think"
    | Fetch -> "fetch"
    | Switch_mode -> "switch_mode"
    | Other -> "other"
    | Unknown s -> s

  let of_string = function
    | "read" -> Read
    | "edit" -> Edit
    | "delete" -> Delete
    | "move" -> Move
    | "search" -> Search
    | "execute" -> Execute
    | "think" -> Think
    | "fetch" -> Fetch
    | "switch_mode" -> Switch_mode
    | "other" -> Other
    | s -> Unknown s
end

type option_ = { option_id : string; kind : Option_kind.t; name : string }

type permission = {
  title : string;
  what : Tool_calls.what;
  options : option_ list;
  request_id : string;
      (** the request's JSON-RPC id, as JSON text: the same when a relay sends
          the request again *)
  tool_kind : Tool_kind.t;
      (** the tool call's [kind] (ACP: read, edit, execute, fetch, …,
          other), as the adapter reports it *)
  start : Tool_calls.start option;
      (** the start of the call it names, if the host saw it and nothing
          changed it since ({!Tool_calls.started}): by which the host knows
          its own tools in a Vibe session (ye1r8bv2) *)
}

let pick (p : permission) kinds = List.find_map (fun k -> List.find_opt (fun o -> o.kind = k) p.options) kinds

type mcp_handler = server:string -> json -> [ `Reply of json | `No_reply | `No_server | `Failed of string ]

type t = {
  transmit : json -> unit;
  pending : (string, (json, exn) result Eio.Promise.u) Hashtbl.t;  (** by id, as JSON text *)
  mutable next_id : int;
  id_prefix : string option;
      (** Request ids are ["PREFIX:n"] strings, so that answers to an
          earlier host's requests (an earlier epoch, on an attach channel)
          are never taken for ours; plain integers otherwise. *)
  on_update : session:string -> update -> unit;
  on_permission : session:string -> permission -> string option;
  mcp_active : (string, unit) Hashtbl.t;  (** active (serverId, requestId) *)
  calls : Tool_calls.t;  (** the open tool calls, for the requests that only name one *)
  permissions_in_flight : (string, int) Hashtbl.t;  (** by session: its permission requests not yet answered *)
  on_stale : (json -> json -> unit) option;
      (** a response to a request that is not this client's (its id, the
          message): an earlier host's, on an attach channel *)
  on_gone : unit -> unit;  (** {!over}'s *)
  answer_within : float;  (** {!over}'s *)
  on_mcp : server:string -> json -> [ `Reply of json | `No_reply | `No_server | `Failed of string ];
      (** an MCP message for the client's server [server] (MCP over ACP):
          the MCP reply, if any *)
  log : string -> unit;
  mutable ended : exn option;
      (** the reader ended (the agent is gone): what any request made from
          now on fails with at once (84jyqfmf §6) *)
  models : (string, string * string) Hashtbl.t;
      (** per session, its model option (ACP Session Config Options,
          category "model"): its config id and current value, as the agent
          last said (session results, config_option_update) *)
}

let member = Coalesce_api.J.field
let str = function Some (`String s) -> s | _ -> ""

(* An answer or a notification to the agent: once it is gone there is
   nothing to do but say so (an exception here would stop the host, from
   the fibers that answer the agent's requests: 84jyqfmf §2.7). *)
let send t (j : json) =
  try t.transmit j with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e -> t.log ("not sent to the agent: " ^ Printexc.to_string e)

let respond t id result = send t (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ])

let respond_error t id code message =
  send t
    (`Assoc
       [
         ("jsonrpc", `String "2.0");
         ("id", id);
         ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
       ])

(** Send a request and wait for its result. [on_id] learns its id before
    it is sent. *)
(* [within]: at most that long for the answer, never for the sending (a line
   cut in its middle would break the stream). *)
let request ?(on_id = ignore) ?within t meth params =
  let n = t.next_id in
  t.next_id <- n + 1;
  let id = match t.id_prefix with Some p -> `String (Printf.sprintf "%s:%d" p n) | None -> `Int n in
  on_id id;
  match t.ended with
  | Some e -> raise e
  | None -> (
      let key = Yojson.Safe.to_string id in
      let p, r = Eio.Promise.create () in
      Hashtbl.replace t.pending key r;
      (* A failure to send (the agent's pipe closed: EPIPE; a closed
         channel) is the agent being gone, as callers handle it. *)
      (try t.transmit (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("method", `String meth); ("params", params) ]) with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e ->
          Hashtbl.remove t.pending key;
          t.on_gone ();
          raise (Rpc_error { code = Gone; message = "sending to the agent: " ^ Printexc.to_string e }));
      let answer =
        match within with
        | None -> Some (Eio.Promise.await p)
        | Some seconds ->
            ignore (Coalesce_request.Deadline.within seconds (fun () -> ignore (Eio.Promise.await p)));
            (* An answer come just as the time ran out is taken. *)
            Eio.Promise.peek p
      in
      match (answer, within) with
      | Some (Ok j), _ -> j
      | Some (Error e), _ -> raise e
      | None, within ->
          Hashtbl.remove t.pending key;
          raise (Rpc_error { code = Silent; message = Printf.sprintf "no answer to %s within %.0f s" meth (Option.value within ~default:0.) }))

let notify t meth params =
  send t (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String meth); ("params", params) ])

(* A session's model option, from a [configOptions] list. *)
let note_config_options t ~session = function
  | Some (`List l) ->
      List.iter
        (fun o ->
          if str (member "category" o) = "model" then
            match (member "id" o, member "currentValue" o) with
            | Some (`String id), Some (`String v) -> Hashtbl.replace t.models session (id, v)
            | Some (`String id), _ -> Hashtbl.replace t.models session (id, "default")
            | _ -> ())
        l
  | _ -> ()

let handle_update t params =
  let session = str (member "sessionId" params) in
  match member "update" params with
  | Some u -> (
      Tool_calls.note t.calls ~session u;
      match str (member "sessionUpdate" u) with
      | "config_option_update" -> note_config_options t ~session (member "configOptions" u)
      | "agent_message_chunk" -> (
          match member "content" u with
          | Some c when str (member "type" c) = "text" -> t.on_update ~session (Message_chunk (str (member "text" c)))
          | _ -> ())
      | kind -> t.on_update ~session (Other kind))
  | None -> ()

(* Permission requests one session may have waiting at once (hyvyfy85):
   the host asks them one at a time anyway (Sessions.permission_lock); past
   this, refused as not allowed. The session is the one the agent names: a
   request naming one the host does not know may wait a while for it (a
   replay before its session is registered again, Permissions.ask), so
   naming a new session each time would escape the per-session count; the
   connection's whole count is bounded too. *)
let max_permissions_in_flight = 4
let max_permissions_per_connection = 32

let handle_permission t id params =
  let session = str (member "sessionId" params) in
  let title =
    match member "toolCall" params with Some tc -> str (member "title" tc) | None -> ""
  in
  let tool_kind = Tool_kind.of_string (match member "toolCall" params with Some tc -> str (member "kind" tc) | None -> "") in
  (* Now, before anything waits: a later update changes nothing in what is
     asked. *)
  let what = Tool_calls.what t.calls ~session (member "toolCall" params) in
  let start = Tool_calls.started t.calls ~session (member "toolCall" params) in
  let options =
    match member "options" params with
    | Some (`List l) ->
        List.map
          (fun o ->
            let option_id = str (member "optionId" o) in
            let name = match str (member "name" o) with "" -> option_id | n -> n in
            { option_id; kind = Option_kind.of_string (str (member "kind" o)); name })
          l
    | _ -> []
  in
  let outcome =
    match t.on_permission ~session { title; what; options; request_id = Yojson.Safe.to_string id; tool_kind; start } with
    | Some option_id -> `Assoc [ ("outcome", `String "selected"); ("optionId", `String option_id) ]
    | None -> `Assoc [ ("outcome", `String "cancelled") ]
  in
  respond t id (`Assoc [ ("outcome", outcome) ])

(* An mcp/message (the "MCP over ACP" RFD): one MCP operation for the
   client's server [serverId], identified by [requestId], which is also the
   inner MCP message's id. The answer is a successful ACP response carrying
   the MCP outcome, {"result": <MCP result>} or {"error": <MCP error>}: an
   MCP error is never an ACP error. ACP errors are the binding's own:
   -32602 (a malformed envelope, or a duplicate active request), -33001 (no
   such server), -33002 (no MCP outcome). Notifications (no outer id) carry
   an MCP notification and get no answer. *)
let handle_mcp t id params =
  let string k = match member k params with Some (`String s) -> Some s | _ -> None in
  let fail code message = Option.iter (fun id -> respond_error t id code message) id in
  match (string "serverId", string "requestId", string "method", member "params" params) with
  | None, _, _, _ | _, None, _, _ | _, _, None, _ -> fail (-32602) "mcp/message needs string serverId, requestId and method"
  | _, _, _, Some (`List _ | `String _ | `Int _ | `Intlit _ | `Float _ | `Bool _) -> fail (-32602) "mcp/message: params must be an object"
  | Some server, Some request_id, Some meth, inner_params -> (
      let inner =
        `Assoc
          ([ ("jsonrpc", `String "2.0"); ("method", `String meth) ]
          @ (match inner_params with Some (`Assoc _ as p) -> [ ("params", p) ] | _ -> [])
          @ match id with Some _ -> [ ("id", `String request_id) ] | None -> [])
      in
      let key = server ^ "\000" ^ request_id in
      match id with
      | None -> ignore (t.on_mcp ~server inner)
      | Some id when Hashtbl.mem t.mcp_active key ->
          respond_error t id (-32602) ("duplicate active MCP request " ^ request_id)
      | Some id -> (
          Hashtbl.replace t.mcp_active key ();
          let outcome = try t.on_mcp ~server inner with e -> `Failed (Printexc.to_string e) in
          Hashtbl.remove t.mcp_active key;
          match outcome with
          | `No_server -> respond_error t id (-33001) ("no MCP server " ^ server)
          | `Failed m -> respond_error t id (-33002) ("the MCP server failed: " ^ m)
          | `Reply reply -> (
              match (member "result" reply, member "error" reply) with
              | Some r, _ -> respond t id (`Assoc [ ("result", r) ])
              | None, Some (`Assoc _ as e) -> respond t id (`Assoc [ ("error", e) ])
              | _ -> respond_error t id (-33002) "the MCP server gave no outcome")
          | `No_reply -> respond_error t id (-33002) "the MCP server gave no outcome"))

(* One message from the agent: a response, a request or a notification. *)
let dispatch t ~sw (j : json) =
  let line () = Yojson.Safe.to_string j in
      match (member "id" j, member "method" j) with
      | Some id, Some (`String "session/request_permission") ->
          (* It may wait on a human: answer in its own fiber, so that the
             stream keeps flowing meanwhile. *)
          let params = Option.value (member "params" j) ~default:`Null in
          let session = str (member "sessionId" params) in
          let n = Option.value ~default:0 (Hashtbl.find_opt t.permissions_in_flight session) in
          let all = Hashtbl.fold (fun _ k acc -> acc + k) t.permissions_in_flight 0 in
          if n >= max_permissions_in_flight || all >= max_permissions_per_connection then begin
            (* Too many at once from one session (hyvyfy85): not allowed,
               answered at once as a rejection is (cancelled). *)
            t.log (Printf.sprintf "session %s: too many permission requests in flight: refused" session);
            respond t id (`Assoc [ ("outcome", `Assoc [ ("outcome", `String "cancelled") ]) ])
          end
          else begin
            Hashtbl.replace t.permissions_in_flight session (n + 1);
            Eio.Fiber.fork ~sw (fun () ->
                Fun.protect
                  ~finally:(fun () ->
                    match Hashtbl.find_opt t.permissions_in_flight session with
                    | Some 1 | None -> Hashtbl.remove t.permissions_in_flight session
                    | Some k -> Hashtbl.replace t.permissions_in_flight session (k - 1))
                  (fun () -> handle_permission t id params))
          end
      | id, Some (`String "mcp/message") ->
          (* MCP over ACP (RFD "MCP over ACP"): the agent calls a server the
             client declared with type "acp". It may block on the board:
             its own fiber. *)
          Eio.Fiber.fork ~sw (fun () -> handle_mcp t id (Option.value (member "params" j) ~default:`Null))
      | Some id, Some (`String m) -> respond_error t id (-32601) ("method not supported by this client: " ^ m)
      | None, Some (`String "session/update") -> handle_update t (Option.value (member "params" j) ~default:`Null)
      | None, Some _ -> ()
      | Some ((`Int _ | `String _) as id), None -> (
          let id = Yojson.Safe.to_string id in
          match Hashtbl.find_opt t.pending id with
          | None -> (
              (* Not ours: an earlier host's (another epoch), on an attach
                 channel, or simply unknown. *)
              match t.on_stale with
              | Some f -> f (Yojson.Safe.from_string id) j
              | None -> t.log (Printf.sprintf "response to unknown request %s" (Log_text.shown id)))
          | Some r -> (
              Hashtbl.remove t.pending id;
              match (member "result" j, member "error" j) with
              | _, Some e ->
                  let code = Agent (match member "code" e with Some (`Int c) -> c | _ -> 0) in
                  (* The agent's text, bounded where it enters (a837m2e8):
                     escaped at the sink, or where the board shows it. *)
                  Eio.Promise.resolve r (Error (Rpc_error { code; message = Log_text.bounded ~max:1000 (str (member "message" e)) }))
              | Some res, None -> Eio.Promise.resolve r (Ok res)
              | None, None -> Eio.Promise.resolve r (Ok `Null)))
      | _ -> t.log ("unexpected message from the agent: " ^ Log_text.shown (line ()))

(** Run a client over a message transport until [receive] returns [None]
    (the agent is gone) or [sw] ends. [on_update] and [on_permission] are
    called from the reader fiber; [on_permission] may block (the agent
    waits for it). [on_gone]: a request failed as [Gone], or every one will
    (the reader ended, however): the transport's owner ends it then. *)
let over ?id_prefix ?on_stale ?(on_gone = ignore) ?(answer_within = Coalesce_request.Deadline.agent) ~sw ~send ~receive ~on_update ~on_permission ?(on_mcp = fun ~server:_ _ -> `No_server) ~log () =
  let t =
    {
      transmit = send;
      pending = Hashtbl.create 16;
      next_id = 0;
      id_prefix;
      on_update;
      on_permission;
      on_mcp;
      mcp_active = Hashtbl.create 8;
      calls = Tool_calls.create ();
      permissions_in_flight = Hashtbl.create 8;
      on_stale;
      on_gone;
      answer_within;
      log;
      ended = None;
      models = Hashtbl.create 4;
    }
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec loop () =
        match receive () with
        | Some j ->
            dispatch t ~sw j;
            loop ()
        | None -> ()
      in
      (* However the reader ends (the channel closed, or failed), the
         requests waiting, and any made later, fail. *)
      (try loop () with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> log ("reading from the agent: " ^ Printexc.to_string e));
      let e = Rpc_error { code = Gone; message = "the agent exited" } in
      t.ended <- Some e;
      Hashtbl.iter (fun _ r -> Eio.Promise.resolve r (Error e)) t.pending;
      Hashtbl.reset t.pending;
      on_gone ();
      `Stop_daemon);
  t

(** Start [argv] (with [env]) as an ACP agent and run the client over its
    stdio until [sw] ends. *)
let start ?(stall = Coalesce_request.Deadline.file) ~sw ~process_mgr ~env ~on_update ~on_permission ?on_mcp ~log argv =
  let child_in, to_child = Eio_unix.pipe sw in
  let from_child, child_out = Eio_unix.pipe sw in
  (* In a process group of its own (28c7mr40): [argv] is the operator's
     [/bin/sh -c], which may not exec the agent; the stop (this switch's
     end) and a stalled write end the whole group, the agent with it. *)
  let proc = Process_group.spawn ~sw ~process_mgr ~env ~stdin:child_in ~stdout:child_out ~executable:(List.hd argv) argv in
  Eio.Flow.close child_in;
  Eio.Flow.close child_out;
  let write_lock = Eio.Mutex.create () in
  (* A line written as the agent reads it: bounded by progress, not as a
     whole (28c7mr40). A pipe takes what its buffer holds at once; the
     rest waits for the agent to read. An agent busy for a while (a long
     tool call, a slow model) reads late, and goes on; one that reads
     nothing at all for [stall] (10 minutes) is stuck: its group is
     killed, which ends the client as for an agent that exited (its
     requests Gone), and this write raises. *)
  let write_line line =
    let rec go buf =
      if Cstruct.length buf > 0 then
        match Coalesce_request.Deadline.within stall (fun () -> Eio.Flow.single_write to_child [ buf ]) with
        | Some n -> go (Cstruct.shift buf n)
        | None ->
            log (Printf.sprintf "the agent has read nothing of its input for %.0f s: stopped" stall);
            Process_group.kill proc;
            failwith "the agent reads nothing of its input"
    in
    go (Cstruct.of_string line)
  in
  let send j =
    let line = Yojson.Safe.to_string j ^ "\n" in
    (* Read-only use: a failed write (the agent gone) must not poison the
       lock for the writes after it. *)
    Eio.Mutex.use_ro write_lock (fun () -> write_line line)
  in
  (* A line at most (hyvyfy85), as a message over the relay. *)
  let r = Eio.Buf_read.of_flow from_child ~max_size:Websocket.default_max_message in
  let rec receive () =
    match Eio.Buf_read.line r with
    | exception End_of_file ->
        log "the agent closed its output";
        None
    | line when String.trim line = "" -> receive ()
    | line -> (
        match Yojson.Safe.from_string line with
        | j -> Some j
        | exception Yojson.Json_error e ->
            log ("not JSON from the agent: " ^ Log_text.shown e);
            receive ())
  in
  (* Its output ended, or failed, or its input did: it is of no use. It is
     usually exiting, and is left a moment to, so that its own status is
     told; still running then, its group is killed: its exit is what ends
     the sessions waiting for it, and the host (zjpf72g9). *)
  let told = ref false in
  let on_gone () =
    if not !told then begin
      told := true;
      Eio.Fiber.fork_daemon ~sw (fun () ->
          ignore (Coalesce_request.Deadline.within 2. Eio.Fiber.await_cancel);
          if not (Process_group.ended proc) then begin
            log "the agent can no longer be talked to, and still runs: stopped";
            Process_group.kill proc
          end;
          `Stop_daemon)
    end
  in
  (over ~sw ~on_gone ~send ~receive ~on_update ~on_permission ?on_mcp ~log (), proc)

(* ---------- The methods ---------- *)

type agent_info = {
  load_session : bool;
  resume_session : bool;  (** session/resume: reopening without a replay *)
  mcp_acp : bool;  (** MCP servers of type "acp" (MCP over ACP) *)
  mcp_http : bool;  (** MCP servers over HTTP *)
}

let initialize t =
  let res =
    request ~within:t.answer_within t "initialize"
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
  let session_caps = Option.value (member "sessionCapabilities" caps) ~default:`Null in
  {
    load_session = member "loadSession" caps = Some (`Bool true);
    resume_session = (match member "resume" session_caps with Some (`Assoc _) -> true | _ -> false);
    mcp_acp = member "acp" mcp = Some (`Bool true);
    mcp_http = member "http" mcp = Some (`Bool true);
  }

let new_session ?(mcp_servers = []) t ~cwd =
  let res = request t "session/new" (`Assoc [ ("cwd", `String cwd); ("mcpServers", `List mcp_servers) ]) in
  match member "sessionId" res with
  | Some (`String s) ->
      note_config_options t ~session:s (member "configOptions" res);
      s
  | _ -> raise (Rpc_error { code = Unusable; message = "session/new returned no sessionId" })

(** A session's model, if the agent offers one as a config option: its
    config id and current value. *)
let model t ~session = Hashtbl.find_opt t.models session

(** Choose [session]'s model (session/set_config_option): the agent applies
    it from its next turn. *)
let set_model t ~session value =
  match Hashtbl.find_opt t.models session with
  | None -> raise (Rpc_error { code = Unusable; message = "the agent offers no model to choose" })
  | Some (config_id, _) ->
      let res =
        request ~within:t.answer_within t "session/set_config_option"
          (`Assoc [ ("sessionId", `String session); ("configId", `String config_id); ("value", `String value) ])
      in
      note_config_options t ~session (member "configOptions" res)

(** Send a prompt and wait for the end of the turn: the stop reason
    (end_turn, max_tokens, max_turn_requests, refusal, cancelled). *)
let prompt ?on_id t ~session text =
  let res =
    request ?on_id t "session/prompt"
      (`Assoc [ ("sessionId", `String session); ("prompt", `List [ `Assoc [ ("type", `String "text"); ("text", `String text) ] ]) ])
  in
  Stop_reason.of_string (str (member "stopReason" res))

let cancel t ~session = notify t "session/cancel" (`Assoc [ ("sessionId", `String session) ])

(** Reattach to an earlier session; the agent replays it as updates first.
    Only when [initialize] reported [load_session]. *)
let load_session ?(mcp_servers = []) t ~session ~cwd =
  let res =
    request t "session/load" (`Assoc [ ("sessionId", `String session); ("cwd", `String cwd); ("mcpServers", `List mcp_servers) ])
  in
  note_config_options t ~session (member "configOptions" res)


(** Reopen an earlier session without its history being replayed. Only
    when [initialize] reported [resume_session]. *)
let resume_session ?(mcp_servers = []) t ~session ~cwd =
  let res =
    request t "session/resume" (`Assoc [ ("sessionId", `String session); ("cwd", `String cwd); ("mcpServers", `List mcp_servers) ])
  in
  note_config_options t ~session (member "configOptions" res)
