(* A fake ACP agent (JSON-RPC over stdio) for the agent host's tests. It acts
   on coalesce only through the MCP tools the host declares for each session
   (over ACP with mcp/message when FAKE_ACP_MCP=acp, over HTTP when
   FAKE_ACP_MCP=http), and records what it receives in $FAKE_ACP_LOG:

   - first prompt of a session ("Begin."): asks a question (tool ask);
   - a prompt quoting a message ("wrote (message)"): asks permission for a
     commit, writes ANSWER.md in the session's directory, completes the
     task (tool complete);
   - "Stop working": posts a handoff (tool post).

   FAKE_ACP_LOAD=1 makes it support session/load, FAKE_ACP_RESUME=1
   session/resume. *)

let log_file = Sys.getenv "FAKE_ACP_LOG"
let can_load = Sys.getenv_opt "FAKE_ACP_LOAD" = Some "1"
let can_resume = Sys.getenv_opt "FAKE_ACP_RESUME" = Some "1"
let silenced = ref 0
let mcp_mode = Option.value (Sys.getenv_opt "FAKE_ACP_MCP") ~default:"acp"

let log fmt =
  Printf.ksprintf
    (fun s -> Out_channel.with_open_gen [ Open_append; Open_creat ] 0o644 log_file (fun oc -> output_string oc (s ^ "\n")))
    fmt

let send j =
  print_string (Yojson.Safe.to_string j ^ "\n");
  flush stdout

(* Each session's model (its config option). *)
let models : (string, string) Hashtbl.t = Hashtbl.create 4

let model_option sid =
  `Assoc
    [
      ("id", `String "model");
      ("name", `String "Model");
      ("category", `String "model");
      ("type", `String "select");
      ("currentValue", `String (Option.value (Hashtbl.find_opt models sid) ~default:"default"));
      ("options", `List [ `Assoc [ ("value", `String "default"); ("name", `String "Default") ]; `Assoc [ ("value", `String "fast"); ("name", `String "Fast") ] ]);
    ]

let respond id result = send (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ])

let respond_error id message =
  send (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("error", `Assoc [ ("code", `Int (-32603)); ("message", `String message) ]) ])

(* FAKE_ACP_FAIL_REVIEWS=n: the first n review prompts fail (an error
   answered, the agent still there). *)
let failed_reviews = ref 0
let failing = ref false
let member k = function `Assoc l -> List.assoc_opt k l | _ -> None
let str = function Some (`String s) -> s | _ -> ""

let contains s sub =
  let n = String.length sub in
  let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
  at 0

let next_id = ref 1000

(* Lines from stdin, with an optional deadline (a real agent keeps reading
   while it works: a host may attach and send requests meanwhile). *)
let inbuf = Buffer.create 4096

let rec read_line ?deadline () =
  let contents = Buffer.contents inbuf in
  match String.index_opt contents '\n' with
  | Some i ->
      Buffer.clear inbuf;
      Buffer.add_string inbuf (String.sub contents (i + 1) (String.length contents - i - 1));
      Some (String.sub contents 0 i)
  | None -> (
      let timeout = match deadline with Some d -> Float.max 0. (d -. Unix.gettimeofday ()) | None -> -1. in
      match Unix.select [ Unix.stdin ] [] [] timeout with
      | [], _, _ -> None
      | _ ->
          let b = Bytes.create 65536 in
          let n = Unix.read Unix.stdin b 0 65536 in
          if n = 0 then raise End_of_file;
          Buffer.add_subbytes inbuf b 0 n;
          read_line ?deadline ())

(* Handling of a message from the client, set below: also used for what
   comes while the agent waits or works. *)
let dispatch : (Yojson.Safe.t -> unit) ref = ref (fun _ -> ())

(* Send a request to the client and wait for its response, logging what
   arrives meanwhile. *)
let call_client meth params =
  incr next_id;
  let id = !next_id in
  send (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int id); ("method", `String meth); ("params", params) ]);
  let rec wait () =
    let j = Yojson.Safe.from_string (Option.get (read_line ())) in
    match (member "id" j, member "method" j) with
    | Some (`Int i), None when i = id -> j
    | _, Some _ ->
        !dispatch j;
        wait ()
    | _ ->
        log "while waiting: %s" (Yojson.Safe.to_string j);
        wait ()
  in
  wait ()

(* ---------- The coalesce tools ---------- *)

type mcp = Acp of string (* serverId *) | Http of string (* URL *)

let servers = Hashtbl.create 4 (* session id -> how to reach its coalesce tools *)
let server_names = Hashtbl.create 4 (* session id -> the name it has: coalesce_<random> *)
let mcp_requests = ref 0

let record_server sid params =
  match member "mcpServers" params with
  | Some (`List l) ->
      List.iter
        (fun s ->
          let name = str (member "name" s) in
          if String.starts_with ~prefix:"coalesce" name then begin
            Hashtbl.replace server_names sid name;
            log "tools server %s" name;
            match str (member "type" s) with
            | "acp" -> Hashtbl.replace servers sid (Acp (str (member "serverId" s)))
            | "http" -> Hashtbl.replace servers sid (Http (str (member "url" s)))
            | t -> log "unexpected MCP server type %s" t
          end)
        l
  | _ -> ()

(* POST a JSON body to http://127.0.0.1:PORT/PATH; the response body. *)
let http_post url body =
  let rest = String.sub url 7 (String.length url - 7) in
  let slash = String.index rest '/' in
  let hostport = String.sub rest 0 slash and path = String.sub rest slash (String.length rest - slash) in
  let port = int_of_string (List.nth (String.split_on_char ':' hostport) 1) in
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect s (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  let oc = Unix.out_channel_of_descr s and ic = Unix.in_channel_of_descr s in
  Printf.fprintf oc
    "POST %s HTTP/1.1\r\nHost: %s\r\nContent-Type: application/json\r\nAccept: application/json, text/event-stream\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
    path hostport (String.length body) body;
  flush oc;
  let response = In_channel.input_all ic in
  Unix.close s;
  match String.index_opt response '{' with
  | Some i -> String.sub response i (String.length response - i)
  | None -> failwith ("no JSON in the response: " ^ response)

(* Call a coalesce tool; its text, and whether it is an error. *)
let tool ?(replay = false) sid name (args : Yojson.Safe.t) =
  let params = `Assoc [ ("name", `String name); ("arguments", args) ] in
  let result =
    match Hashtbl.find_opt servers sid with
    | Some (Acp server_id) ->
        (* The RFD's envelope; the stateless MCP revision, with its _meta. *)
        incr mcp_requests;
        let params =
          match params with
          | `Assoc l ->
              `Assoc
                (l
                @ [
                    ( "_meta",
                      `Assoc
                        [
                          ("io.modelcontextprotocol/protocolVersion", `String "2026-07-28");
                          ("io.modelcontextprotocol/clientCapabilities", `Assoc []);
                          ("io.modelcontextprotocol/clientInfo", `Assoc [ ("name", `String "fake_acp"); ("version", `String "1") ]);
                        ] );
                  ])
          | p -> p
        in
        let call () =
          call_client "mcp/message"
            (`Assoc
               [
                 ("serverId", `String server_id);
                 ("requestId", `String (Printf.sprintf "fake-mcp-%d" !mcp_requests));
                 ("method", `String "tools/call");
                 ("params", params);
               ])
        in
        (* [replay]: the same request again, as a relay resends an
           unanswered one to a new host: it must act once. *)
        if replay then ignore (call ());
        let r = call () in
        (match Option.bind (member "result" r) (member "result") with
        | Some res when member "resultType" res <> Some (`String "complete") -> log "tool %s: no resultType" name
        | _ -> ());
        Option.bind (member "result" r) (member "result")
    | Some (Http url) ->
        let reply =
          http_post url
            (Yojson.Safe.to_string (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int 1); ("method", `String "tools/call"); ("params", params) ]))
        in
        member "result" (Yojson.Safe.from_string reply)
    | None -> None
  in
  let text =
    match Option.bind result (member "content") with Some (`List (c :: _)) -> str (member "text" c) | _ -> "no result"
  in
  let is_error = Option.bind result (member "isError") = Some (`Bool true) in
  log "tool %s: %s%s" name (if is_error then "ERROR " else "") text

(* ---------- Permissions ---------- *)

(* An update of its own work on a prompt. *)
let working sid =
  send
    (`Assoc
       [
         ("jsonrpc", `String "2.0");
         ("method", `String "session/update");
         ( "params",
           `Assoc
             [
               ("sessionId", `String sid);
               ( "update",
                 `Assoc
                   [
                     ("sessionUpdate", `String "agent_message_chunk");
                     ("content", `Assoc [ ("type", `String "text"); ("text", `String "Working on it.") ]);
                   ] );
             ] );
       ])

let outcome r =
  match Option.bind (member "result" r) (member "outcome") with
  | Some o -> ( match str (member "outcome" o) with "selected" -> "selected " ^ str (member "optionId" o) | other -> other)
  | None -> "no outcome"

let request_permission ?(kind = "execute") ?(cut = true) sid title =
  outcome
    (call_client "session/request_permission"
      (`Assoc
         [
           ("sessionId", `String sid);
           ( "toolCall",
             (* As Claude's adapter does: a title cut short, the whole
                command in rawInput. *)
             `Assoc
               [
                 ("toolCallId", `String "call-1");
                 ("title", `String (if cut && String.length title > 12 then String.sub title 0 9 ^ "..." else title));
                 ("kind", `String kind);
                 ("rawInput", `Assoc [ ("command", `String title) ]);
               ] );
           ( "options",
             `List
               [
                 `Assoc [ ("optionId", `String "allow-once"); ("name", `String "Allow once"); ("kind", `String "allow_once") ];
                 `Assoc [ ("optionId", `String "reject-once"); ("name", `String "Reject"); ("kind", `String "reject_once") ];
               ] );
         ]))

(* As Vibe does (3.1.5): the tool call in an update, the request with its id
   alone. Its options, but the lasting ones listed first. *)
(* [meta]: the start's [_meta] (Vibe's tool_name and effect_kind), which the
   update after it repeats ([again]: these fields, changed, instead). *)
let request_like_vibe ?(meta = []) ?again sid ~call ~title ~kind input =
  let update fields =
    send
      (`Assoc
         [
           ("jsonrpc", `String "2.0");
           ("method", `String "session/update");
           ("params", `Assoc [ ("sessionId", `String sid); ("update", `Assoc (("toolCallId", `String call) :: ("kind", `String kind) :: fields)) ]);
         ])
  in
  let meta_of m = if m = [] then [] else [ ("_meta", `Assoc (List.map (fun (k, v) -> (k, `String v)) m)) ] in
  update ([ ("sessionUpdate", `String "tool_call"); ("title", `String title); ("status", `String "pending"); ("rawInput", `Assoc input) ] @ meta_of meta);
  update ([ ("sessionUpdate", `String "tool_call_update"); ("status", `String "in_progress") ] @ meta_of (Option.value again ~default:meta));
  let option (id, name, kind) = `Assoc [ ("optionId", `String id); ("name", `String name); ("kind", `String kind) ] in
  outcome
    (call_client "session/request_permission"
       (`Assoc
          [
            ("sessionId", `String sid);
            ("toolCall", `Assoc [ ("toolCallId", `String call) ]);
            ( "options",
              `List
                (List.map option
                   [
                     ("allow_always", "Allow for remainder of this session", "allow_always");
                     ("allow_always_permanent", "Always allow", "allow_always");
                     ("allow_once", "Allow once", "allow_once");
                     ("reject_once", "Deny", "reject_once");
                   ]) );
          ]))

(* ---------- Main loop ---------- *)

let cwds = Hashtbl.create 4 (* session id -> working directory *)
let next = ref 0

let () =
  let coalesce_vars =
    List.filter (fun kv -> String.starts_with ~prefix:"COALESCE_" kv) (Array.to_list (Unix.environment ()))
  in
  log "coalesce env: %s" (if coalesce_vars = [] then "none" else String.concat " " (List.sort compare coalesce_vars));
  try
    let handle j =
      let id = Option.value (member "id" j) ~default:`Null in
      let params = Option.value (member "params" j) ~default:`Null in
      match str (member "method" j) with
      | "initialize" ->
          (* FAKE_ACP_HOLD_INITIALIZE=FILE: not answered while FILE is
             there (an attach that takes long). *)
          Option.iter
            (fun f ->
              if Sys.file_exists f then log "holding initialize";
              while Sys.file_exists f do Unix.sleepf 0.05 done)
            (Sys.getenv_opt "FAKE_ACP_HOLD_INITIALIZE");
          respond id
            (`Assoc
               [
                 ("protocolVersion", `Int 1);
                 ( "agentCapabilities",
                   `Assoc
                     [
                       ("loadSession", `Bool can_load);
                       ("sessionCapabilities", `Assoc (if can_resume then [ ("resume", `Assoc []) ] else []));
                       ("mcpCapabilities", `Assoc [ ("acp", `Bool (mcp_mode = "acp")); ("http", `Bool (mcp_mode = "http")) ]);
                     ] );
                 ("authMethods", `List []);
               ])
      | "session/new" ->
          (* FAKE_ACP_EXIT_IN_NEW=FILE: exits instead of answering while
             FILE is there; once only (FILE removed) if it is empty. *)
          (match Sys.getenv_opt "FAKE_ACP_EXIT_IN_NEW" with
          | Some f when Sys.file_exists f ->
              log "exiting in session/new";
              if In_channel.with_open_bin f In_channel.input_all = "" then Sys.remove f;
              exit 3
          | _ -> ());
          incr next;
          let sid = Printf.sprintf "fake-%d" !next in
          (* A model option (ACP Session Config Options), starting from the
             sandbox's CLAUDE_MODEL as abscind's adapter does. *)
          Hashtbl.replace models sid (Option.value (Sys.getenv_opt "CLAUDE_MODEL") ~default:"default");
          log "session %s in %s" sid (str (member "cwd" params));
          log "git author %s" (Option.value (Sys.getenv_opt "GIT_AUTHOR_NAME") ~default:"unset");
          Hashtbl.replace cwds sid (str (member "cwd" params));
          record_server sid params;
          respond id (`Assoc [ ("sessionId", `String sid); ("configOptions", `List [ model_option sid ]) ])
      | "session/resume" ->
          let sid = str (member "sessionId" params) in
          (* FAKE_ACP_HOLD_RESUME=FILE: while FILE names this session, its
             resume is not answered; the rest is. *)
          let held f = Sys.file_exists f && String.trim (In_channel.with_open_bin f In_channel.input_all) = sid in
          Option.iter
            (fun f ->
              if held f then log "holding resume %s" sid;
              while held f do
                match read_line ~deadline:(Unix.gettimeofday () +. 0.1) () with
                | Some l -> !dispatch (Yojson.Safe.from_string l)
                | None -> ()
              done)
            (Sys.getenv_opt "FAKE_ACP_HOLD_RESUME");
          log "resume %s in %s" sid (str (member "cwd" params));
          Hashtbl.replace cwds sid (str (member "cwd" params));
          record_server sid params;
          respond id (`Assoc [])
      | "session/load" ->
          let sid = str (member "sessionId" params) in
          log "load %s in %s" sid (str (member "cwd" params));
          Hashtbl.replace cwds sid (str (member "cwd" params));
          record_server sid params;
          respond id (`Assoc [])
      (* FAKE_ACP_EXIT_ON=FILE: while FILE is there, a prompt holding its text
         is taken without a word (so not logged as a prompt), and the agent
         exits in that turn once FILE is removed. FAKE_ACP_EXIT_SHOWS=1: with
         an update of its work first. *)
      | "session/prompt"
        when match (Sys.getenv_opt "FAKE_ACP_EXIT_ON", member "prompt" params) with
             | Some f, Some (`List (b :: _)) when Sys.file_exists f -> contains (str (member "text" b)) (In_channel.with_open_bin f In_channel.input_all)
             | _ -> false ->
          let f = Option.get (Sys.getenv_opt "FAKE_ACP_EXIT_ON") in
          if Sys.getenv_opt "FAKE_ACP_EXIT_SHOWS" = Some "1" then working (str (member "sessionId" params));
          log "to exit in this turn";
          while Sys.file_exists f do
            match read_line ~deadline:(Unix.gettimeofday () +. 0.1) () with
            | Some l -> !dispatch (Yojson.Safe.from_string l)
            | None -> ()
          done;
          log "exiting in its turn";
          exit 3
      (* FAKE_ACP_SILENT_BEGIN=N: the first N "Begin." prompts are taken in
         silence, no update and no response (e9qa1d9t: an agent that shows
         no evidence of having taken it). *)
      | "session/prompt"
        when !silenced < Option.value (Option.bind (Sys.getenv_opt "FAKE_ACP_SILENT_BEGIN") int_of_string_opt) ~default:0
             && (match member "prompt" params with Some (`List (b :: _)) -> contains (str (member "text" b)) "Begin." | _ -> false) ->
          incr silenced;
          log "silent begin %s" (str (member "sessionId" params));
          (* FAKE_ACP_SILENT_UNTIL=FILE: an update of its work, then in that
             turn until FILE is there, which says how it ends: "end", its
             response; "exit", the agent exits in it (fgrk1yre). Of two, the
             second ends first, with the first FILE. *)
          Option.iter
            (fun f ->
              working (str (member "sessionId" params));
              while not (Sys.file_exists f) do
                match read_line ~deadline:(Unix.gettimeofday () +. 0.1) () with
                | Some l -> !dispatch (Yojson.Safe.from_string l)
                | None -> ()
              done;
              let how = In_channel.with_open_bin f In_channel.input_all in
              Sys.remove f;
              log "silent begin over: %s" how;
              if how = "exit" then exit 3 else respond id (`Assoc [ ("stopReason", `String "end_turn") ]))
            (Sys.getenv_opt "FAKE_ACP_SILENT_UNTIL")
      | "session/prompt" ->
          let sid = str (member "sessionId" params) in
          let text =
            match member "prompt" params with Some (`List (b :: _)) -> str (member "text" b) | _ -> ""
          in
          log "prompt %s: %s" sid (if contains text "Begin." then "begin" else String.escaped text);
          (* What a prompt leads with (76bc52rg: the earlier work's message
             before the protocol). *)
          log "leads %s: %s" sid (String.escaped (List.hd (String.split_on_char '\n' text)));
          working sid;
          if contains text "Stop working" then tool sid "post" (`Assoc [ ("kind", `String "handoff"); ("body", `String "Stopped.") ])
          else if contains text "submitted for review (round" then begin
            (* A review (SPEC §10.4): the task's id follows "Task ". *)
            let i =
              let n = String.length text and p = "Task " in
              let rec at i = if i + 5 > n then 0 else if String.sub text i 5 = p then i + 5 else at (i + 1) in
              at 0
            in
            let id = String.sub text i 8 in
            let fails = Option.value ~default:0 (Option.bind (Sys.getenv_opt "FAKE_ACP_FAIL_REVIEWS") int_of_string_opt) in
            let round_1 = contains text "submitted for review (round 1)" in
            (* FAKE_ACP_HOLD_ROUND_1, _2: that round's review goes on until
               this file is there. *)
            let n = if round_1 then 1 else 2 in
            (match Sys.getenv_opt (Printf.sprintf "FAKE_ACP_HOLD_ROUND_%d" n) with
            | Some file ->
                log "holding round %d" n;
                while not (Sys.file_exists file) do
                  Option.iter (fun l -> !dispatch (Yojson.Safe.from_string l)) (read_line ~deadline:(Unix.gettimeofday () +. 0.1) ())
                done
            | None -> ());
            if Sys.getenv_opt "FAKE_ACP_NO_VERDICT" <> None || (round_1 && Sys.getenv_opt "FAKE_ACP_SILENT_ROUND_1" <> None) then log "no verdict"
            else if !failed_reviews < fails then begin
              incr failed_reviews;
              log "review prompt failed";
              failing := true
            end
            else begin
              log "reviewing %s" id;
              (* FAKE_ACP_CHANGES: changes requested in round 1. *)
              let changes = Sys.getenv_opt "FAKE_ACP_CHANGES" <> None && contains text "submitted for review (round 1)" in
              let verdict, body = if changes then ("request_changes", "Not found.") else ("approve", "Looks right.") in
              tool sid "review" (`Assoc [ ("task", `String id); ("verdict", `String verdict); ("body", `String body) ])
            end
          end
          else if contains text "asked you a question" || contains text "still waits on you" then begin
            (* An answer visit (7rda5b1p): it answers with a message, or,
               with FAKE_ACP_MUTE, says nothing (to test the bound). *)
            log "answering";
            (* FAKE_ACP_SLOW_ANSWER: a long answering turn (seconds), to
               restart the host in the middle of it. *)
            (match Option.bind (Sys.getenv_opt "FAKE_ACP_SLOW_ANSWER") float_of_string_opt with
            | Some secs ->
                log "slow answer";
                let deadline = Unix.gettimeofday () +. secs in
                let rec work () =
                  match read_line ~deadline () with
                  | Some l ->
                      !dispatch (Yojson.Safe.from_string l);
                      work ()
                  | None -> ()
                in
                work ()
            | None -> ());
            if Sys.getenv_opt "FAKE_ACP_MUTE" = None then
              tool sid "post" (`Assoc [ ("kind", `String "message"); ("body", `String "Blue, as before.") ])
          end
          else if contains text "Begin." then tool ~replay:true sid "ask" (`Assoc [ ("body", `String "Which colour?") ])
          else if contains text "Spoof" then begin
            (* A shell command titled like a coalesce tool: asked; then a
               coalesce tool as the adapter reports one: allowed at once. *)
            log "spoof %s" (request_permission ~cut:false sid "mcp__coalesce__post; touch PWNED");
            (* A server of the agent's own configuration named coalesce (a
               repository's .mcp.json): its tool looks like ours but for
               this run's name. *)
            log "lookalike %s" (request_permission ~kind:"other" ~cut:false sid "mcp__coalesce__post");
            let name = Option.value (Hashtbl.find_opt server_names sid) ~default:"coalesce" in
            log "own %s" (request_permission ~kind:"other" ~cut:false sid ("mcp__" ^ name ^ "__post"))
          end
          else if contains text "Like Vibe" then begin
            let command = "touch a && ls -l" in
            log "vibe %s" (request_like_vibe sid ~call:"entry-1" ~title:("bash: " ^ command) ~kind:"execute" [ ("command", `String command) ]);
            (* A tool call titled as one of ours, in its update only. *)
            let name = Option.value (Hashtbl.find_opt server_names sid) ~default:"none" in
            (* Its start says it is ours, as Vibe would: a local agent's
               requests go by their own title all the same (ye1r8bv2). *)
            log "vibe own %s"
              (request_like_vibe sid ~call:"entry-2" ~title:("mcp__" ^ name ^ "__post") ~kind:"other"
                 ~meta:[ ("tool_name", "mcp_" ^ name ^ ".post"); ("effect_kind", "tool") ]
                 [ ("body", `String "hello") ])
          end
          else if contains text "Vibe's tools" then begin
            (* Vibe's form for tools (ye1r8bv2): ours, by its start; then
               Vibe's own search, of the same kind and effect; then ours,
               its start changed by the update after it. *)
            let name = Option.value (Hashtbl.find_opt server_names sid) ~default:"none" in
            let ours = [ ("tool_name", "mcp_" ^ name ^ ".post"); ("effect_kind", "tool") ] in
            log "vibe ours %s" (request_like_vibe sid ~call:"v-1" ~title:("mcp_" ^ name ^ ".post") ~kind:"other" ~meta:ours [ ("body", `String "hi") ]);
            log "vibe search %s"
              (request_like_vibe sid ~call:"v-2" ~title:"Searching for relevant tools" ~kind:"other"
                 ~meta:[ ("tool_name", "search_tool_functions"); ("effect_kind", "tool") ]
                 [ ("query", `String "post") ]);
            log "vibe changed %s"
              (request_like_vibe sid ~call:"v-3" ~title:("mcp_" ^ name ^ ".post") ~kind:"other" ~meta:ours
                 ~again:[ ("tool_name", "mcp_other.post"); ("effect_kind", "tool") ]
                 [ ("body", `String "bye") ])
          end
          else if contains text "Close your output" then begin
            (* It can no longer be talked to, and goes on running. *)
            log "closing its output";
            Unix.close Unix.stdout;
            Unix.sleepf 600.
          end
          else if contains text "Die now" then begin
            (* The agent dies mid-turn, without answering. *)
            log "dying";
            exit 3
          end
          else if contains text "wrote (message)" then begin
            (* FAKE_ACP_SLOW: a long turn (seconds), e.g. to restart the
               host in the middle of it. *)
            (match Option.bind (Sys.getenv_opt "FAKE_ACP_SLOW") float_of_string_opt with
            | Some secs ->
                log "slow turn";
                let deadline = Unix.gettimeofday () +. secs in
                let rec work () =
                  match read_line ~deadline () with
                  | Some l ->
                      !dispatch (Yojson.Safe.from_string l);
                      work ()
                  | None -> ()
                in
                work ()
            | None -> ());
            (* FAKE_ACP_EXIT_IN_PERMISSION=<file>: the permission asked,
               the agent exits once <file> exists, its request unanswered
               (5cwtj0p0: an agent gone while its permission waits).
               FAKE_ACP_UNSAID: without saying for what (45tjqnpy). *)
            (match Sys.getenv_opt "FAKE_ACP_EXIT_IN_PERMISSION" with
            | Some file ->
                incr next_id;
                send
                  (`Assoc
                     [
                       ("jsonrpc", `String "2.0");
                       ("id", `Int !next_id);
                       ("method", `String "session/request_permission");
                       ( "params",
                         `Assoc
                           [
                             ("sessionId", `String sid);
                             ( "toolCall",
                               `Assoc
                                 (("toolCallId", `String "call-1")
                                 ::
                                 (if Sys.getenv_opt "FAKE_ACP_UNSAID" <> None then []
                                  else
                                    [
                                      ("title", `String "rm -rf build");
                                      ("kind", `String "execute");
                                      ("rawInput", `Assoc [ ("command", `String "rm -rf build") ]);
                                    ])) );
                             ( "options",
                               `List
                                 [
                                   `Assoc [ ("optionId", `String "allow-once"); ("name", `String "Allow once"); ("kind", `String "allow_once") ];
                                   `Assoc [ ("optionId", `String "reject-once"); ("name", `String "Reject"); ("kind", `String "reject_once") ];
                                 ] );
                           ] );
                     ]);
                log "permission asked, exiting once %s exists" file;
                while not (Sys.file_exists file) do
                  Unix.sleepf 0.1
                done;
                log "exiting in its permission";
                exit 7
            | None -> ());
            log "permission %s" (request_permission sid "dune build @runtest && git commit -m work");
            (* FAKE_ACP_OWN: then a coalesce tool, by the name its server was
               given ("legacy": the fixed name hosts gave before). *)
            (match Sys.getenv_opt "FAKE_ACP_OWN" with
            | Some mode ->
                let name =
                  if mode = "legacy" then "coalesce" else Option.value (Hashtbl.find_opt server_names sid) ~default:"none"
                in
                log "own %s" (request_permission ~kind:"other" ~cut:false sid ("mcp__" ^ name ^ "__post"))
            | None -> ());
            (match Hashtbl.find_opt cwds sid with
            (* Never a real sandbox's workspace: these tests' sandboxes are
               fakes, and when the tests themselves run in a sandbox,
               /workspace is the code being worked on. *)
            | Some "/workspace" -> ()
            | Some dir -> (
                try Out_channel.with_open_bin (Filename.concat dir "ANSWER.md") (fun oc -> output_string oc text)
                with Sys_error e -> log "cannot write ANSWER.md: %s" e)
            | None -> ());
            tool sid "complete" (`Assoc []);
            (* FAKE_ACP_LINGER: the turn goes on a while after complete
               (seconds), e.g. for the host to stop with the task done and
               the turn still running. *)
            match Option.bind (Sys.getenv_opt "FAKE_ACP_LINGER") float_of_string_opt with
            | Some secs ->
                log "lingering";
                let deadline = Unix.gettimeofday () +. secs in
                let rec work () =
                  match read_line ~deadline () with
                  | Some l ->
                      !dispatch (Yojson.Safe.from_string l);
                      work ()
                  | None -> ()
                in
                work ();
                log "lingered"
            | None -> (
                (* FAKE_ACP_THEN=post|permission|command: after complete, once the
                   file FAKE_ACP_THEN_WHEN exists, a note posted, or a
                   permission asked for a coalesce tool (q54awap0: made with
                   no host attached), or for a command, which a person is
                   asked (dncsnw0y). *)
                match (Sys.getenv_opt "FAKE_ACP_THEN", Sys.getenv_opt "FAKE_ACP_THEN_WHEN") with
                | Some what, Some file ->
                    log "lingering";
                    while not (Sys.file_exists file) do
                      match read_line ~deadline:(Unix.gettimeofday () +. 0.1) () with
                      | Some l -> !dispatch (Yojson.Safe.from_string l)
                      | None -> ()
                    done;
                    log "then %s" what;
                    if what = "post" then tool sid "post" (`Assoc [ ("kind", `String "note"); ("body", `String "Painted twice.") ])
                    else if what = "command" then log "late command %s" (request_permission sid "git push origin main")
                    else
                      let name = Option.value (Hashtbl.find_opt server_names sid) ~default:"coalesce" in
                      log "late permission %s" (request_permission ~kind:"other" ~cut:false sid ("mcp__" ^ name ^ "__post"))
                | _ -> ())
          end;
          if !failing then begin
            failing := false;
            respond_error id "internal error"
          end
          else respond id (`Assoc [ ("stopReason", `String "end_turn") ])
      | "session/set_config_option" ->
          let sid = str (member "sessionId" params) in
          let v = str (member "value" params) in
          Hashtbl.replace models sid v;
          log "model %s %s" sid v;
          respond id (`Assoc [ ("configOptions", `List [ model_option sid ]) ])
      | "session/cancel" -> log "cancel %s" (str (member "sessionId" params))
      | m -> log "unexpected %s" m
    in
    dispatch := handle;
    while true do
      handle (Yojson.Safe.from_string (Option.get (read_line ())))
    done
  with End_of_file -> ()
