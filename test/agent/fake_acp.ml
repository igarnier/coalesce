(* A fake ACP agent (JSON-RPC over stdio) for the agent host's tests. It
   works through the real CLI ($COALESCE_EXE, configured by the host's
   COALESCE_* variables), and records what it receives in $FAKE_ACP_LOG:

   - first prompt of a session ("... (ID). Begin."): asks a question on ID;
   - a prompt quoting a message ("wrote (message)"): writes ANSWER.md in
     the session's directory, then completes the task;
   - "Stop working": posts a handoff. *)

let log_file = Sys.getenv "FAKE_ACP_LOG"
let can_load = Sys.getenv_opt "FAKE_ACP_LOAD" = Some "1"
let exe = Sys.getenv "COALESCE_EXE"

let log fmt =
  Printf.ksprintf
    (fun s -> Out_channel.with_open_gen [ Open_append; Open_creat ] 0o644 log_file (fun oc -> output_string oc (s ^ "\n")))
    fmt

let send j =
  print_string (Yojson.Safe.to_string j ^ "\n");
  flush stdout

let respond id result = send (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ])
let member k = function `Assoc l -> List.assoc_opt k l | _ -> None
let str = function Some (`String s) -> s | _ -> ""

let contains s sub =
  let n = String.length sub in
  let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
  at 0

let coalesce args =
  let cmd = Filename.quote_command exe args in
  let code = Sys.command (cmd ^ " >/dev/null 2>&1") in
  log "ran coalesce %s: %d" (String.concat " " args) code

(* The task id in "Your task: TITLE (ID). Begin." *)
let task_of_begin text =
  match String.rindex_opt text '(' with
  | Some i when i + 9 < String.length text -> String.sub text (i + 1) 8
  | _ -> ""

(* Ask the client for permission and wait for its answer: the outcome, as
   "selected <optionId>" or "cancelled". *)
let request_permission sid title =
  let id = 1000 in
  send
    (`Assoc
       [
         ("jsonrpc", `String "2.0");
         ("id", `Int id);
         ("method", `String "session/request_permission");
         ( "params",
           `Assoc
             [
               ("sessionId", `String sid);
               ("toolCall", `Assoc [ ("toolCallId", `String "call-1"); ("title", `String title) ]);
               ( "options",
                 `List
                   [
                     `Assoc [ ("optionId", `String "allow-once"); ("name", `String "Allow once"); ("kind", `String "allow_once") ];
                     `Assoc [ ("optionId", `String "reject-once"); ("name", `String "Reject"); ("kind", `String "reject_once") ];
                   ] );
             ] );
       ]);
  let rec wait () =
    let j = Yojson.Safe.from_string (input_line stdin) in
    match (member "id" j, member "result" j) with
    | Some (`Int i), Some r when i = id -> (
        match member "outcome" r with
        | Some o -> (
            match str (member "outcome" o) with
            | "selected" -> "selected " ^ str (member "optionId" o)
            | other -> other)
        | None -> "no outcome")
    | _ ->
        log "while waiting for permission: %s" (Yojson.Safe.to_string j);
        wait ()
  in
  wait ()

let tasks = Hashtbl.create 4 (* session id -> task id *)
let cwds = Hashtbl.create 4 (* session id -> working directory *)
let next = ref 0

let () =
  try
    while true do
      let line = input_line stdin in
      let j = Yojson.Safe.from_string line in
      let id = Option.value (member "id" j) ~default:`Null in
      let params = Option.value (member "params" j) ~default:`Null in
      match str (member "method" j) with
      | "initialize" ->
          respond id
            (`Assoc
               [
                 ("protocolVersion", `Int 1);
                 ("agentCapabilities", `Assoc [ ("loadSession", `Bool can_load) ]);
                 ("authMethods", `List []);
               ])
      | "session/new" ->
          incr next;
          let sid = Printf.sprintf "fake-%d" !next in
          log "session %s in %s" sid (str (member "cwd" params));
          log "git author %s" (Option.value (Sys.getenv_opt "GIT_AUTHOR_NAME") ~default:"unset");
          Hashtbl.replace cwds sid (str (member "cwd" params));
          respond id (`Assoc [ ("sessionId", `String sid) ])
      | "session/prompt" ->
          let sid = str (member "sessionId" params) in
          let text =
            match member "prompt" params with
            | Some (`List (b :: _)) -> str (member "text" b)
            | _ -> ""
          in
          if contains text "Begin." then Hashtbl.replace tasks sid (task_of_begin text)
          else if (not (Hashtbl.mem tasks sid)) && String.length text >= 19 && String.sub text 0 11 = "[coalesce] " then
            (* A reattached session: the task is in the notification. *)
            Hashtbl.replace tasks sid (String.sub text 11 8);
          let task = Option.value (Hashtbl.find_opt tasks sid) ~default:"" in
          log "prompt %s %s: %s" sid task (if contains text "Begin." then "begin" else String.escaped text);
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
               ]);
          if contains text "Stop working" then coalesce [ "post"; task; "--kind"; "handoff"; "--body"; "Stopped." ]
          else if contains text "Begin." then coalesce [ "post"; task; "--kind"; "question"; "--body"; "Which colour?" ]
          else if contains text "wrote (message)" then begin
            log "permission %s" (request_permission sid "git commit -m work");
            (* Some work in the session's directory, left uncommitted. *)
            (match Hashtbl.find_opt cwds sid with
            | Some dir -> Out_channel.with_open_bin (Filename.concat dir "ANSWER.md") (fun oc -> output_string oc text)
            | None -> ());
            coalesce [ "task"; "done"; task ]
          end;
          respond id (`Assoc [ ("stopReason", `String "end_turn") ])
      | "session/load" ->
          let sid = str (member "sessionId" params) in
          log "load %s in %s" sid (str (member "cwd" params));
          Hashtbl.replace cwds sid (str (member "cwd" params));
          respond id (`Assoc [])
      | "session/cancel" -> log "cancel %s" (str (member "sessionId" params))
      | m -> log "unexpected %s" m
    done
  with End_of_file -> ()
