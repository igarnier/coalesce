(* The agent host (SPEC §10.4), behind [coalesce agent host]: one ACP agent
   process working for one agent principal, driven by that principal's
   notifications. Assigning a ready task to the principal starts a session
   for it (claimed, in its own git worktree); what happens on the board then
   reaches the session as prompts: messages, answers, edits, prerequisites;
   cancelling or reassigning the task ends the session.

   Minimal version (task pyqk31sy): no session/load after a restart (a new
   session is started, primed by the task's log), and permission requests
   are answered by a fixed policy, not routed through the board. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type config = {
  project : string;
  argv : string list;  (** the ACP agent command *)
  repo : string option;  (** the code repository: a git worktree per task *)
  worktrees : string;  (** where worktrees go *)
  permissions : [ `Ask | `Allow | `Deny ];
      (** how permission requests are answered: by asking the sponsor on the
          board, or always allowed, or always rejected *)
  env : (string * string) list;  (** added to the agent's environment *)
}

(* A queued prompt, and the notifications it delivers (acknowledged once
   the turn that delivered them ends). *)
type item = { text : string; acks : string list; close : bool }

type session = {
  task : Id.t;
  sid : string;
  queue : item Eio.Stream.t;
  transcript : Buffer.t;
}

type t = {
  config : config;
  client : C.t;
  me : Principal.t;
  acp : Acp.t;
  sessions : (Id.t, session) Hashtbl.t;
  by_sid : (string, session) Hashtbl.t;
  in_flight : (string, unit) Hashtbl.t;  (** notifications being delivered *)
  pending : (Id.t, (string * bool) option Eio.Promise.u) Hashtbl.t;
      (** permission questions waiting for their answer: the reply's body,
          and whether it closed the question *)
      (** permission questions waiting for an answer, by task *)
  answered : (Id.t * string, unit) Hashtbl.t;
      (** (task, author) of an answer to a permission question, whose
          message_posted is not delivered to the session *)
  sw : Eio.Switch.t;
  load_session : bool;  (** the agent supports session/load *)
  git : string list -> (string, string) result;  (** run git with these arguments: its output *)
  mcp_mode : [ `Acp | `Http of string | `None ];
      (** how sessions reach the coalesce tools: MCP over ACP, HTTP at this
          base URL, or not at all *)
  mcp_servers : (string, Coalesce_mcp.Mcp.t) Hashtbl.t;  (** by serverId (ACP) or URL secret (HTTP) *)
  log : string -> unit;
}

let default_log msg = prerr_endline ("coalesce agent host: " ^ msg)
let errors t what = function Ok x -> Some x | Error e -> t.log (Format.asprintf "%s: %a" what C.pp_error e); None
let ack t ids = if ids <> [] then ignore (errors t "ack" (C.ack t.client (`Ids ids)))

(* ---------- Prompts ---------- *)

(** The agent protocol (docs/agent-protocol.md), below its "---" line, with
    its placeholders filled. *)
let protocol t task =
  let text = Protocol_text.text in
  let body =
    match Str_split.after_rule text with Some b -> b | None -> text
  in
  let sponsor = match t.me.sponsor with Some s -> Handle.to_string s | None -> "your sponsor" in
  List.fold_left
    (fun s (k, v) -> Str_split.replace_all s ~sub:("{{" ^ k ^ "}}") ~by:v)
    body
    [ ("TASK", Id.to_string task); ("PROJECT", t.config.project); ("ME", Handle.to_string t.me.handle); ("SPONSOR", sponsor) ]

(* The latest entry by [author] on [task], to quote in the prompt. *)
let latest_entry t task author =
  match errors t "entries" (C.entries t.client t.config.project (Entry.Task task)) with
  | Some l -> List.find_opt (fun (e : Entry.t) -> Handle.to_string e.author = author) (List.rev l)
  | None -> None

let describe t (n : Notification.t) =
  let field k = List.assoc_opt k n.fields in
  let quote =
    match (n.kind, field "task", field "author") with
    | ("message_posted" | "mentioned" | "replied" | "closed"), Some task, Some author -> (
        match latest_entry t (Id.of_string_exn task) author with
        | Some e -> Printf.sprintf "\n\n%s wrote (%s):\n\n%s" author (Entry.kind_to_string e.kind) e.body
        | None -> "")
    | "task_edited", Some task, _ -> Printf.sprintf "\n\nRe-read it with the context tool (task %s)." task
    | _ -> ""
  in
  Printf.sprintf "[coalesce] %s%s" n.message quote

(* ---------- Sessions ---------- *)

let git t args = t.git args
let worktree t task = Filename.concat t.config.worktrees (Id.to_string task)
let branch task = "coalesce/" ^ Id.to_string task

(* The session's working directory: a worktree of the code repository on
   branch coalesce/<task>, reused if it exists. *)
let workdir t task =
  match t.config.repo with
  | None -> Ok (Sys.getcwd ())
  | Some repo ->
      let dir = worktree t task in
      if Sys.file_exists dir then Ok dir
      else
        match git t [ "-C"; repo; "worktree"; "add"; "-b"; branch task; dir ] with
        | Ok _ -> Ok dir
        | Error _ -> Result.map (fun _ -> dir) (git t [ "-C"; repo; "worktree"; "add"; dir; branch task ])

let max_transcript = 256 * 1024

let save_transcript t s =
  let content = Buffer.contents s.transcript in
  let content =
    if String.length content <= max_transcript then content
    else "…\n" ^ String.sub content (String.length content - max_transcript) max_transcript
  in
  ignore
    (errors t "transcript"
       (C.put_artifact t.client t.config.project (Entry.Task s.task) ("transcripts/" ^ s.sid ^ ".md") content))

(** Once the session's task is done (SPEC §10.4): commit what the agent left
    in the worktree on its branch, under the agent's name, link the branch's
    head from the task and say how to merge it. *)
let integrate t s (v : Task_view.t) =
  match t.config.repo with
  | None -> ()
  | Some repo -> (
      let dir = worktree t s.task and me = Handle.to_string t.me.handle in
      let p = t.config.project in
      let ( let* ) = Result.bind in
      let result =
        let* _ = git t [ "-C"; dir; "add"; "-A" ] in
        let staged = Result.is_error (git t [ "-C"; dir; "diff"; "--cached"; "--quiet" ]) in
        let* _ =
          if staged then
            git t
              [
                "-C"; dir; "-c"; "user.name=" ^ me; "-c"; "user.email=" ^ me ^ "@coalesce"; "commit"; "-q"; "-m";
                Printf.sprintf "%s\n\nCoalesce-Task: %s" v.task.title (Id.to_string s.task);
              ]
          else Ok ""
        in
        let* sha = git t [ "-C"; dir; "rev-parse"; "--short"; "HEAD" ] in
        let* count = git t [ "-C"; repo; "rev-list"; "--count"; "HEAD.." ^ branch s.task ] in
        Ok (String.trim sha, int_of_string_opt (String.trim count) |> Option.value ~default:0)
      in
      match result with
      | Error e -> t.log (Printf.sprintf "%s: cannot commit the work: %s" (Id.to_string s.task) e)
      | Ok (_, 0) ->
          ignore
            (errors t "note"
               (C.post t.client p (Entry.Task s.task) Note
                  (Printf.sprintf "No changes to the code repository: branch %s has nothing to merge." (branch s.task))))
      | Ok (sha, n) ->
          let link = { Task.rel = Task.Commit; target = branch s.task ^ "@" ^ sha } in
          let links = List.filter (fun (l : Task.link) -> l.rel <> Task.Commit || not (String.starts_with ~prefix:(branch s.task ^ "@") l.target)) v.task.links in
          ignore (errors t "link the work" (C.edit_task t.client p s.task { Op.empty_patch with links = Some (links @ [ link ]) }));
          ignore
            (errors t "note"
               (C.post t.client p (Entry.Task s.task) Note
                  (Printf.sprintf
                     "The work is on branch %s (%d commit%s, head %s), in the worktree %s. To review and merge, in %s:\n\n    git log -p HEAD..%s\n    git merge %s"
                     (branch s.task) n (if n = 1 then "" else "s") sha dir repo (branch s.task) (branch s.task)))))

(* One fiber per session: one turn at a time; what arrived meanwhile is
   delivered together as the next prompt. *)
let run_session t s =
  let rec loop () =
    let first = Eio.Stream.take s.queue in
    let rec drain acc = match Eio.Stream.take_nonblocking s.queue with Some i -> drain (i :: acc) | None -> List.rev acc in
    let items = drain [ first ] in
    let text = String.concat "\n\n---\n\n" (List.map (fun i -> i.text) items) in
    let acks = List.concat_map (fun i -> i.acks) items in
    Buffer.add_string s.transcript ("\n\n## Prompt\n\n" ^ text ^ "\n\n## Agent\n\n");
    (match Acp.prompt t.acp ~session:s.sid text with
    | stop -> t.log (Printf.sprintf "%s: turn ended (%s)" (Id.to_string s.task) stop)
    | exception Acp.Rpc_error { message; _ } -> t.log (Printf.sprintf "%s: prompt failed: %s" (Id.to_string s.task) message));
    save_transcript t s;
    ack t acks;
    List.iter (fun id -> Hashtbl.remove t.in_flight id) acks;
    (* The agent completing its task notifies nobody it would hear from:
       look after each turn. *)
    let finished =
      match errors t "task" (C.task t.client t.config.project s.task) with
      | Some v when v.effective_status = Eff.Done ->
          integrate t s v;
          true
      | _ -> false
    in
    if finished || List.exists (fun i -> i.close) items then begin
      Hashtbl.remove t.sessions s.task;
      Hashtbl.remove t.by_sid s.sid;
      (* What was still queued will not be delivered: acknowledge it. *)
      let rest = drain [] in
      let acks = List.concat_map (fun i -> i.acks) rest in
      ack t acks;
      List.iter (fun id -> Hashtbl.remove t.in_flight id) acks;
      t.log (Printf.sprintf "%s: session closed" (Id.to_string s.task))
    end
    else loop ()
  in
  loop ()

let enqueue s item = Eio.Stream.add s.queue item

(** Start a session for [task]: claim it if it is still todo, then prompt
    with the protocol. [acks] are delivered by that first turn. *)
(* Register a session and start its fiber; [transcript] continues an
   earlier one. *)
let register t task sid ~transcript =
  let s = { task; sid; queue = Eio.Stream.create max_int; transcript = Buffer.create 4096 } in
  Buffer.add_string s.transcript transcript;
  Hashtbl.replace t.sessions task s;
  Hashtbl.replace t.by_sid sid s;
  (* A daemon: it waits for prompts forever, and must not keep the host's
     switch from finishing. *)
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
      run_session t s;
      `Stop_daemon);
  s

let fail_session t task what = function
  | Acp.Rpc_error { message; _ } -> t.log (Printf.sprintf "%s: %s failed: %s" (Id.to_string task) what message)
  | e -> raise e

(* The MCP server through which the session of [task] uses coalesce
   (SPEC §10.4, §10.5): the toolset scoped to [task], declared to the agent
   as an "acp" server (MCP over ACP) or at a secret local URL. *)
let mcp_servers_for t task : Yojson.Safe.t list =
  let module Mcp = Coalesce_mcp.Mcp in
  let module Tools = Coalesce_mcp.Tools in
  let on_event = function
    | Tools.Asked id -> t.log (Printf.sprintf "%s: the agent asked a question" (Id.to_string id))
    | Tools.Completed id -> t.log (Printf.sprintf "%s: the agent completed it" (Id.to_string id))
  in
  let server = Tools.server { Tools.client = t.client; project = t.config.project; scope = Some task; on_event } in
  match t.mcp_mode with
  | `None -> []
  | `Acp ->
      let id = "coalesce:" ^ Id.to_string task in
      Hashtbl.replace t.mcp_servers id server;
      [ `Assoc [ ("type", `String "acp"); ("name", `String "coalesce"); ("serverId", `String id) ] ]
  | `Http base ->
      let secret = String.init 32 (fun _ -> "0123456789abcdef".[Random.int 16]) in
      Hashtbl.replace t.mcp_servers secret server;
      [
        `Assoc
          [
            ("type", `String "http");
            ("name", `String "coalesce");
            ("url", `String (base ^ "/mcp/" ^ secret));
            ("headers", `List []);
          ];
      ]

(* A new ACP session for [task], recorded in its field acp.session. *)
let open_session t task ~cwd =
  match Acp.new_session ~mcp_servers:(mcp_servers_for t task) t.acp ~cwd with
  | exception e ->
      fail_session t task "session/new" e;
      None
  | sid ->
      t.log (Printf.sprintf "%s: session %s in %s" (Id.to_string task) sid cwd);
      ignore
        (errors t "record the session"
           (C.edit_task t.client t.config.project task { Op.empty_patch with set_fields = [ ("acp.session", sid) ] }));
      Some sid

(** Start a session for [task]: claim it if it is still todo, then prompt
    with the protocol. [acks] are delivered by that first turn. *)
let start_session t task ~acks =
  let p = t.config.project in
  match errors t "task" (C.task t.client p task) with
  | None -> ack t acks
  | Some v when not (Handle.equal v.task.owner t.me.handle) -> ack t acks
  | Some v -> (
      let claimed =
        match v.task.status with
        | Task.Todo when v.leaf -> Option.is_some (errors t "claim" (C.claim t.client p task ~steal:false))
        | _ -> true
      in
      if not claimed then ack t acks
      else
        match workdir t task with
        | Error e ->
            t.log (Printf.sprintf "%s: no working directory: %s" (Id.to_string task) e);
            ack t acks
        | Ok cwd -> (
            match open_session t task ~cwd with
            | None -> ack t acks
            | Some sid ->
                let s = register t task sid ~transcript:"" in
                enqueue s
                  {
                    text = protocol t task ^ Printf.sprintf "\n\nYour task: %s (%s). Begin." v.task.title (Id.to_string task);
                    acks;
                    close = false;
                  }))

(** Resume the session of [v] (SPEC §10.4), after a restart of the host:
    reattach to it with session/load when the agent supports it, else start
    a new one primed to read the task's log. [prompt] is delivered first
    (with [acks]); without it, the session is told to carry on, unless its
    task waits for an answer. *)
let resume_session t (v : Task_view.t) ~prompt ~acks =
  let task = v.task.id in
  let previous = Task.String_map.find_opt "acp.session" v.task.fields in
  match workdir t task with
  | Error e ->
      t.log (Printf.sprintf "%s: no working directory: %s" (Id.to_string task) e);
      ack t acks;
      None
  | Ok cwd -> (
      let transcript sid =
        match C.artifact t.client t.config.project (Entry.Task task) ("transcripts/" ^ sid ^ ".md") with
        | Ok s -> s
        | Error _ -> ""
      in
      let loaded =
        match previous with
        | Some sid when t.load_session -> (
            (* Updates during the load replay the conversation: the session
               is registered afterwards, so that they are not recorded twice. *)
            match Acp.load_session ~mcp_servers:(mcp_servers_for t task) t.acp ~session:sid ~cwd with
            | () ->
                t.log (Printf.sprintf "%s: session %s resumed" (Id.to_string task) sid);
                Some (register t task sid ~transcript:(transcript sid))
            | exception e ->
                fail_session t task "session/load" e;
                None)
        | _ -> None
      in
      let session, fresh =
        match loaded with
        | Some s -> (Some s, false)
        | None -> (Option.map (fun sid -> register t task sid ~transcript:"") (open_session t task ~cwd), true)
      in
      match session with
      | None ->
          ack t acks;
          None
      | Some s ->
          let restart =
            if fresh then
              protocol t task
              ^ Printf.sprintf
                  "\n\nYour task: %s (%s). You are taking over from an earlier session that was lost: read the task's \
                   log, especially the latest handoff, then continue."
                  v.task.title (Id.to_string task)
            else "[coalesce] The agent host restarted; this session was reattached."
          in
          (* Its own question still waiting on someone else: the reply will
             resume it. *)
          let waiting =
            match v.task.waiting with Some w -> Handle.equal w.by t.me.handle && w.turn = Task.On | None -> false
          in
          (match prompt with
          | Some p -> enqueue s { text = restart ^ "\n\n" ^ p; acks; close = false }
          | None when fresh || not waiting ->
              enqueue s { text = restart ^ (if fresh then "" else " Continue where you left off."); acks; close = false }
          | None -> ack t acks);
          Some s)

(* The task, among [task] and its ancestors, whose session (recorded in
   acp.session) should handle what happens to [task]: owned by the host's
   principal and not closed. *)
let rec resumable t task =
  match errors t "task" (C.task t.client t.config.project task) with
  | None -> None
  | Some v ->
      if
        Handle.equal v.task.owner t.me.handle
        && (not (Eff.is_terminal v.effective_status))
        && Task.String_map.mem "acp.session" v.task.fields
      then Some v
      else match v.task.parent with Some p -> resumable t p | None -> None

(* The session working on [task] or on one of its ancestors (agents create
   subtasks below their task). *)
let rec session_for t task =
  match Hashtbl.find_opt t.sessions task with
  | Some s -> Some s
  | None -> (
      match errors t "task" (C.task t.client t.config.project task) with
      | Some { task = { parent = Some p; _ }; _ } -> session_for t p
      | _ -> None)

let resolve_pending t task answer =
  match Hashtbl.find_opt t.pending task with
  | Some r ->
      Hashtbl.remove t.pending task;
      Eio.Promise.resolve r answer
  | None -> ()

let stop_session t s ~reason ~acks =
  resolve_pending t s.task None;
  Acp.cancel t.acp ~session:s.sid;
  enqueue s
    {
      text =
        Printf.sprintf "[coalesce] %s. Stop working on it: post a short handoff on %s, then end your turn." reason
          (Id.to_string s.task);
      acks;
      close = true;
    }

(* ---------- Notifications ---------- *)

let handle t (n : Notification.t) =
  let field k = List.assoc_opt k n.fields in
  let me = Handle.to_string t.me.handle in
  let task = Option.bind (field "task") (fun s -> Result.to_option (Id.of_string s)) in
  let acks = [ n.id ] in
  match (n.kind, task) with
  | _, None -> ack t acks
  | ("replied" | "closed"), Some id when Hashtbl.mem t.pending id ->
      (* The answer to a permission question: back to the agent, not as a
         prompt. *)
      let author = field "author" in
      let body =
        Option.bind author (fun a -> latest_entry t id a) |> Option.map (fun (e : Entry.t) -> e.body)
      in
      Option.iter (fun a -> Hashtbl.replace t.answered (id, a) ()) author;
      resolve_pending t id (Option.map (fun b -> (b, n.kind = "closed")) body);
      ack t acks
  | "message_posted", Some id when (match field "author" with Some a -> Hashtbl.mem t.answered (id, a) | None -> false) ->
      Hashtbl.remove t.answered (id, Option.get (field "author"));
      ack t acks
  | "owner_changed", Some id when field "owner" = Some me -> (
      match Hashtbl.find_opt t.sessions id with
      | Some _ -> ack t acks
      | None -> (
          match errors t "task" (C.task t.client t.config.project id) with
          | Some v when v.readiness = Some "ready" || v.task.status = Task.In_progress -> start_session t id ~acks
          | _ ->
              (* Blocked (or not a leaf): task_ready will start it. *)
              ack t acks))
  | "owner_changed", Some id -> (
      match Hashtbl.find_opt t.sessions id with
      | Some s -> stop_session t s ~reason:(Printf.sprintf "%s was reassigned to %s" (Id.to_string id) (Option.value (field "owner") ~default:"someone else")) ~acks
      | None -> ack t acks)
  | "task_cancelled", Some id -> (
      match Hashtbl.find_opt t.sessions id with
      | Some s -> stop_session t s ~reason:(Id.to_string id ^ " was cancelled") ~acks
      | None -> (
          (* A subtask: tell the session working above it. *)
          match session_for t id with
          | Some s -> enqueue s { text = describe t n; acks; close = false }
          | None -> ack t acks))
  | "task_ready", Some id when not (Hashtbl.mem t.sessions id) && session_for t id = None ->
      start_session t id ~acks
  | _, Some id -> (
      match session_for t id with
      | Some s -> enqueue s { text = describe t n; acks; close = false }
      | None -> (
          (* No live session (the host restarted): resume the one that owns
             this task, if any, and deliver it there. *)
          match resumable t id with
          | Some v -> ignore (resume_session t v ~prompt:(Some (describe t n)) ~acks)
          | None -> ack t acks))

(** Choice labels for permission options (SPEC §5.1 limits): the option's
    name on one line, cut to fit (at a UTF-8 character boundary, with "…"),
    numbered when two would collide; at most [Entry.max_choices]. *)
let choice_labels (options : Acp.option_ list) =
  let max = Entry.max_choice_length in
  let one_line s = String.trim (String.map (function '\n' | '\r' | '\t' -> ' ' | c -> c) s) in
  let cut s n =
    if String.length s <= n then s
    else
      (* Back up to the start of a UTF-8 character. *)
      let rec start i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then start (i - 1) else i in
      String.sub s 0 (start (n - 3)) ^ "…"
  in
  let used = Hashtbl.create 8 in
  List.filteri (fun i _ -> i < Entry.max_choices) options
  |> List.mapi (fun i (o : Acp.option_) ->
         let base = match one_line o.name with "" -> "Option " ^ string_of_int (i + 1) | n -> n in
         let label = cut base max in
         let label =
           if Hashtbl.mem used label then cut base (max - 5) ^ Printf.sprintf " (%d)" (i + 1) else label
         in
         Hashtbl.replace used label ();
         (label, o))

(** A permission request from the session [sid] (SPEC §10.4): with [`Ask],
    a question on its task whose choices are the request's options, asked
    of the sponsor; the answer, matched to an option by name, goes back to
    the agent. Any other answer rejects. *)
let ask_permission t ~sid (p : Acp.permission) =
  let pick kinds = List.find_map (fun (o : Acp.option_) -> if List.mem o.kind kinds then Some o.option_id else None) p.options in
  let reject () = pick [ "reject_once"; "reject_always" ] in
  (* The coalesce tools enforce their own rules (scope): always allowed. *)
  let own_tool = String.starts_with ~prefix:"mcp__coalesce__" p.title in
  if own_tool then pick [ "allow_once"; "allow_always" ]
  else
  match t.config.permissions with
  | `Allow -> pick [ "allow_once"; "allow_always" ]
  | `Deny -> reject ()
  | `Ask -> (
      match Hashtbl.find_opt t.by_sid sid with
      | None -> reject ()
      | Some s -> (
          (* Each option as a valid choice (§5.1: one line, at most 100
             bytes, distinct); the answer is matched back through [labels]. *)
          let labels = choice_labels p.options in
          let choices = List.map fst labels in
          let long = List.filter (fun ((l, o) : string * Acp.option_) -> l <> o.name) labels in
          let body =
            Printf.sprintf "The agent asks permission to run:\n\n    %s\n\nAnswer with one of the choices (anything else rejects).%s"
              (String.concat "\n    " (String.split_on_char '\n' p.title))
              (String.concat ""
                 (List.map (fun ((l, o) : string * Acp.option_) -> Printf.sprintf "\n\n%s: %s" l o.name) long))
          in
          let promise, resolver = Eio.Promise.create () in
          Hashtbl.replace t.pending s.task resolver;
          match C.post ~choices t.client t.config.project (Entry.Task s.task) Question body with
          | Error e ->
              Hashtbl.remove t.pending s.task;
              t.log (Format.asprintf "permission question: %a" C.pp_error e);
              reject ()
          | Ok _ -> (
              t.log (Printf.sprintf "%s: permission asked: %s" (Id.to_string s.task) p.title);
              match Eio.Promise.await promise with
              | None -> None
              | Some (answer, closed) -> (
                  let norm x = String.lowercase_ascii (String.trim x) in
                  match List.find_opt (fun (l, _) -> norm l = norm answer) labels with
                  | Some (_, o) ->
                      (* A choice: that closed the question. *)
                      t.log (Printf.sprintf "%s: permission answered: %s" (Id.to_string s.task) o.name);
                      Some o.option_id
                  | None ->
                      (* Any other reply rejects, and the host, which asked,
                         closes the question (§5.1), unless the reply did. *)
                      (match
                         C.post ~resolve:(not closed) t.client t.config.project (Entry.Task s.task) Note
                           "Permission rejected: the reply was not one of the choices."
                       with
                      | Ok _ -> ()
                      | Error e -> t.log (Format.asprintf "closing the permission question: %a" C.pp_error e));
                      reject ()))))

(** Run until cancelled: wait for notifications (long-poll) and handle each
    once; a notification stays in the inbox until the turn delivering it
    ends. *)
let run ?(log = default_log) ~sw ~net ~process_mgr ~clock ~client ~server config =
  let me = match C.whoami client with Ok p -> p | Error e -> failwith (Format.asprintf "%a" C.pp_error e) in
  let sessions = Hashtbl.create 8 and by_sid = Hashtbl.create 8 in
  let on_update ~session = function
    | Acp.Message_chunk s -> (
        match Hashtbl.find_opt by_sid session with Some s' -> Buffer.add_string s'.transcript s | None -> ())
    | Acp.Other _ -> ()
  in
  let host = ref None in
  let on_permission ~session (p : Acp.permission) =
    match !host with Some t -> ask_permission t ~sid:session p | None -> None
  in
  (* The agent gets no coalesce credential (it uses the tools the host
     serves): no COALESCE_* variable from the host's environment. *)
  let env =
    let inherited =
      List.filter (fun kv -> not (String.starts_with ~prefix:"COALESCE_" kv)) (Array.to_list (Unix.environment ()))
    in
    let overrides =
      (* Nor through the CLI's default configuration file, which may hold
         the token of the human running the host. *)
      [ ("COALESCE_CONFIG", "/dev/null") ]
      @ config.env
      (* The agent's own commits are its, not those of the human whose git
         configuration it inherits. *)
      @ List.concat_map
          (fun who ->
            [
              ("GIT_" ^ who ^ "_NAME", Handle.to_string me.handle);
              ("GIT_" ^ who ^ "_EMAIL", Handle.to_string me.handle ^ "@coalesce");
            ])
          [ "AUTHOR"; "COMMITTER" ]
    in
    let keys = List.map fst overrides in
    Array.of_list
      (List.filter
         (fun kv -> match String.index_opt kv '=' with Some i -> not (List.mem (String.sub kv 0 i) keys) | None -> true)
         inherited
      @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)
  in
  let mcp_servers = Hashtbl.create 8 in
  (* This agent process's connection, in the idempotency keys of its tool
     calls: a request replayed on the same connection (same requestId)
     writes nothing twice (SPEC §9.2). *)
  let connection = String.init 16 (fun _ -> "0123456789abcdef".[Random.int 16]) in
  let on_mcp ~server msg =
    (* MCP over ACP speaks the stateless revision only (the RFD's binding). *)
    match Hashtbl.find_opt mcp_servers server with
    | None -> `No_server
    | Some s -> (
        let handle () = Coalesce_mcp.Mcp.handle ~era:Coalesce_mcp.Mcp.Modern s msg in
        let reply =
          match msg with
          | `Assoc l -> (
              match List.assoc_opt "id" l with
              | Some (`String rid) -> C.with_idempotency (String.concat ":" [ connection; server; rid ]) handle
              | _ -> handle ())
          | _ -> handle ()
        in
        match reply with Some r -> `Reply r | None -> `No_reply)
  in
  let acp, _proc =
    Acp.start ~sw ~process_mgr ~env ~on_update ~on_permission ~on_mcp ~log:(fun m -> log ("agent: " ^ m)) config.argv
  in
  let info = Acp.initialize acp in
  let mcp_mode =
    if info.mcp_acp then `Acp
    else if info.mcp_http then `Http (Mcp_http.start ~sw ~net ~log mcp_servers)
    else `None
  in
  log
    (Printf.sprintf "%s on %s, as %s (agent %s session/load; coalesce tools %s)" config.project server
       (Handle.to_string me.handle)
       (if info.load_session then "supports" else "without")
       (match mcp_mode with
       | `Acp -> "over ACP"
       | `Http base -> "at " ^ base
       | `None -> "unavailable: the agent supports neither MCP over ACP nor HTTP"));
  let t =
    {
      config;
      client;
      me;
      acp;
      sessions;
      by_sid;
      in_flight = Hashtbl.create 16;
      pending = Hashtbl.create 4;
      answered = Hashtbl.create 4;
      mcp_mode;
      mcp_servers;
      sw;
      load_session = info.load_session;
      git =
        (fun args ->
          let out = Buffer.create 64 and err = Buffer.create 64 in
          match
            Eio.Process.run process_mgr ~stdout:(Eio.Flow.buffer_sink out) ~stderr:(Eio.Flow.buffer_sink err) ("git" :: args)
          with
          | () -> Ok (Buffer.contents out)
          | exception e -> Error (Printexc.to_string e ^ "\n" ^ Buffer.contents err));
      log;
    }
  in
  host := Some t;
  (* Sessions of an earlier run: the tasks this principal has in progress
     with a recorded session. *)
  (match
     C.tasks client config.project
       { C.no_filter with owner = Some me.handle; status = Some "in_progress" }
   with
  | Error e -> log (Format.asprintf "listing tasks in progress: %a" C.pp_error e)
  | Ok l ->
      List.iter
        (fun (v : Task_view.t) ->
          if Task.String_map.mem "acp.session" v.task.fields && not (Hashtbl.mem t.sessions v.task.id) then
            ignore (resume_session t v ~prompt:None ~acks:[]))
        l);
  let rec loop backoff =
    match C.inbox ~project:config.project ~wait:60 client with
    | Error e ->
        log (Format.asprintf "inbox: %a" C.pp_error e);
        Eio.Time.sleep clock backoff;
        loop (Float.min 60. (backoff *. 2.))
    | Ok l ->
        List.iter
          (fun (n : Notification.t) ->
            if not (Hashtbl.mem t.in_flight n.id) then begin
              Hashtbl.replace t.in_flight n.id ();
              handle t n
            end)
          l;
        (* Everything still in the inbox is being delivered: wait for new
           ones without spinning. *)
        if l <> [] && List.for_all (fun (n : Notification.t) -> Hashtbl.mem t.in_flight n.id) l then
          Eio.Time.sleep clock 1.;
        loop 1.
  in
  loop 1.
