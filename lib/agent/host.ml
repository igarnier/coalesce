(* The agent host (SPEC §10.4), behind [coalesce agent host]: one ACP agent
   process working for one agent principal, driven by that principal's
   notifications. Assigning a ready task to the principal starts a session
   for it (claimed, in its own git worktree); what happens on the board then
   reaches the session as prompts: messages, answers, edits, prerequisites;
   cancelling or reassigning the task ends the session.

   The agent is one local process for every session, or (with sandboxes)
   one per task, each in its relay-mode sandbox, reached over the attach
   transport; the host then also keeps the sandboxes (Sandbox.run).

   Minimal version (task pyqk31sy): no session/load after a restart (a new
   session is started, primed by the task's log), and permission requests
   are answered by a fixed policy, not routed through the board. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

(** Sessions in sandboxes (SPEC §10.4, Sandboxes): each task's agent runs
    in its own relay-mode sandbox on [control], reached over the attach
    transport; the host keeps the sandboxes too ([spec]). *)
type sandboxes = {
  control : Sandbox.control;
  forge : (url:string -> (Coalesce_forge.Forge.t, string) result) option;
      (** pull requests (SPEC §10.4): the forge client for the project's
          repository (its URL), or why there is none *)
  spec : Sandbox.config;
  state_file : string;
  follow : float;  (** seconds between looks at the project's base branch (a fetch) *)
      (** where the host keeps, per task, its agent's channel, session and
          prompt in flight, for its next run (a restart while a turn runs) *)
}

(* That state, per task. [prompt]: the id (JSON text) of the session/prompt
   in flight. *)
type agent_state = {
  channel : string;
  session : string;
  prompt : string option;
  acks : string list;  (** the notifications the prompt in flight delivers *)
  permission : string option;
      (** the request id of the permission question last asked: a request
          with this id is the same one, sent again *)
  tools_name : string option;
      (** the name the session knows the coalesce tools' server by
          ([session_tools]): a session still live in its agent after a
          restart of the host keeps it *)
}

type config = {
  project : string;
  argv : string list;  (** the ACP agent command (without [sandboxes]) *)
  sandboxes : sandboxes option;
  repo : string option;  (** the code repository: a git worktree per task *)
  worktrees : string;  (** where worktrees go *)
  permissions : [ `Auto | `Ask | `Allow | `Deny ];
      (** how permission requests are answered: by asking the sponsor on the
          board, or always allowed, or always rejected; [`Auto]: allowed in
          a sandbox whose egress is an allow-list, asked otherwise *)
  env : (string * string) list;  (** added to the agent's environment *)
  profile : string option;
      (** the principal's profile this configuration comes from (§9.2,
          Profiles): followed while the host runs *)
  model : string option;  (** the model sessions run on (the profile's); none: the agent's own *)
}

type policy = [ `Auto | `Ask | `Allow | `Deny ]

let policy_of_string = function "ask" -> `Ask | "allow" -> `Allow | "deny" -> `Deny | _ -> `Auto

(* A queued prompt, and the notifications it delivers (acknowledged once
   the turn that delivered them ends). *)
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

type t = {
  config : config;
  client : C.t;
  me : Principal.t;
  mutable link_for : Id.t -> link option;
      (** the agent connection for a task's session: the local agent, or
          its sandbox's (attached on demand) *)
  busy : (Id.t, unit) Hashtbl.t;  (** tasks whose session is in a turn *)
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  state : (Id.t, agent_state) Hashtbl.t;  (** with sandboxes: see {!sandboxes} *)
  stale : (string, Id.t * unit Eio.Promise.t * unit Eio.Promise.u) Hashtbl.t;
      (** turns an earlier run of the host started and did not see end, by
          prompt id: resolved when their response comes (as stale) *)
  mutable poke : unit -> unit;  (** asks the sandbox reconciler for a pass *)
  mutable export_done : session -> unit;
  mutable verdict_given : Id.t -> approve:bool -> string -> unit;
      (** the agent reviewed a task: its verdict on the task's pull request
          too (SPEC §10.4) *)
      (** with sandboxes, after each turn: export and push the work of the
          session's workstream's tasks that are done (SPEC §10.4, Code) *)
  sessions : (Id.t, session) Hashtbl.t;
  by_sid : (string, session) Hashtbl.t;  (** by {!sid_key} *)
  review_sessions : (Id.t, unit) Hashtbl.t;  (** sessions reviewing someone else's task (SPEC §10.4, Reviews) *)
  feedback : (Id.t, string) Hashtbl.t;
      (** review feedback for a task's session (SPEC §10.4, Pull requests),
          delivered as a prompt once the session is live *)
  fed : (Id.t, unit) Hashtbl.t;  (** tasks whose feedback this run delivered *)
  in_flight : (string, Notification.t) Hashtbl.t;  (** notifications being delivered *)
  failures : (string, int) Hashtbl.t;  (** notifications whose handling raised, how many times *)
  mutable held : string list;
  retry_now : Eio.Condition.t;  (** handle the held notifications now (an agent became reachable) *)
  mutable retry_asked : bool;  (** [retry_now] was signalled while the retry loop was busy: not lost *)
  pending_resume : (Id.t, Task_view.t) Hashtbl.t;
      (** sessions of an earlier run waiting for their agent (sandbox) *)
  answers : (string * Id.t, unit) Hashtbl.t;
      (** (commit, task) of a reply to, or the closing of, the agent's
          question: that entry's message_posted or mentioned (same commit)
          is the same answer, not delivered again *)
  delivered : (string, Id.t) Hashtbl.t;
      (** notifications (and their task) that a turn an earlier run left
          running delivered: not handled again while it may still end *)
      (** notifications (in [in_flight]) for a task without an agent now (its
          sandbox suspended or not yet running): handled again later *)
  mutable permissions : policy;  (** the policy now: the configuration's, then the profile's *)
  mutable sandbox_spec : Sandbox.config option;  (** the sandboxes' settings now, likewise *)
  mutable model : string option;  (** the model sessions should run on now, likewise *)
  pending : (Id.t, (string * bool) option Eio.Promise.u) Hashtbl.t;
  asking : (Id.t, Eio.Mutex.t) Hashtbl.t;
      (** one permission question at a time per task (it holds one open
          question): a second request waits for the first (84jyqfmf §2.3) *)
      (** permission questions waiting for their answer: the reply's body,
          and whether it closed the question *)
      (** permission questions waiting for an answer, by task *)
  answered : (Id.t * string, unit) Hashtbl.t;
      (** (task, author) of an answer to a permission question, whose
          message_posted is not delivered to the session *)
  sw : Eio.Switch.t;
  git : string list -> (string, string) result;  (** run git with these arguments: its output *)
  mcp_servers : (string, Coalesce_mcp.Mcp.t) Hashtbl.t;  (** by serverId (ACP) or URL secret (HTTP) *)
  session_tools : (Id.t, string * Coalesce_mcp.Mcp.t) Hashtbl.t;
      (** by task: the name its session knows the coalesce tools' server
          by, new at each session/new, load and resume (coalesce_<random>),
          and that server. Its tools, mcp__<name>__<tool>, cannot be named
          by a server of the agent's own configuration: not one written
          before (a repository's .mcp.json), nor one an agent plants for a
          later session, always a session behind (84jyqfmf §2.2) *)
  log : string -> unit;
}

let sid_key (l : link) sid = l.conn ^ "\n" ^ sid

(* Held notifications keep their order. *)
let hold t id = if not (List.mem id t.held) then t.held <- id :: t.held

(* A notification id is <commit>-<index>: the events of one revision share
   the commit. *)
let commit_of id = match String.rindex_opt id '-' with Some i -> String.sub id 0 i | None -> id

(* ---------- State across runs (with sandboxes) ---------- *)

let load_state file =
  let tbl = Hashtbl.create 8 in
  (match Yojson.Safe.from_file file with
  | `Assoc tasks ->
      List.iter
        (fun (id, v) ->
          let str k = match v with `Assoc l -> ( match List.assoc_opt k l with Some (`String s) -> Some s | _ -> None) | _ -> None in
          match (Id.of_string id, str "channel", str "session") with
          | Ok id, Some channel, Some session ->
              let acks =
                match v with
                | `Assoc l -> (
                    match List.assoc_opt "acks" l with
                    | Some (`List a) -> List.filter_map (function `String s -> Some s | _ -> None) a
                    | _ -> [])
                | _ -> []
              in
              Hashtbl.replace tbl id { channel; session; prompt = str "prompt"; acks; permission = str "permission"; tools_name = str "tools_name" }
          | _ -> ())
        tasks
  | _ -> ()
  | exception (Sys_error _ | Yojson.Json_error _) -> ());
  tbl

let save_state t =
  match t.config.sandboxes with
  | None -> ()
  | Some sb -> (
      let json =
        `Assoc
          (Hashtbl.fold
             (fun id a acc ->
               ( Id.to_string id,
                 `Assoc
                   ([ ("channel", `String a.channel); ("session", `String a.session) ]
                   @ (match a.prompt with Some p -> [ ("prompt", `String p) ] | None -> [])
                   @ (if a.acks = [] then [] else [ ("acks", `List (List.map (fun x -> `String x) a.acks)) ])
                   @ (match a.permission with Some p -> [ ("permission", `String p) ] | None -> [])
                   @ match a.tools_name with Some n -> [ ("tools_name", `String n) ] | None -> []) )
               :: acc)
             t.state [])
      in
      let tmp = sb.state_file ^ ".tmp" in
      try
        (try Sys.mkdir (Filename.dirname sb.state_file) 0o700 with Sys_error _ -> ());
        Yojson.Safe.to_file tmp json;
        Sys.rename tmp sb.state_file
      with Sys_error e -> t.log ("saving the host's state: " ^ e))

let set_state t task f =
  if t.config.sandboxes <> None then begin
    (match f (Hashtbl.find_opt t.state task) with
    | Some a -> Hashtbl.replace t.state task a
    | None -> Hashtbl.remove t.state task);
    save_state t
  end

let default_log msg = prerr_endline ("coalesce agent host: " ^ msg)
let errors t what = function Ok x -> Some x | Error e -> t.log (Format.asprintf "%s: %a" what C.pp_error e); None
let ack t ids = if ids <> [] then ignore (errors t "ack" (C.ack t.client (`Ids ids)))

(* The notifications the turn an earlier run left running on [task]
   delivered: acknowledged once it ends ([~ended:true]), or handled again
   when it was lost. *)
let settle_delivered t task ~ended =
  let ids = Hashtbl.fold (fun id task' acc -> if Id.equal task task' then id :: acc else acc) t.delivered [] in
  List.iter (Hashtbl.remove t.delivered) ids;
  if ended then ack t ids

(* The turn an earlier run left running on [task], if any: done once its
   stale response comes, or the agent goes. *)
let stale_turn t task =
  Hashtbl.fold (fun _ (task', p, _) acc -> if Id.equal task task' then Some p else acc) t.stale None

let end_stale t task =
  settle_delivered t task ~ended:false;
  Hashtbl.filter_map_inplace
    (fun _ ((task', p, u) as e) ->
      if Id.equal task task' then (
        if not (Eio.Promise.is_resolved p) then Eio.Promise.resolve u ();
        None)
      else Some e)
    t.stale


(* ---------- Prompts ---------- *)

(** The agent protocol (docs/agent-protocol.md), below its "---" line, with
    its placeholders filled. *)
let protocol t task =
  let text = Protocol_text.text in
  let body =
    match Str_split.after_rule text with Some b -> b | None -> text
  in
  let body = Str_split.variant ~keep:(if t.config.sandboxes <> None then "sandbox" else "local") body in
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
    | ("message_posted" | "mentioned" | "replied" | "closed" | "asked"), Some task, Some author -> (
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
  match (t.config.sandboxes, t.config.repo) with
  | Some _, _ -> Ok "/workspace" (* the sandbox's workspace volume *)
  | None, None -> Ok (Sys.getcwd ())
  | None, Some repo ->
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
  match (t.config.sandboxes, t.config.repo) with
  | Some _, _ -> (* Exported and pushed after the turn (export_done). *) ()
  | None, None -> ()
  | None, Some repo -> (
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
                (* The agent as the author: --author, since GIT_AUTHOR_* in
                   the host's environment (a sandbox's, say) would win over
                   -c user.name. The committer is whoever runs the host. *)
                "-C"; dir; "-c"; "user.name=" ^ me; "-c"; "user.email=" ^ me ^ "@coalesce"; "commit"; "-q";
                "--author=" ^ me ^ " <" ^ me ^ "@coalesce>"; "-m";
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
let forget_session t s =
  Hashtbl.remove t.sessions s.task;
  Hashtbl.remove t.session_tools s.task;
  Hashtbl.remove t.by_sid (sid_key s.link s.sid);
  set_state t s.task (fun _ -> None);
  (* Its sandbox may go now. *)
  t.poke ()

let stale_timeout = 1800.

(* The retry loop, now (or as soon as it is done with its current round). *)
let wake_retry t =
  t.retry_asked <- true;
  Eio.Condition.broadcast t.retry_now

(* A session given up (its agent gone, or its fiber failed): what it held
   (the turn in progress, [queued], whatever else is queued) is held, to be
   handled again; the session is forgotten; the retry loop resumes the
   task with a new one. *)
let abandon t s ~queued =
  List.iter (fun i -> List.iter (hold t) i.acks) queued;
  List.iter (hold t) s.delivering;
  s.delivering <- [];
  let rec drain () =
    match Eio.Stream.take_nonblocking s.queue with
    | Some i ->
        List.iter (hold t) i.acks;
        drain ()
    | None -> ()
  in
  drain ();
  forget_session t s;
  wake_retry t

(* A step after a turn (saving its transcript, exporting, integrating):
   its failure is logged, and the session goes on (the export is retried by
   the host's loop). *)
let after_turn t s what f =
  try f () with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e -> t.log (Printf.sprintf "%s: %s failed: %s" (Id.to_string s.task) what (Printexc.to_string e))

let run_session t s =
  let rec loop () =
    let first = Eio.Stream.take s.queue in
    let rec drain acc = match Eio.Stream.take_nonblocking s.queue with Some i -> drain (i :: acc) | None -> List.rev acc in
    let items = drain [ first ] in
    if not s.link.alive then begin
      (* The agent is gone (its sandbox stopped or was suspended): what was
         queued is not delivered: held, it is handled again later, which
         resumes the task with a new agent. *)
      abandon t s ~queued:items;
      t.log (Printf.sprintf "%s: session ended with its agent" (Id.to_string s.task))
    end
    else
    let text = String.concat "\n\n---\n\n" (List.map (fun i -> i.text) items) in
    let acks = List.concat_map (fun i -> i.acks) items in
    Buffer.add_string s.transcript ("\n\n## Prompt\n\n" ^ text ^ "\n\n## Agent\n\n");
    (* While a turn runs, its sandbox is not suspended (the agent may be
       waiting for a permission). *)
    Hashtbl.replace t.busy s.task ();
    s.delivering <- acks;
    let on_id id = set_state t s.task (Option.map (fun a -> { a with prompt = Some (Yojson.Safe.to_string id); acks })) in
    (* The agent gone (not an error it answered): what this turn was to
       deliver is held, not acknowledged, and handled again later. *)
    let gone = ref false in
    (match Acp.prompt ~on_id s.link.acp ~session:s.sid text with
    | stop -> t.log (Printf.sprintf "%s: turn ended (%s)" (Id.to_string s.task) stop)
    | exception (Acp.Rpc_error { message; _ } as e) ->
        gone := Acp.is_gone e;
        t.log (Printf.sprintf "%s: prompt failed: %s" (Id.to_string s.task) message)
    | exception (Eio.Cancel.Cancelled _ as e) ->
        Hashtbl.remove t.busy s.task;
        raise e
    | exception e -> t.log (Printf.sprintf "%s: prompt failed: %s" (Id.to_string s.task) (Printexc.to_string e)));
    Hashtbl.remove t.busy s.task;
    (* The turn over: what it delivered is acknowledged at once (held if
       the agent went), before the steps after it, whose failure must not
       deliver it again. *)
    if !gone then List.iter (hold t) acks
    else begin
      ack t acks;
      List.iter (fun id -> Hashtbl.remove t.in_flight id) acks
    end;
    s.delivering <- [];
    set_state t s.task (Option.map (fun a -> { a with prompt = None; acks = [] }));
    after_turn t s "saving the transcript" (fun () -> save_transcript t s);
    after_turn t s "exporting" (fun () -> t.export_done s);
    (* The agent completing its task notifies nobody it would hear from:
       look after each turn. *)
    let finished =
      match errors t "task" (C.task t.client t.config.project s.task) with
      (* A review: done once its verdict is given (or the task left review). *)
      | Some v when Hashtbl.mem t.review_sessions s.task ->
          let owed = Handle.Set.mem t.me.handle (Task.awaiting_review v.task) in
          if not owed then Hashtbl.remove t.review_sessions s.task;
          not owed
      | Some v when v.effective_status = Eff.Done ->
          after_turn t s "integrating" (fun () -> integrate t s v);
          true
      | _ -> false
    in
    if finished || List.exists (fun i -> i.close) items then begin
      forget_session t s;
      (* What was still queued will not be delivered: acknowledge it. *)
      let rest = drain [] in
      let acks = List.concat_map (fun i -> i.acks) rest in
      ack t acks;
      List.iter (fun id -> Hashtbl.remove t.in_flight id) acks;
      t.log (Printf.sprintf "%s: session closed" (Id.to_string s.task))
    end
    else loop ()
  in
  (* A turn an earlier run of the host started and did not see end: the
     agent is still in it. Nothing is prompted until it ends (its response
     comes, as stale) or the agent goes; at most [stale_timeout]. *)
  match stale_turn t s.task with
  | None -> loop ()
  | Some ended ->
      t.log (Printf.sprintf "%s: waiting for the turn an earlier run started" (Id.to_string s.task));
      Hashtbl.replace t.busy s.task ();
      (match Eio.Time.with_timeout t.clock stale_timeout (fun () -> Ok (Eio.Promise.await ended)) with
      | Ok () -> ()
      | Error `Timeout -> t.log (Printf.sprintf "%s: that turn did not end; going on" (Id.to_string s.task)));
      end_stale t s.task;
      Hashtbl.remove t.busy s.task;
      set_state t s.task (Option.map (fun a -> { a with prompt = None; acks = [] }));
      after_turn t s "saving the transcript" (fun () -> save_transcript t s);
      after_turn t s "exporting" (fun () -> t.export_done s);
      let finished =
        match errors t "task" (C.task t.client t.config.project s.task) with
        | Some v when v.effective_status = Eff.Done ->
            after_turn t s "integrating" (fun () -> integrate t s v);
            true
        | _ -> false
      in
      if finished then begin
        forget_session t s;
        t.log (Printf.sprintf "%s: session closed" (Id.to_string s.task))
      end
      else loop ()

let enqueue s item = Eio.Stream.add s.queue item


(** Start a session for [task]: claim it if it is still todo, then prompt
    with the protocol. [acks] are delivered by that first turn. *)
(* Register a session and start its fiber; [transcript] continues an
   earlier one. *)
(* [s]'s model as it should be (the profile's; none: the agent's default),
   if the agent offers a model option (ACP Session Config Options) and it
   differs: set from its next turn. *)
let apply_model t s =
  let want = Option.value t.model ~default:"default" in
  match Acp.model s.link.acp ~session:s.sid with
  | Some (_, current) when current <> want -> (
      match Acp.set_model s.link.acp ~session:s.sid want with
      | () -> t.log (Printf.sprintf "%s: model %s (was %s), from its next turn" (Id.to_string s.task) want current)
      | exception Acp.Rpc_error { message; _ } -> t.log (Printf.sprintf "%s: choosing model %s: %s" (Id.to_string s.task) want message))
  | _ -> ()

let register t link task sid ~transcript =
  let s = { task; sid; link; queue = Eio.Stream.create max_int; transcript = Buffer.create 4096; delivering = [] } in
  Buffer.add_string s.transcript transcript;
  Hashtbl.replace t.sessions task s;
  Hashtbl.replace t.by_sid (sid_key link sid) s;
  (* Recorded for a later run; a prompt in flight on this same session and
     channel stays recorded. *)
  let tools_name = Option.map fst (Hashtbl.find_opt t.session_tools task) in
  set_state t task (function
    | Some a when a.channel = link.conn && a.session = sid -> Some { a with tools_name }
    | _ -> Some { channel = link.conn; session = sid; prompt = None; acks = []; permission = None; tools_name });
  (* The profile's model, if this session is on another. *)
  apply_model t s;
  (* Review feedback waiting for it (its sandbox was suspended). *)
  (match Hashtbl.find_opt t.feedback task with
  | Some text ->
      Hashtbl.remove t.feedback task;
      Hashtbl.replace t.fed task ();
      enqueue s { text; acks = []; close = false }
  | None -> ());
  (* A daemon: it waits for prompts forever, and must not keep the host's
     switch from finishing. *)
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
      (* A session's failure ends that session, not the host (84jyqfmf §2.7). *)
      (try run_session t s with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e ->
          (* As when its agent goes: what was being delivered to it
             (queued, or in the turn that failed) is held, the session
             forgotten; the retry loop resumes the task with a new one. *)
          Hashtbl.remove t.busy s.task;
          t.log (Printf.sprintf "%s: session failed: %s" (Id.to_string s.task) (Printexc.to_string e));
          abandon t s ~queued:[]);
      `Stop_daemon);
  s

let fail_session t task what = function
  | Acp.Rpc_error { message; _ } -> t.log (Printf.sprintf "%s: %s failed: %s" (Id.to_string task) what message)
  | e -> raise e

(* The MCP server through which the session of [task] uses coalesce
   (SPEC §10.4, §10.5): the toolset scoped to [task]. Over ACP, under the
   fixed serverId coalesce:<task>, registered before the agent is even
   reached: a relay replays the agent's unanswered tool calls as soon as a
   host attaches. *)
let acp_server_id task = "coalesce:" ^ Id.to_string task

let toolset ?review t task =
  let module Tools = Coalesce_mcp.Tools in
  let on_event = function
    | Tools.Asked id -> t.log (Printf.sprintf "%s: the agent asked a question" (Id.to_string id))
    | Tools.Completed id -> t.log (Printf.sprintf "%s: the agent completed it" (Id.to_string id))
    | Tools.Reviewed { task; approve; body } ->
        t.log (Printf.sprintf "%s: the agent %s" (Id.to_string task) (if approve then "approved it" else "requested changes"));
        t.verdict_given task ~approve body
  in
  (* A task it does not own is one it reviews: the review tools only. *)
  (* Said by the caller when it knows (a session it starts or resumes on
     its own task; a review session); else looked up, failing closed. *)
  let review =
    match review with
    | Some r -> r
    | None -> (
        Hashtbl.mem t.review_sessions task
        ||
        match C.task t.client t.config.project task with Ok v -> not (Handle.equal v.task.owner t.me.handle) | Error _ -> true)
  in
  Tools.server ~review { Tools.client = t.client; project = t.config.project; scope = Some task; on_event }

let register_mcp ?review t task = Hashtbl.replace t.mcp_servers (acp_server_id task) (toolset ?review t task)

(* The declarations of that server for session/new and session/load: an
   "acp" server (MCP over ACP) or one at a secret local URL. *)
let mcp_servers_for ?review t (link : link) task : Yojson.Safe.t list =
  match link.mcp_mode with
  | `None -> []
  | `Acp ->
      register_mcp ?review t task;
      let name = "coalesce_" ^ Secret.hex 8 in
      Option.iter (fun m -> Hashtbl.replace t.session_tools task (name, m)) (Hashtbl.find_opt t.mcp_servers (acp_server_id task));
      [ `Assoc [ ("type", `String "acp"); ("name", `String name); ("serverId", `String (acp_server_id task)) ] ]
  | `Http base ->
      let secret = Secret.hex 32 in
      let name = "coalesce_" ^ Secret.hex 8 in
      let server = toolset ?review t task in
      Hashtbl.replace t.mcp_servers secret server;
      Hashtbl.replace t.session_tools task (name, server);
      [
        `Assoc
          [
            ("type", `String "http");
            ("name", `String name);
            ("url", `String (base ^ "/mcp/" ^ secret));
            ("headers", `List []);
          ];
      ]

(* A new ACP session for [task], recorded in its field acp.session. *)
let open_session ?(record = true) ?review t link task ~cwd =
  match Acp.new_session ~mcp_servers:(mcp_servers_for ?review t link task) link.acp ~cwd with
  | exception e ->
      fail_session t task "session/new" e;
      None
  | sid ->
      t.log (Printf.sprintf "%s: session %s in %s" (Id.to_string task) sid cwd);
      (* Recorded on its own tasks only: a task it reviews is someone
         else's. *)
      if record then
        ignore
          (errors t "record the session"
             (C.edit_task t.client t.config.project task { Op.empty_patch with set_fields = [ (Task.Host.acp_session, sid) ] }));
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
        match (workdir t task, t.link_for task) with
        | Error e, _ ->
            t.log (Printf.sprintf "%s: no working directory: %s" (Id.to_string task) e);
            ack t acks
        | _, None ->
            t.log (Printf.sprintf "%s: no agent to run it now" (Id.to_string task));
            List.iter (fun id -> hold t id) acks
        | Ok cwd, Some link -> (
            match open_session ~review:false t link task ~cwd with
            | None -> ack t acks
            | Some sid ->
                let s = register t link task sid ~transcript:"" in
                enqueue s
                  {
                    text = protocol t task ^ Printf.sprintf "\n\nYour task: %s (%s). Begin." v.task.title (Id.to_string task);
                    acks;
                    close = false;
                  }))

(** A review session (SPEC §10.4, Reviews): [task] is someone else's, in
    review, and this principal owes a verdict on it. Its sandbox holds the
    reviewed branch, checked out as review/<task>. *)
let start_review_session t task ~acks =
  if t.config.sandboxes = None then begin
    (* Reviews need a sandbox holding the reviewed branch: not the
       reviewer's own worktree. *)
    t.log (Printf.sprintf "%s: a review is asked of this agent, which reviews only in sandboxes" (Id.to_string task));
    ack t acks
  end
  else
  match errors t "task" (C.task t.client t.config.project task) with
  | Some v when Handle.Set.mem t.me.handle (Task.awaiting_review v.task) && not (Hashtbl.mem t.sessions task) -> (
      match (workdir t task, t.link_for task) with
      | Error e, _ ->
          t.log (Printf.sprintf "%s: no working directory: %s" (Id.to_string task) e);
          ack t acks
      | _, None ->
          (* Its sandbox is not running yet: asked again on the next look. *)
          ack t acks
      | Ok cwd, Some link -> (
          match open_session ~record:false ~review:true t link task ~cwd with
          | None -> ack t acks
          | Some sid ->
              Hashtbl.replace t.review_sessions task ();
              let s = register t link task sid ~transcript:"" in
              let id = Id.to_string task in
              enqueue s
                {
                  text =
                    Printf.sprintf
                      "You are %s, a reviewer working through coalesce (a task tracker shared with humans and other \
                       agents). Task %s (%s), owned by %s, was submitted for review (round %d), and you are one of \
                       its reviewers.\n\n\
                       Its work is checked out in %s on branch review/%s; the project's base branch is beside it \
                       (compare with `git diff upstream/<base>...HEAD`; `git branch -a` lists them). Read the task \
                       with the context tool: its description and acceptance criteria say what the work must do.\n\n\
                       Review the change against them: does it do what the task asks, correctly, with tests where \
                       they matter, clearly? Do not change the code or the task. To ask its owner something, post a \
                       message on the task.\n\n\
                       Then give your verdict with the review tool: approve, or request changes, saying what to \
                       change and why (concretely: files, lines, the reason). Then end your turn."
                      (Handle.to_string t.me.handle) id v.task.title (Handle.to_string v.task.owner) v.task.round cwd id;
                  acks;
                  close = false;
                }))
  | _ -> ack t acks

(** Resume the session of [v] (SPEC §10.4), after a restart of the host:
    reattach to it with session/resume (no replay) or else session/load
    when the agent supports them, else start
    a new one primed to read the task's log. [prompt] is delivered first
    (with [acks]); without it, the session is told to carry on, unless its
    task waits for an answer. *)
let resume_session t (v : Task_view.t) ~prompt ~acks =
  let task = v.task.id in
  (* Review feedback waiting for this session (its sandbox was suspended):
     the prompt, told as it is. *)
  let feedback = if prompt = None && t.link_for task <> None then Hashtbl.find_opt t.feedback task else None in
  if feedback <> None then (
    Hashtbl.remove t.feedback task;
    Hashtbl.replace t.fed task ());
  let prompt = match feedback with Some _ -> feedback | None -> prompt in
  let previous = Task.String_map.find_opt Task.Host.acp_session v.task.fields in
  match (workdir t task, t.link_for task) with
  | Error e, _ ->
      t.log (Printf.sprintf "%s: no working directory: %s" (Id.to_string task) e);
      ack t acks;
      None
  | _, None ->
      (* No agent now (its sandbox is not running): the notifications stay
         in the inbox for a later look. *)
      t.log (Printf.sprintf "%s: no agent to resume it now" (Id.to_string task));
      List.iter (fun id -> hold t id) acks;
      if prompt = None && acks = [] then Hashtbl.replace t.pending_resume task v;
      None
  | Ok cwd, Some link -> (
      let transcript sid =
        match C.artifact t.client t.config.project (Entry.Task task) ("transcripts/" ^ sid ^ ".md") with
        | Ok s -> s
        | Error _ -> ""
      in
      (* The same agent, still holding the session (a restart of the host,
         not of its sandbox): nothing to load. *)
      let live =
        match (previous, Hashtbl.find_opt t.state task) with
        | Some sid, Some a when a.channel = link.conn && a.session = sid -> Some sid
        | _ -> None
      in
      let loaded =
        match (previous, live) with
        | _, Some sid ->
            t.log (Printf.sprintf "%s: session %s still live in its agent" (Id.to_string task) sid);
            register_mcp ~review:false t task;
            (* The tools' server keeps the name the session was given. A
               session recorded by a host from before per-session names
               (no [tools_name]) was given the fixed "coalesce": kept for it
               until its next resume or load, which names it anew. That
               leaves those sessions open to a server named coalesce from
               the agent's own configuration, as they were; to drop once
               no such session remains. *)
            let name = Option.value (Option.bind (Hashtbl.find_opt t.state task) (fun a -> a.tools_name)) ~default:"coalesce" in
            Option.iter (fun m -> Hashtbl.replace t.session_tools task (name, m)) (Hashtbl.find_opt t.mcp_servers (acp_server_id task));
            Some (register t link task sid ~transcript:(transcript sid))
        | Some sid, None when link.resume_session -> (
            (* Reopened without a replay: this host keeps its own record of
               the conversation (the transcript artifact). *)
            match Acp.resume_session ~mcp_servers:(mcp_servers_for ~review:false t link task) link.acp ~session:sid ~cwd with
            | () ->
                t.log (Printf.sprintf "%s: session %s resumed" (Id.to_string task) sid);
                Some (register t link task sid ~transcript:(transcript sid))
            | exception e ->
                fail_session t task "session/resume" e;
                None)
        | Some sid, None when link.load_session -> (
            (* Updates during the load replay the conversation: the session
               is registered afterwards, so that they are not recorded twice. *)
            match Acp.load_session ~mcp_servers:(mcp_servers_for ~review:false t link task) link.acp ~session:sid ~cwd with
            | () ->
                t.log (Printf.sprintf "%s: session %s resumed" (Id.to_string task) sid);
                Some (register t link task sid ~transcript:(transcript sid))
            | exception e ->
                fail_session t task "session/load" e;
                None)
        | _, None -> None
      in
      let session, fresh =
        match loaded with
        | Some s -> (Some s, false)
        | None -> (Option.map (fun sid -> register t link task sid ~transcript:"") (open_session ~review:false t link task ~cwd), true)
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
          (* In a turn an earlier run started: it carries on by itself. *)
          let in_turn = (not fresh) && stale_turn t task <> None in
          (match prompt with
          | Some p when feedback <> None && not fresh -> enqueue s { text = p; acks; close = false }
          | Some p -> enqueue s { text = restart ^ "\n\n" ^ p; acks; close = false }
          | None when in_turn -> ack t acks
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
        && Task.String_map.mem Task.Host.acp_session v.task.fields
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
  if s.link.alive then Acp.cancel s.link.acp ~session:s.sid;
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
  (match (n.kind, task) with
  | ("replied" | "closed"), Some id -> Hashtbl.replace t.answers (commit_of n.id, id) ()
  | _ -> ());
  match (n.kind, task) with
  | _, None -> ack t acks
  | ("message_posted" | "mentioned"), Some id when Hashtbl.mem t.answers (commit_of n.id, id) ->
      (* The entry that answered: delivered with the reply or closing. *)
      ack t acks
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
  | "review_requested", Some id -> start_review_session t id ~acks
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

(** [s] as a fenced code block: a fence of backticks longer than any run
    of backticks in [s] (at least three). *)
let code_block s =
  let longest = ref 0 and cur = ref 0 in
  String.iter (fun c -> if c = '`' then (incr cur; longest := max !longest !cur) else cur := 0) s;
  let fence = String.make (max 3 (!longest + 1)) '`' in
  fence ^ "\n" ^ s ^ "\n" ^ fence

(** A permission request from the session [sid] (SPEC §10.4): with [`Ask],
    a question on its task whose choices are the request's options, asked
    of the sponsor; the answer, matched to an option by name, goes back to
    the agent. Any other answer rejects. *)
let ask_permission ?task t ~key (p : Acp.permission) =
  let pick kinds = List.find_map (fun (o : Acp.option_) -> if List.mem o.kind kinds then Some o.option_id else None) p.options in
  let reject () = pick [ "reject_once"; "reject_always" ] in
  (* The coalesce tools enforce their own rules (scope): always allowed.
     Recognised by what the adapter reports, not by text the agent writes
     (84jyqfmf §2.2): an MCP tool's call is of kind "other" and titled by
     its name, exactly "mcp__<server>__<tool>" for a tool of the server the
     host declared to the session the request comes from, <server> being
     the name it gave that session ([session_tools]: no server from the
     agent's own configuration can have it).
     A shell command (kind "execute") is titled by the command itself: a
     prefix would let "mcp__coalesce__x; anything" through. (The one other
     "other" titled from its input, a question to the user, gains nothing
     by matching.) *)
  (* A request the relay replays as soon as a new host attaches comes
     before the session is registered again: give it a moment. *)
  let rec session n =
    match (Hashtbl.find_opt t.by_sid key, task) with
    | Some s, _ -> Some s
    | None, Some _ when n > 0 ->
        Eio.Time.sleep t.clock 0.5;
        session (n - 1)
    | None, _ -> None
  in
  let own_tool =
    p.tool_kind = "other"
    &&
    match Option.bind (if String.starts_with ~prefix:"mcp__coalesce_" p.title then session 60 else None) (fun s -> Hashtbl.find_opt t.session_tools s.task) with
    | None -> false
    | Some (server, (m : Coalesce_mcp.Mcp.t)) ->
        let prefix = "mcp__" ^ server ^ "__" in
        String.starts_with ~prefix p.title
        &&
        let name = String.sub p.title (String.length prefix) (String.length p.title - String.length prefix) in
        List.exists (fun (tl : Coalesce_mcp.Mcp.tool) -> tl.name = name) m.tools
  in
  if own_tool then pick [ "allow_once"; "allow_always" ]
  else
  let policy =
    match t.permissions with
    | (`Allow | `Deny | `Ask) as p -> p
    | `Auto -> (
        (* In a sandbox with an allow-list, the agent's work stays there
           until the host exports it: no approval (SPEC §10.4). *)
        match session 60 with
        | Some s when s.link.confined ->
            t.log (Printf.sprintf "%s: allowed (sandbox with an allow-list): %s" (Id.to_string s.task) p.title);
            `Allow
        | _ -> `Ask)
  in
  match policy with
  | `Allow -> pick [ "allow_once"; "allow_always" ]
  | `Deny -> reject ()
  | `Ask -> (
      match session 60 with
      | None -> reject ()
      | Some s ->
          let lock =
            match Hashtbl.find_opt t.asking s.task with
            | Some m -> m
            | None ->
                let m = Eio.Mutex.create () in
                Hashtbl.replace t.asking s.task m;
                m
          in
          (* Read-only use: it guards no data, so an exception must not
             poison it for the task's later requests. *)
          Eio.Mutex.use_ro lock @@ fun () -> (
          (* Each option as a valid choice (§5.1: one line, at most 100
             bytes, distinct); the answer is matched back through [labels]. *)
          let labels = choice_labels p.options in
          let choices = List.map fst labels in
          let long = List.filter (fun ((l, o) : string * Acp.option_) -> l <> o.name) labels in
          let body =
            Printf.sprintf "The agent asks permission to run:\n\n%s\n\nAnswer with one of the choices (anything else rejects).%s"
              (* The full command when the request has it (Claude's title
                 is a summary, cut short for long commands), in a fenced
                 block: rendered as code, and its "@..." are not mentions
                 (which would address the question to them). *)
              (code_block (Option.value p.command ~default:p.title))
              (String.concat ""
                 (List.map (fun ((l, o) : string * Acp.option_) -> Printf.sprintf "\n\n%s: %s" l o.name) long))
          in
          let promise, resolver = Eio.Promise.create () in
          Hashtbl.replace t.pending s.task resolver;
          (* The same request again (a relay resends the agent's unanswered
             requests to a new host): the question asked for it is still
             open, with the same choices; it is answered there, not asked
             twice. *)
          (* The same request again (same id, recorded when it was asked)? *)
          let resent =
            match Hashtbl.find_opt t.state s.task with Some a -> a.permission = Some p.request_id | None -> false
          in
          let already_open =
            resent
            &&
            match C.task t.client t.config.project s.task with
            | Ok v -> (
                match v.task.waiting with
                | Some w ->
                    (* Still asked of the sponsor: one asked of someone
                       else (a mention in the command, before commands
                       were fenced) is asked again, which replaces it. *)
                    let of_sponsor = match t.me.sponsor with Some sp -> Handle.Set.mem sp w.on | None -> true in
                    Handle.equal w.by t.me.handle && w.turn = Task.On && w.choices = choices && of_sponsor
                | None -> false)
            | Error _ -> false
          in
          (* Or it was already answered, before this host got the request
             again: the latest such question of ours, closed by a choice. *)
          let answered_before =
            if already_open || not resent then None
            else
              match C.entries t.client t.config.project (Entry.Task s.task) with
              | Error _ -> None
              | Ok entries -> (
                  let rec after_ours = function
                    | [] -> None
                    | (e : Entry.t) :: rest ->
                        if e.kind = Question && Handle.equal e.author t.me.handle && e.choices = choices then
                          match after_ours rest with Some _ as later -> later | None -> Some rest
                        else after_ours rest
                  in
                  match after_ours entries with
                  | None -> None
                  | Some later ->
                      let norm x = String.lowercase_ascii (String.trim x) in
                      List.find_map
                        (fun (e : Entry.t) ->
                          if (not (Handle.equal e.author t.me.handle)) && e.kind = Message
                             && List.exists (fun c -> norm c = norm e.body) choices
                          then Some e.body
                          else None)
                        later)
          in
          match answered_before with
          | Some answer ->
              Hashtbl.remove t.pending s.task;
              t.log (Printf.sprintf "%s: permission already answered: %s" (Id.to_string s.task) answer);
              let norm x = String.lowercase_ascii (String.trim x) in
              (match List.find_opt (fun (l, _) -> norm l = norm answer) labels with
              | Some ((_, o) : string * Acp.option_) -> Some o.option_id
              | None -> reject ())
          | None ->
          set_state t s.task (Option.map (fun a -> { a with permission = Some p.request_id }));
          match if already_open then Ok () else Result.map ignore (C.post ~choices t.client t.config.project (Entry.Task s.task) Question body) with
          | Error e ->
              Hashtbl.remove t.pending s.task;
              t.log (Format.asprintf "permission question: %a" C.pp_error e);
              reject ()
          | Ok _ -> (
              t.log
                (Printf.sprintf "%s: permission %s: %s" (Id.to_string s.task)
                   (if already_open then "still asked" else "asked") p.title);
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

(* A tool call over ACP, keyed for idempotency by the connection, the
   server and the request (SPEC §9.2): replayed on the same connection, it
   writes nothing twice. *)
let on_mcp mcp_servers ~conn ~server msg =
  (* MCP over ACP speaks the stateless revision only (the RFD's binding). *)
  match Hashtbl.find_opt mcp_servers server with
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

let random_hex = Secret.hex

(** Run until cancelled: wait for notifications (long-poll) and handle each
    once; a notification stays in the inbox until the turn delivering it
    ends. *)
exception Lease_lost of string

(** The host's local agent (no sandboxes: one agent for every session)
    exited: the host stops, for its supervisor to start it again, rather
    than run on with nothing behind it (84jyqfmf §2.7). *)
exception Agent_exited of string

let () =
  Printexc.register_printer (function
    | Agent_exited why -> Some ("the agent exited (" ^ why ^ "): the host stops; start it again")
    | Lease_lost why -> Some ("lease lost: " ^ why)
    | _ -> None)

(* A background loop of the host, kept going: an exception in it (a
   transport failure, a bug) is logged and the loop starts again (each
   begins with a wait); only cancellation and a lost lease stop it
   (84jyqfmf §2.7). *)
let rec forever log what f =
  match f () with
  | v -> v
  | exception ((Eio.Cancel.Cancelled _ | Lease_lost _ | Agent_exited _) as e) -> raise e
  | exception e ->
      log (Printf.sprintf "%s: %s (going on)" what (Printexc.to_string e));
      forever log what f

(* Handling one notification, guarded (84jyqfmf §2.7): an exception is
   logged and the notification held, to be handled again; after three
   failures it is acknowledged (and said so), rather than failing for
   ever, or stopping the host, and on its restart again. *)
let handle_guarded t (n : Notification.t) =
  try
    handle t n;
    Hashtbl.remove t.failures n.id
  with
  | (Eio.Cancel.Cancelled _ | Lease_lost _ | Agent_exited _) as e -> raise e
  | e ->
      let k = 1 + Option.value (Hashtbl.find_opt t.failures n.id) ~default:0 in
      t.log (Printf.sprintf "notification %s (%s): %s (failure %d)" n.id n.kind (Printexc.to_string e) k);
      if k >= 3 then begin
        Hashtbl.remove t.failures n.id;
        Hashtbl.remove t.in_flight n.id;
        t.log (Printf.sprintf "notification %s: given up, acknowledged" n.id);
        ack t [ n.id ]
      end
      else begin
        Hashtbl.replace t.failures n.id k;
        hold t n.id
      end

let run ?(log = default_log) ?(lease_ttl = 60) ?(profile_interval = 30.) ~sw ~net ~fs ~process_mgr ~clock ~client ~server config =
  let me = match C.whoami client with Ok p -> p | Error e -> failwith (Format.asprintf "%a" C.pp_error e) in
  (* One host per principal (SPEC §9.2, "Leases and presence"): its lease,
     taken before anything else, renewed every third of its lifetime, and
     released when the host stops. While it holds it, the principal shows
     online. *)
  let holder = Secret.hex 16 in
  let host = Printf.sprintf "%s (pid %d)" (Unix.gethostname ()) (Unix.getpid ()) in
  (* A lease held by a host of this machine whose process is gone (a
     crash, which releases nothing): taken over, rather than waiting for it
     to lapse. *)
  let gone_here (details : (string * Yojson.Safe.t) list) =
    match List.assoc_opt "host" details with
    | Some (`String h) -> (
        match Scanf.sscanf_opt h "%s@ (pid %d)" (fun m p -> (m, p)) with
        | Some (m, pid) when m = Unix.gethostname () && pid <> Unix.getpid () -> (
            match Unix.kill pid 0 with () -> false | exception Unix.Unix_error (Unix.ESRCH, _, _) -> true | exception _ -> false)
        | _ -> false)
    | _ -> false
  in
  let first_offers = match config.sandboxes with Some sb -> Result.to_option (Sandbox.offers sb.control) | None -> None in
  (match C.lease ?offers:first_offers client me.handle ~holder ~host ~ttl:lease_ttl with
  | Ok () -> ()
  | Error (C.Api { status = 409; details; _ }) when gone_here details -> (
      log "taking over the lease of a host of this machine that is gone";
      match C.lease ~force:true client me.handle ~holder ~host ~ttl:lease_ttl with
      | Ok () -> ()
      | Error e -> failwith (Format.asprintf "taking %s's lease: %a" (Handle.to_string me.handle) C.pp_error e))
  | Error (C.Api { status = 409; message; _ }) -> failwith message
  | Error e -> failwith (Format.asprintf "taking %s's lease: %a" (Handle.to_string me.handle) C.pp_error e));
  Eio.Switch.on_release sw (fun () ->
      Eio.Cancel.protect (fun () -> try ignore (C.release_lease client me.handle ~holder) with _ -> ()));
  (* What the control plane offers (agent kinds, models, images), reported
     with each renewal: the server's profile editor lists them (§9.2). *)
  let offers () =
    match config.sandboxes with
    | Some sb -> ( match Sandbox.offers sb.control with Ok o -> Some o | Error _ -> None)
    | None -> None
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec renew () =
        Eio.Time.sleep clock (float_of_int lease_ttl /. 3.);
        (match C.lease ?offers:(offers ()) client me.handle ~holder ~host ~ttl:lease_ttl with
        | Ok () -> ()
        | Error (C.Api { status = 409; message; _ }) ->
            (* Another host took it while ours had lapsed: this one stops. *)
            log ("lease lost: " ^ message);
            raise (Lease_lost message)
        | Error e -> log (Format.asprintf "renewing the lease: %a" C.pp_error e));
        renew ()
      in
      renew ());
  let sessions = Hashtbl.create 8 and by_sid = Hashtbl.create 8 in
  let on_update ~conn ~session = function
    | Acp.Message_chunk s -> (
        match Hashtbl.find_opt by_sid (conn ^ "\n" ^ session) with
        | Some s' -> Buffer.add_string s'.transcript s
        | None -> ())
    | Acp.Other _ -> ()
  in
  let host = ref None in
  let on_permission ~task ~conn ~session (p : Acp.permission) =
    match !host with Some t -> ask_permission ?task t ~key:(conn ^ "\n" ^ session) p | None -> None
  in
  let mcp_servers = Hashtbl.create 8 in
  let t =
    {
      config;
      client;
      me;
      link_for = (fun _ -> None);
      busy = Hashtbl.create 8;
      clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t);
      state = (match config.sandboxes with Some sb -> load_state sb.state_file | None -> Hashtbl.create 1);
      stale = Hashtbl.create 4;
      poke = ignore;
      export_done = ignore;
      verdict_given = (fun _ ~approve:_ _ -> ());
      sessions;
      by_sid;
      review_sessions = Hashtbl.create 4;
      feedback = Hashtbl.create 4;
      fed = Hashtbl.create 4;
      in_flight = Hashtbl.create 16;
      failures = Hashtbl.create 4;
      held = [];
      retry_now = Eio.Condition.create ();
      retry_asked = false;
      pending_resume = Hashtbl.create 4;
      delivered = Hashtbl.create 4;
      answers = Hashtbl.create 8;
      pending = Hashtbl.create 4;
      asking = Hashtbl.create 4;
      permissions = config.permissions;
      sandbox_spec = Option.map (fun (sb : sandboxes) -> { sb.spec with relay = true }) config.sandboxes;
      model = config.model;
      answered = Hashtbl.create 4;
      mcp_servers;
      session_tools = Hashtbl.create 8;
      sw;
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
  let reopening (info : Acp.agent_info) =
    if info.resume_session then "sessions resumed" else if info.load_session then "sessions loaded" else "no reopening"
  in
  let describe_mode = function
    | `Acp -> "over ACP"
    | `Http base -> "at " ^ base
    | `None -> "unavailable: the agent supports neither MCP over ACP nor HTTP"
  in
  (match config.sandboxes with
  | None ->
      (* One local agent process for every session. *)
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
      let conn = random_hex 16 in
      let acp, proc =
        Acp.start ~sw ~process_mgr ~env ~on_update:(on_update ~conn) ~on_permission:(on_permission ~task:None ~conn)
          ~on_mcp:(on_mcp mcp_servers ~conn) ~log:(fun m -> log ("agent: " ^ m)) config.argv
      in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let why =
            match Eio.Process.await proc with
            | `Exited n -> Printf.sprintf "exit code %d" n
            | `Signaled n -> Printf.sprintf "signal %d" n
          in
          log ("the agent exited: " ^ why);
          raise (Agent_exited why));
      (* An agent that fails at start (a wrong command): said by its exit
         status, not by the initialize it never answered. *)
      let info =
        try Acp.initialize acp
        with e when Acp.is_gone e ->
          let why =
            match Eio.Process.await proc with
            | `Exited n -> Printf.sprintf "exit code %d" n
            | `Signaled n -> Printf.sprintf "signal %d" n
          in
          raise (Agent_exited why)
      in
      let mcp_mode =
        if info.mcp_acp then `Acp
        else if info.mcp_http then `Http (Mcp_http.start ~sw ~net ~log mcp_servers)
        else `None
      in
      log
        (Printf.sprintf "%s on %s, as %s (agent: %s; coalesce tools %s)" config.project server
           (Handle.to_string me.handle)
           (reopening info)
           (describe_mode mcp_mode));
      let link =
        {
          conn;
          acp;
          load_session = info.load_session;
          resume_session = info.resume_session;
          mcp_mode;
          alive = true;
          root = None;
          confined = false;
        }
      in
      t.link_for <- (fun _ -> Some link)
  | Some sb ->
      (* A sandbox per task, kept here (so that one is not suspended in the
         middle of a turn), and an agent connection per sandbox. *)
      let spec = { sb.spec with relay = true } in
      let views () =
        match errors t "tasks" (C.tasks client config.project C.no_filter) with
        | Some l -> List.fold_left (fun m (v : Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty l
        | None -> Id.Map.empty
      in
      (* The workstream root of a task (one sandbox per workstream). *)
      let root_of task = Sandbox.root_of ~me:me.handle (views ()) task in
      (* A turn an earlier run left running in the workstream of [r] (its
         state file): the agent is in it, perhaps waiting for a permission,
         before this run has even attached. The reconciler keeps such a
         sandbox, and attaching goes ahead (the relay then sends the
         permission request again). *)
      let stale_turn_in r =
        Hashtbl.fold (fun _ (task, p, _) acc -> acc || ((not (Eio.Promise.is_resolved p)) && Id.equal (root_of task) r)) t.stale false
      in
      let wake = Eio.Stream.create 1 in
      (t.poke <- fun () -> if Eio.Stream.length wake = 0 then Eio.Stream.add wake ());
      (* Whether the project has code to push: known once the mirror is set
         up (below). *)
      let has_code = ref (fun () -> false) in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          (* By workstream root: a session of the workstream in a turn, or open. *)
          let on_root r f = Hashtbl.fold (fun _ s acc -> acc || (s.link.root = Some r && f s)) sessions false in
          (* It keeps itself going (each pass guarded); called once, as
             it forks its event streams. *)
          Sandbox.run ~log:(fun m -> log ("sandboxes: " ^ m))
            ~busy:(fun r ->
              on_root r (fun s -> Hashtbl.mem t.busy s.task) || stale_turn_in r)
            ~attached:(fun r -> on_root r (fun _ -> true))
            ~code:(fun () -> !has_code ())
            ~wake ~sw ~clock ~client
            ~current:(fun () -> Option.value t.sandbox_spec ~default:spec)
            ~control:sb.control spec;
          `Stop_daemon);
      (* Higher than any earlier host's: milliseconds. *)
      let epoch = int_of_float (Unix.gettimeofday () *. 1000.) in
      (* The turns an earlier run left running: their responses will come
         to us, as stale ones (perhaps as soon as we attach). *)
      Hashtbl.iter
        (fun task (a : agent_state) ->
          Option.iter
            (fun prompt ->
              let p, u = Eio.Promise.create () in
              Hashtbl.replace t.stale prompt (task, p, u);
              List.iter (fun id -> Hashtbl.replace t.delivered id task) a.acks)
            a.prompt)
        t.state;
      let on_stale ~task id (msg : Yojson.Safe.t) =
        match Hashtbl.find_opt t.stale (Yojson.Safe.to_string id) with
        | Some (_, p, u) ->
            let stop =
              match msg with
              | `Assoc l -> (
                  match List.assoc_opt "result" l with
                  | Some (`Assoc r) -> ( match List.assoc_opt "stopReason" r with Some (`String s) -> s | _ -> "?")
                  | _ -> "failed")
              | _ -> "?"
            in
            log (Printf.sprintf "%s: the turn an earlier run started ended (%s)" (Id.to_string task) stop);
            settle_delivered t task ~ended:true;
            if not (Eio.Promise.is_resolved p) then Eio.Promise.resolve u ();
            Hashtbl.remove t.stale (Yojson.Safe.to_string id)
        | None -> log (Printf.sprintf "%s: response to unknown request %s" (Id.to_string task) (Yojson.Safe.to_string id))
      in
      let links : (Id.t, link) Hashtbl.t = Hashtbl.create 8 in
      let labels task =
        [
          (Sandbox.label_project, config.project);
          (Sandbox.label_principal, Handle.to_string me.handle);
          (Sandbox.label_task, Id.to_string task);
        ]
      in
      (* The task's sandbox once running, if it should run: waits a while
         for the reconciler to create it. *)
      let running task =
        let wanted () =
          match List.assoc_opt task (Sandbox.workstreams ~me:me.handle (views ())) with
          | Some members ->
              let busy =
                Hashtbl.fold (fun _ s acc -> acc || (s.link.root = Some task && Hashtbl.mem t.busy s.task)) sessions false
                || stale_turn_in task
              in
              Sandbox.desired_ws ~busy ~me:me.handle members = Sandbox.Running
          (* A review it owes (SPEC §10.4, Reviews). *)
          | None -> List.exists (Id.equal task) (Sandbox.reviewing ~me:me.handle (views ()))
        in
        let rec wait n =
          match Sandbox.list sb.control ~labels:(labels task) with
          | Ok rs when List.exists (fun (r : Sandbox.record) -> r.state = "running") rs ->
              List.find_opt (fun (r : Sandbox.record) -> r.state = "running") rs
          | r ->
              (match r with Error e -> log e | Ok _ -> ());
              if n = 0 then None
              else (
                Eio.Time.sleep clock 2.;
                wait (n - 1))
        in
        if wanted () then wait 60 else None
      in
      (* The project's code (SPEC §10.4, Code): a mirror of its repository,
         and the sandboxes' copies of the base branch kept up to date. *)
      let mirrors = Filename.concat (Filename.dirname sb.state_file) "mirrors" in
      let code = ref None in
      let get_code () =
        match !code with
        | Some _ as c -> c
        | None -> (
            match errors t "project" (C.project client config.project) with
            | Some { repository = Some r; _ } -> (
                (try Sys.mkdir (Filename.dirname sb.state_file) 0o700 with Sys_error _ -> ());
                (try Sys.mkdir mirrors 0o700 with Sys_error _ -> ());
                let dir =
                  Filename.concat mirrors (Filename.remove_extension (Filename.basename sb.state_file) ^ ".git")
                in
                match Code.mirror ~git:t.git ~dir ~url:r.url ~branch:r.branch with
                | Ok c ->
                    code := Some c;
                    !code
                | Error e ->
                    log ("the project's repository: " ^ e);
                    None)
            | Some { repository = None; _ } -> None
            | None -> None)
      in
      (has_code := fun () -> Option.is_some (get_code ()));
      let seed_sandbox ~root id =
        match get_code () with
        | None -> ()
        | Some c -> (
            let result =
              let ( let* ) = Result.bind in
              let* () = Code.fetch c in
              let* state = Sandbox.git_status sb.control id in
              let upstream = Option.map (fun (g : Sandbox.git_state) -> g.upstream) state in
              let import ~branch ?start file = Sandbox.import sb.control ~fs id ~branch ?start file in
              (* A review sandbox: the reviewed branch, checked out to read. *)
              let review =
                match Id.Map.find_opt root (views ()) with
                | Some v -> not (Handle.equal v.task.owner me.handle)
                | None -> false
              in
              if review then
                Code.seed_review c ~upstream ~import ~branch:("coalesce/" ^ Id.to_string root)
                  ~start:("review/" ^ Id.to_string root)
              else Code.seed c ~upstream ~start:("coalesce/" ^ Id.to_string root) ~import
            in
            match result with
            | Ok `Created -> log (Printf.sprintf "%s: the code is in its sandbox (branch coalesce/%s)" (Id.to_string root) (Id.to_string root))
            | Ok `Updated -> log (Printf.sprintf "%s: its sandbox's %s updated" (Id.to_string root) c.branch)
            | Ok `Up_to_date -> ()
            | Error e -> log (Printf.sprintf "%s: the code: %s" (Id.to_string root) e))
      in
      (* A done task's work out: export coalesce/<task> from the sandbox,
         check it, fetch it into the mirror and push it; then link it from
         the task and say so. The task's field [export] records it (the
         head pushed, or why there is nothing), so that each task is
         exported once. *)
      (* Its pull request (SPEC §10.4, Pull requests): after a push, the
         open one for the branch, or a new one; the task's field [pr] says
         which. *)
      (* A task in review (SPEC §3.2) whose current round's work this host
         has not pushed yet (its field [export_round]). *)
      let submitted (v : Task_view.t) =
        v.task.status = Task.In_review
        && Task.String_map.find_opt Task.Host.export_round v.task.fields <> Some (string_of_int v.task.round)
      in
      (* This round pushed ([open]), or not ([failed]): then the task is
         withdrawn from review, back to its agent, which is told. *)
      let set_review (v : Task_view.t) value =
        if submitted v then begin
          (* Withdrawn only if, read again now (before this marks it), its
             round is still not pushed: a stale view must not undo a push
             that happened meanwhile. *)
          (* A failure that can't be checked marks nothing: the round stays
             unpushed, and the loop tries again. *)
          match
            if value <> "failed" then Ok false
            else
              Result.map
                (fun (v' : Task_view.t) -> v'.task.status = Task.In_review && v'.task.round = v.task.round && submitted v')
                (C.task client config.project v.task.id)
          with
          | Error _ -> ()
          | Ok unpushed ->
          ignore
            (errors t "export_round field"
               (C.edit_task client config.project v.task.id
                  { Op.empty_patch with set_fields = [ (Task.Host.export_round, string_of_int v.task.round) ] }));
          if unpushed then begin
            ignore (errors t "withdraw from review" (C.start client config.project v.task.id));
            Hashtbl.replace t.feedback v.task.id
              "Your submission for review could not be pushed: see the latest note on your task. Fix it (commit, \
               never rewrite what was submitted), then call complete again.";
            Hashtbl.replace t.pending_resume v.task.id v;
            wake_retry t
          end
        end
      in
      let pull_request (c : Code.t) (v : Task_view.t) ~branch =
        let module F = Coalesce_forge.Forge in
        match sb.forge with
        | None -> ()
        | Some make -> (
            let id = Id.to_string v.task.id in
            let note body = ignore (errors t "note" (C.post client config.project (Entry.Task v.task.id) Note body)) in
            let set_pr (ch : F.change) =
              if Task.String_map.find_opt Task.Host.pr v.task.fields <> Some ch.url then
                ignore
                  (errors t "pr field"
                     (C.edit_task client config.project v.task.id { Op.empty_patch with set_fields = [ (Task.Host.pr, ch.url) ] }))
            in
            let rec retrying n f =
              match f () with
              | Error (F.Rate_limited s) when n > 0 && s <= 120. ->
                  log (Printf.sprintf "%s: pull request: rate limited, waiting %.0f s" id s);
                  Eio.Time.sleep clock s;
                  retrying (n - 1) f
              | r -> r
            in
            (* A round's reviewers who review on GitHub (humans with a login:
               agents give their verdicts in coalesce), asked there. *)
            let ask_reviewers (f : F.t) (ch : F.change) =
              if v.task.status = Task.In_review && not (Handle.Set.is_empty v.task.reviewers) then
                match C.principals client with
                | Error _ -> ()
                | Ok ps ->
                    let logins =
                      List.filter_map
                        (fun (p : Principal.t) ->
                          if Handle.Set.mem p.handle v.task.reviewers && p.kind = Principal.Human then p.github else None)
                        ps
                    in
                    match f.request_review ch ~logins with
                    | Ok () -> if logins <> [] then log (Printf.sprintf "%s: review asked of %s on GitHub" id (String.concat ", " logins))
                    | Error e -> log (Printf.sprintf "%s: asking for reviews: %s" id (F.error_to_string e))
            in
            match make ~url:c.url with
            | Error why ->
                log (Printf.sprintf "%s: no pull request: %s" id why);
                if submitted v then (
                  set_review v "failed";
                  note (Printf.sprintf "**Not submitted for review:** no pull request can be opened (%s)." why))
            | Ok f -> (
                match retrying 2 (fun () -> f.find_change ~branch) with
                | Ok (Some ch) ->
                    set_pr ch;
                    set_review v "open";
                    ask_reviewers f ch;
                    log (Printf.sprintf "%s: pull request %s updated by the push" id ch.url)
                | Ok None -> (
                    let page = Printf.sprintf "%s/#/p/%s/tasks/%s" server config.project id in
                    let body =
                      Printf.sprintf "%s\n\n---\nCoalesce task [%s](%s), by %s." v.task.description id page
                        (Handle.to_string me.handle)
                    in
                    match retrying 2 (fun () -> f.open_change ~branch ~base:c.branch ~title:v.task.title ~body) with
                    | Ok ch ->
                        set_pr ch;
                        set_review v "open";
                        ask_reviewers f ch;
                        note (Printf.sprintf "**Pull request** #%d opened on %s: %s" ch.number f.repository ch.url);
                        log (Printf.sprintf "%s: pull request %s opened" id ch.url)
                    | Error e ->
                        set_review v "failed";
                        note (Printf.sprintf "**Pull request failed** for branch %s: %s" branch (F.error_to_string e)))
                | Error e ->
                    set_review v "failed";
                    note (Printf.sprintf "**Pull request failed** for branch %s: %s" branch (F.error_to_string e))))
      in
      let export_task c ~root ~sandbox (v : Task_view.t) =
        let id = Id.to_string v.task.id in
        let ref_ = "coalesce/" ^ id in
        let mark value = ignore (errors t "export field" (C.edit_task client config.project v.task.id { Op.empty_patch with set_fields = [ (Task.Host.export, value) ] })) in
        let note body = ignore (errors t "note" (C.post client config.project (Entry.Task v.task.id) Note body)) in
        let file = Code.temp c in
        let finally () = try Sys.remove file with Sys_error _ -> () in
        Fun.protect ~finally @@ fun () ->
        let state = match Sandbox.git_status sb.control sandbox with Ok (Some g) -> Some g | _ -> None in
        let base = Option.bind state (fun (g : Sandbox.git_state) -> List.assoc_opt c.branch g.upstream) in
        let message = Printf.sprintf "%s\n\nCoalesce-Task: %s" v.task.title id in
        let export commit_dirty = Sandbox.export sb.control ~fs sandbox ~ref_ ?base ~commit_dirty ~message file in
        (* Only the tracked files' changes are committed for the agent: its
           new files are its to commit, and what it leaves untracked
           (scratch files, outputs nobody ignores) is listed for the
           reviewer instead (2t0tjm76). Nothing is committed when another
           branch is checked out. *)
        let on_ref = ref true in
        let exported =
          match export `Tracked with
          | Error ("not_on_ref", _) ->
              on_ref := false;
              export `No
          | r -> r
        in
        let left_out =
          match state with
          | Some g when !on_ref && g.untracked <> [] ->
              let shown = List.filteri (fun i _ -> i < 20) g.untracked in
              let more = List.length g.untracked - List.length shown in
              Printf.sprintf
                "\n\nLeft out, not committed (files the agent created but did not commit):\n\n%s%s"
                (String.concat "\n" (List.map (fun f -> "- `" ^ f ^ "`") shown))
                (if more > 0 || g.untracked_truncated then "\n- and more" else "")
          | _ -> ""
        in
        match exported with
        | Error ("turn_in_progress", _) -> () (* after the turn running in the workstream *)
        | Error ("nothing_to_export", _) ->
            mark "none";
            set_review v "failed";
            note (Printf.sprintf "No work to push: branch %s has no commits over %s.%s" ref_ c.branch left_out)
        | Error (("not_running" | "unreachable"), e) -> log (Printf.sprintf "%s: export: %s" id e)
        | Error (_, e) ->
            mark "failed";
            set_review v "failed";
            note (Printf.sprintf "**Export failed** for branch %s: %s" ref_ e)
        | Ok () -> (
            match Code.receive c ~ref_ file with
            | Error e ->
                mark "failed";
                set_review v "failed";
                note (Printf.sprintf "**Push failed** for branch %s: %s" ref_ e)
            | Ok (sha, n) ->
                let short = String.sub sha 0 (min 12 (String.length sha)) in
                let link = { Task.rel = Task.Commit; target = ref_ ^ "@" ^ short } in
                let links =
                  List.filter
                    (fun (l : Task.link) -> l.rel <> Task.Commit || not (String.starts_with ~prefix:(ref_ ^ "@") l.target))
                    v.task.links
                in
                ignore
                  (errors t "link the work"
                     (C.edit_task client config.project v.task.id
                        {
                          Op.empty_patch with
                          links = Some (links @ [ link ]);
                          (* For a task in review, the round now pushed
                             (with or without a pull request). *)
                          set_fields =
                            [ (Task.Host.export, sha) ]
                            @
                            if v.task.status = Task.In_review then [ (Task.Host.export_round, string_of_int v.task.round) ] else [];
                        }));
                note
                  (Printf.sprintf
                     "The work is pushed: branch %s (%d commit%s over %s, head %s) in %s. To review it:\n\n    git fetch %s %s\n    git log -p %s..FETCH_HEAD%s"
                     ref_ n (if n = 1 then "" else "s") c.branch short c.url c.url ref_ c.branch left_out);
                log (Printf.sprintf "%s: pushed %s (%s) for workstream %s" id ref_ short (Id.to_string root));
                pull_request c v ~branch:ref_)
      in
      (* An agent's verdict (it reviewed someone's task), on the task's pull
         request too, for whoever reads it there: a comment (GitHub refuses
         approvals from the pull request's own author, the bot account). *)
      t.verdict_given <-
        (fun task ~approve body ->
          match (sb.forge, get_code ()) with
          | Some make, Some c -> (
              match C.task client config.project task with
              | Ok v -> (
                  let pr = Task.String_map.find_opt Task.Host.pr v.task.fields in
                  let n =
                    Option.bind pr (fun u ->
                        match String.rindex_opt u '/' with
                        | Some i -> int_of_string_opt (String.sub u (i + 1) (String.length u - i - 1))
                        | None -> None)
                  in
                  match (n, make ~url:c.url) with
                  | Some n, Ok f -> (
                      let text =
                        Printf.sprintf "**%s** by %s (coalesce review, round %d)%s"
                          (if approve then "Approved" else "Changes requested")
                          (Handle.to_string me.handle) v.task.round
                          (if body = "" then "" else "\n\n" ^ body)
                      in
                      match
                        Result.bind (f.get_change n) (fun ch ->
                            if ch.branch = "coalesce/" ^ Id.to_string task then f.comment ch text else Ok ())
                      with
                      | Ok () -> log (Printf.sprintf "%s: verdict posted on %s" (Id.to_string task) (Option.get pr))
                      | Error e -> log (Printf.sprintf "%s: posting the verdict: %s" (Id.to_string task) (Coalesce_forge.Forge.error_to_string e)))
                  | _ -> ())
              | Error _ -> ())
          | _ -> ());
      (* A workstream's work out (SPEC §10.4, Code): after each of its
         turns, and from the loop below for what a turn did not do (the
         host stopped, the sandbox was not running then). *)
      (* One export at a time per workstream: after a turn, and from the loop,
         they would otherwise push the same task twice at once (and the
         second's refused pull request withdraw a submission that was in
         fact pushed). Each reads the tasks inside the lock: the second
         finds the work pushed. *)
      let exporting : (Id.t, Eio.Mutex.t) Hashtbl.t = Hashtbl.create 4 in
      let export_root root =
        let lock =
          match Hashtbl.find_opt exporting root with
          | Some m -> m
          | None ->
              let m = Eio.Mutex.create () in
              Hashtbl.replace exporting root m;
              m
        in
        Eio.Mutex.use_ro lock @@ fun () ->
          match get_code () with
          | Some c -> (
              match Sandbox.list sb.control ~labels:(labels root) with
              | Ok (r :: _) when r.state = "running" ->
                  (* The workstream's done tasks not exported yet, and those
                     submitted for review (again: each submission pushes
                     the fixes): below the root (itself included), the
                     principal's. *)
                  let vs = views () in
                  let rec under id =
                    Id.equal id root
                    || match Id.Map.find_opt id vs with Some { task = { parent = Some p; _ }; _ } -> under p | _ -> false
                  in
                  Id.Map.iter
                    (fun id (v : Task_view.t) ->
                      if
                        Handle.equal v.task.owner me.handle
                        && ((v.effective_status = Eff.Done && not (Task.String_map.mem Task.Host.export v.task.fields))
                           || (v.leaf && submitted v))
                        && under id
                      then (
                        ignore (Code.fetch c);
                        export_task c ~root ~sandbox:r.id v))
                    vs
              | _ -> ())
          | None -> ()
      in
      t.export_done <- (fun s -> Option.iter export_root s.link.root);
      (* Review feedback (SPEC §10.4, Pull requests): the pull requests of
         this principal's tasks in review, looked at every [follow]
         seconds. What was said is mirrored on the task, once (its log is
         the record: each entry ends with the forge's id); reviews asking
         for changes, and comments, make the task the agent's to work on
         again ([review] = [changes]: its sandbox resumes) and reach its
         session as a prompt. *)
      let mirrored = Printf.sprintf "<!-- forge:%s -->" in
      let contains s sub =
        let n = String.length sub in
        let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
        at 0
      in
      let render (e : Coalesce_forge.Forge.event) =
        let module F = Coalesce_forge.Forge in
        let lines l =
          String.concat ""
            (List.map
               (fun (c : F.line_comment) ->
                 Printf.sprintf "\n- `%s%s`: %s" c.path (match c.line with Some n -> ":" ^ string_of_int n | None -> "") c.body)
               l)
        in
        match e with
        | Review r ->
            Printf.sprintf "**Review** by %s: %s%s%s" r.author (F.verdict_to_string r.verdict)
              (if r.body = "" then "" else "\n\n" ^ r.body)
              (if r.comments = [] then "" else "\n" ^ lines r.comments)
        | Comment c ->
            Printf.sprintf "**Comment** by %s%s:\n\n%s" c.author
              (match c.at with Some l -> Printf.sprintf " on `%s%s`" l.path (match l.line with Some n -> ":" ^ string_of_int n | None -> "") | None -> "")
              c.body
      in
      let actionable (e : Coalesce_forge.Forge.event) =
        match e with Review { verdict = Changes_requested | Commented; _ } | Comment _ -> true | Review _ -> false
      in
      let bots = Hashtbl.create 1 in
      let bot (f : Coalesce_forge.Forge.t) =
        match Hashtbl.find_opt bots f.repository with
        | Some l -> l
        | None ->
            let l = match f.whoami () with Ok l -> Some l | Error _ -> None in
            if l <> None then Hashtbl.replace bots f.repository l;
            l
      in
      let pr_number url =
        match String.rindex_opt url '/' with
        | Some i -> int_of_string_opt (String.sub url (i + 1) (String.length url - i - 1))
        | None -> None
      in
      (* What becomes of a pull request (SPEC §10.4, Merging): a task in
         review that every reviewer approved is squash-merged, the head they
         reviewed, then completed; a merge by hand completes it too (once
         approved); a pull request closed without merging gives the task
         back, and its sponsor is asked what to do. Notes that should be
         said once are marked by the field [pr_outcome]. *)
      let outcome (f : Coalesce_forge.Forge.t) (v : Task_view.t) (ch : Coalesce_forge.Forge.change) =
        let module F = Coalesce_forge.Forge in
        let id = v.task.id and ids = Id.to_string v.task.id in
        let field k = Task.String_map.find_opt k v.task.fields in
        let note body = ignore (errors t "note" (C.post client config.project (Entry.Task id) Note body)) in
        let mark value =
          ignore
            (errors t "pr_outcome field"
               (C.edit_task client config.project id { Op.empty_patch with set_fields = [ (Task.Host.pr_outcome, value) ] }))
        in
        let finish how =
          match C.complete client config.project id ~force:false () with
          | Ok _ ->
              ignore (f.delete_branch ch.branch);
              note (Printf.sprintf "**Merged** (%s): %s. The task is done." how ch.url);
              log (Printf.sprintf "%s: merged (%s), done" ids how)
          | Error e -> log (Format.asprintf "%s: completing after the merge: %a" ids C.pp_error e)
        in
        let approved = v.task.status = Task.In_review && Task.approved v.task in
        (* Only the task's own pull request, at the head this host pushed
           (field [export]): the [pr] field is no proof (84jyqfmf §2.1). *)
        let own_branch = ch.branch = "coalesce/" ^ ids in
        let hex s = String.length s >= 7 && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s in
        (* The head this host pushed for the current round (a full sha now;
           a 12-character prefix from before). *)
        let reviewed_head =
          (not (submitted v))
          && match field Task.Host.export with Some h when hex h -> String.starts_with ~prefix:h ch.head | _ -> false
        in
        let back_to_agent key text why =
          if field Task.Host.pr_outcome <> Some key && Option.is_some (errors t "withdraw from review" (C.start client config.project id))
          then begin
            mark key;
            note (Printf.sprintf "**Not merged:** %s (%s). Back to its agent." why ch.url);
            Hashtbl.replace t.feedback id text;
            Hashtbl.replace t.pending_resume id v;
            t.poke ();
            wake_retry t
          end
        in
        let refuse key why =
          if field Task.Host.pr_outcome <> Some key then begin
            mark key;
            note (Printf.sprintf "**Not merged:** %s (%s)." why ch.url);
            log (Printf.sprintf "%s: not merged: %s" ids why)
          end
        in
        if not own_branch then
          refuse "wrong-branch"
            (Printf.sprintf "the pull request in the field `pr` is for branch %s, not this task's coalesce/%s" ch.branch ids)
        else
        match ch.state with
        (* Approved before this round's work was pushed: wait for the push. *)
        | F.Open when approved && submitted v -> ()
        | F.Open when approved && not reviewed_head ->
            back_to_agent ("moved-" ^ string_of_int v.task.round)
              (Printf.sprintf
                 "Your pull request %s was approved, but its branch's head is not the work that was pushed for review \
                  (something was pushed to it since). Check what is on your branch, commit what should be there, then \
                  call complete to submit it again."
                 ch.url)
              "its branch's head is not the work that was pushed for review"
        | F.Open when approved -> (
            let title = Printf.sprintf "%s (%s)" v.task.title ids in
            let message = Printf.sprintf "Coalesce-Task: %s\nPull request: %s" ids ch.url in
            match f.merge ch ~title ~message with
            | Ok () -> finish "squashed"
            | Error (F.Conflict why) ->
                (* Not mergeable as reviewed: back to its agent, to bring the
                   base branch in (new commits: never rewritten), then a new
                   round of review. *)
                if field Task.Host.pr_outcome <> Some ("conflict-" ^ string_of_int v.task.round) then begin
                  mark ("conflict-" ^ string_of_int v.task.round);
                  note (Printf.sprintf "**Cannot merge** %s: %s. Back to its agent." ch.url why);
                  ignore (errors t "withdraw from review" (C.start client config.project id));
                  Hashtbl.replace t.feedback id
                    (Printf.sprintf
                       "Your pull request %s was approved but cannot be merged (%s). Merge the base branch into yours \
                        (git merge upstream/%s: new commits, never a rewrite), resolve any conflicts, commit, then \
                        call complete: a new round of review."
                       ch.url why ch.base);
                  Hashtbl.replace t.pending_resume id v;
                  t.poke ();
                  wake_retry t
                end
            | Error e -> log (Printf.sprintf "%s: merging %s: %s" ids ch.url (F.error_to_string e)))
        | F.Merged when approved -> finish "by hand, on GitHub"
        | F.Merged ->
            if field Task.Host.pr_outcome <> Some "merged" then begin
              mark "merged";
              note
                (Printf.sprintf
                   "**Merged by hand** on GitHub (%s), before every reviewer approved: the task is done once they do (or \
                    once a project admin changes its reviewers)."
                   ch.url)
            end
        | F.Closed ->
            if field Task.Host.pr_outcome <> Some "closed" then begin
              mark "closed";
              if v.task.status = Task.In_review then ignore (errors t "withdraw from review" (C.start client config.project id));
              ignore (errors t "give back" (C.release client config.project id));
              ignore
                (errors t "ask"
                   (C.post client config.project (Entry.Task id) Question
                      (Printf.sprintf
                         "**Pull request closed without merging:** %s. The task is back to todo. What now: drop the task \
                          (cancel it), redo it differently (say how), or reopen the pull request?"
                         ch.url)));
              log (Printf.sprintf "%s: pull request closed without merging" ids)
            end
        | F.Open -> ()
      in
      let follow_reviews () =
        match (sb.forge, get_code ()) with
        | Some make, Some c -> (
            match make ~url:c.url with
            | Error _ -> ()
            | Ok f ->
                Id.Map.iter
                  (fun id (v : Task_view.t) ->
                    let field k = Task.String_map.find_opt k v.task.fields in
                    match (v.task.status, Option.bind (field Task.Host.pr) pr_number) with
                    | (Task.In_review | Task.In_progress), Some n when Handle.equal v.task.owner me.handle && v.leaf -> (
                        let events =
                          Result.bind (f.get_change n) (fun ch ->
                              outcome f v ch;
                              (* Another branch's pull request: none of its
                                 feedback is this task's (84jyqfmf §2.1). *)
                              if ch.branch <> "coalesce/" ^ Id.to_string id then Ok [] else f.events ch)
                        in
                        match events with
                        | Error e -> log (Printf.sprintf "%s: pull request: %s" (Id.to_string id) (Coalesce_forge.Forge.error_to_string e))
                        | Ok events -> (
                            let seen =
                              match C.entries client config.project (Entry.Task id) with
                              | Ok l -> fun e -> List.exists (fun (x : Entry.t) -> contains x.body (mirrored (Coalesce_forge.Forge.event_id e))) l
                              | Error _ -> fun _ -> true
                            in
                            let me_on_forge = bot f in
                            let fresh =
                              List.filter (fun e -> (not (seen e)) && Some (Coalesce_forge.Forge.event_author e) <> me_on_forge) events
                            in
                            List.iter
                              (fun e ->
                                ignore
                                  (errors t "mirror review"
                                     (C.post client config.project (Entry.Task id) Note
                                        (render e ^ "\n\n" ^ mirrored (Coalesce_forge.Forge.event_id e)))))
                              fresh;
                            let todo = List.filter actionable fresh in
                            if todo <> [] then (
                              (* Back to its agent: withdrawn from review. *)
                              if v.task.status = Task.In_review then
                                ignore (errors t "withdraw from review" (C.start client config.project id));
                              let text =
                                Printf.sprintf
                                  "Feedback on your pull request %s:\n\n%s\n\nAddress it: commit your fixes on your branch, then \
                                   call complete to push them to the pull request (ask, if something is unclear)."
                                  (Option.value (field Task.Host.pr) ~default:"")
                                  (String.concat "\n\n" (List.map render todo))
                              in
                              log (Printf.sprintf "%s: review feedback (%d)" (Id.to_string id) (List.length todo));
                              match Hashtbl.find_opt t.sessions id with
                              | Some s when s.link.alive ->
                                  Hashtbl.replace t.fed id ();
                                  enqueue s { text; acks = []; close = false }
                              | _ ->
                                  Hashtbl.replace t.feedback id
                                    (match Hashtbl.find_opt t.feedback id with Some earlier -> earlier ^ "\n\n" ^ text | None -> text);
                                  (* Its session reopens once the sandbox runs again. *)
                                  Hashtbl.replace t.pending_resume id v;
                                  t.poke ();
                                  wake_retry t)))
                    | _ -> ())
                  (views ()))
        | _ -> ()
      in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec loop () =
            Eio.Time.sleep clock sb.follow;
            (try follow_reviews () with Eio.Io _ as e -> log ("reviews: " ^ Printexc.to_string e));
            (* Feedback waiting for its session: its agent asked for, so
               that the attach (once its sandbox runs) wakes the resume. *)
            Hashtbl.iter (fun id _ -> ignore (t.link_for id)) (Hashtbl.copy t.feedback);
            (* Work left unpushed (a submitted round, a done task not
               exported) in a workstream whose sandbox runs and where no
               turn runs: pushed now, level-triggered (84jyqfmf). *)
            let vs = views () in
            List.iter
              (fun (root, _) ->
                (* Every task of its under the root, done ones included (the
                   workstream's members are its open tasks only). A done
                   root has no workstream: its sandbox is not kept for this
                   (its own task). *)
                let left =
                  Id.Map.exists
                    (fun id (v : Task_view.t) ->
                      Handle.equal v.task.owner me.handle
                      && Id.equal (Sandbox.root_of ~me:me.handle vs id) root
                      && ((v.leaf && submitted v)
                         || (v.effective_status = Eff.Done && not (Task.String_map.mem Task.Host.export v.task.fields))))
                    vs
                in
                let in_turn =
                  Hashtbl.fold (fun _ s acc -> acc || (s.link.root = Some root && Hashtbl.mem t.busy s.task)) sessions false
                in
                if left && not in_turn then export_root root)
              (Sandbox.workstreams ~me:me.handle vs);
            (* Done roots of its whose work is not exported, their sandbox
               kept for it by the reconciler (0s9a39pm): exported from
               here, one listing of its sandboxes for all of them. (Done
               tasks from before exports existed never get [export]: on
               such a project this listing runs every round.) *)
            let any_unexported =
              Id.Map.exists
                (fun _ (v : Task_view.t) ->
                  Handle.equal v.task.owner me.handle
                  && v.effective_status = Eff.Done
                  && not (Task.String_map.mem Task.Host.export v.task.fields))
                vs
            in
            if any_unexported && Option.is_some (get_code ()) then (
              match
                Sandbox.list sb.control
                  ~labels:[ (Sandbox.label_project, config.project); (Sandbox.label_principal, Handle.to_string me.handle) ]
              with
              | Ok records ->
                  let open_roots = List.map fst (Sandbox.workstreams ~me:me.handle vs) in
                  List.iter
                    (fun (r : Sandbox.record) ->
                      match Sandbox.task_of r with
                      (* The sandboxes the reconciler keeps for it, by the same
                         predicate: not an open workstream's (handled above). *)
                      | Some id
                        when r.state = "running"
                             && (not (Sandbox.is_review r))
                             && (not (List.exists (Id.equal id) open_roots))
                             && Sandbox.unexported_under ~me:me.handle vs id ->
                          let in_turn =
                            Hashtbl.fold (fun _ s acc -> acc || (s.link.root = Some id && Hashtbl.mem t.busy s.task)) sessions false
                          in
                          if not in_turn then export_root id
                      | _ -> ())
                    records
              | Error e -> log ("sandboxes: " ^ e));
            (* Reviews it owes without a session yet (its sandbox was not
               running when asked, or the host restarted). *)
            List.iter
              (fun id -> if (not (Hashtbl.mem t.sessions id)) && t.link_for id <> None then start_review_session t id ~acks:[])
              (Sandbox.reviewing ~me:me.handle (views ()));
            loop ()
          in
          forever log "the follow loop" loop);
      (* The base branch moving: the live sandboxes follow (only their
         upstream refs; the agent's work is never touched). *)
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec follow () =
            Eio.Time.sleep clock sb.follow;
            Hashtbl.iter
              (fun root (l : link) ->
                if l.alive then
                  match Sandbox.list sb.control ~labels:(labels root) with
                  | Ok (r :: _) when r.state = "running" -> seed_sandbox ~root r.id
                  | _ -> ())
              (Hashtbl.copy links);
            follow ()
          in
          forever log "following main" follow);
      let attach task =
        match running task with
        | None -> None
        | Some r -> (
            let cfg =
              { Attach.base = Uri.of_string sb.control.base; token = sb.control.token; sandbox = r.id; epoch }
            in
            match Attach.connect ~log:(fun m -> log (Id.to_string task ^ ": " ^ m)) ~sw ~net ~clock cfg with
            | Error (Attach.Lost why) ->
                log (Printf.sprintf "%s: cannot attach: %s" (Id.to_string task) why);
                None
            | Error (Attach.Exited status) ->
                log (Printf.sprintf "%s: the agent has exited (%s)" (Id.to_string task) (Yojson.Safe.to_string status));
                None
            | Ok a -> (
                let conn = Option.value (Attach.channel a) ~default:(random_hex 16) in
                (* Another agent than the one an earlier run left in a turn:
                   that turn is over. *)
                (* The sessions an earlier run had in this workstream: their
                   tools first (the relay replays their unanswered calls),
                   and their turns over if this is another agent. *)
                let vs = views () in
                let members =
                  task :: Hashtbl.fold (fun st _ acc -> if Id.equal (Sandbox.root_of ~me:me.handle vs st) task then st :: acc else acc) t.state []
                in
                List.iter
                  (fun st ->
                    (match Hashtbl.find_opt t.state st with
                    | Some a when a.channel <> conn -> end_stale t st
                    | _ -> ());
                    register_mcp t st)
                  (List.sort_uniq Id.compare members);
                let acp =
                  Acp.over ~id_prefix:(string_of_int epoch) ~on_stale:(on_stale ~task) ~sw ~send:(Attach.send a)
                    ~receive:(fun () -> Attach.receive a)
                    ~on_update:(on_update ~conn) ~on_permission:(on_permission ~task:(Some task) ~conn)
                    ~on_mcp:(on_mcp mcp_servers ~conn)
                    ~log:(fun m -> log (Id.to_string task ^ ": agent: " ^ m))
                    ()
                in
                match Acp.initialize acp with
                | exception Acp.Rpc_error { message; _ } ->
                    log (Printf.sprintf "%s: initialize: %s" (Id.to_string task) message);
                    None
                | info ->
                    let mcp_mode = if info.mcp_acp then `Acp else `None in
                    log
                      (Printf.sprintf "%s: attached to sandbox %s (agent: %s; coalesce tools %s)"
                         (Id.to_string task) r.id
                         (reopening info)
                         (describe_mode mcp_mode));
                    let link =
                      {
                        conn;
                        acp;
                        load_session = info.load_session;
                        resume_session = info.resume_session;
                        mcp_mode;
                        alive = true;
                        root = Some task;
                        confined = r.egress = "allowlist";
                      }
                    in
                    Hashtbl.replace links task link;
                    (* The code, before any session starts in it. *)
                    seed_sandbox ~root:task r.id;
                    Eio.Fiber.fork_daemon ~sw (fun () ->
                        let why =
                          match Eio.Promise.await (Attach.ending a) with
                          | Attach.Exited status -> "the agent exited: " ^ Yojson.Safe.to_string status
                          | Attach.Lost why -> why
                        in
                        link.alive <- false;
                        (* Its permission requests will never be answered
                           through it: released (the relay resends them
                           to the next attach). *)
                        Hashtbl.iter (fun _ s -> if s.link == link then resolve_pending t s.task None) sessions;
                        Hashtbl.iter (fun _ s -> if s.link == link then end_stale t s.task) sessions;
                        end_stale t task;
                        (match Hashtbl.find_opt links task with Some l when l == link -> Hashtbl.remove links task | _ -> ());
                        log (Printf.sprintf "%s: %s" (Id.to_string task) why);
                        (* Wake its session, which then ends. *)
                        Hashtbl.iter
                          (fun _ s -> if s.link == link then enqueue s { text = ""; acks = []; close = false })
                          sessions;
                        `Stop_daemon);
                    Some link))
      in
      (* Attaching (waiting for the sandbox, connecting, seeding the code)
         happens in the background, one at a time per workstream, so that
         the notification loop never waits on it: meanwhile the
         workstream's notifications are held, and handled again as soon as
         the agent is reachable. *)
      let attaching : (Id.t, unit) Hashtbl.t = Hashtbl.create 4 in
      t.link_for <-
        (fun task ->
          let root = root_of task in
          match Hashtbl.find_opt links root with
          | Some l when l.alive -> Some l
          | _ ->
              if not (Hashtbl.mem attaching root) then begin
                Hashtbl.replace attaching root ();
                Eio.Fiber.fork_daemon ~sw (fun () ->
                    (match attach root with
                    | Some _ -> wake_retry t
                    | None -> ()
                    | exception e -> log (Printf.sprintf "%s: attaching: %s" (Id.to_string root) (Printexc.to_string e)));
                    Hashtbl.remove attaching root;
                    `Stop_daemon)
              end;
              None);
      log
        (Printf.sprintf "%s on %s, as %s: sessions in sandboxes on %s (epoch %d)" config.project server
           (Handle.to_string me.handle) sb.control.base epoch));
  host := Some t;
  (* The principal's profile (§9.2, Profiles), followed: a new permission
     policy applies at once; new sandbox settings apply to the sandboxes
     created from then on (abscind fixes image, agent and egress at
     creation), which the running workstreams are told; another runtime or
     profile needs a restart. *)
  Option.iter
    (fun name ->
      let current = ref (match C.profile client name with Ok p -> Some p | Error _ -> None) in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec watch () =
            Eio.Time.sleep clock profile_interval;
            (match C.whoami client with
            | Ok p when p.profile <> Some name ->
                log
                  (Printf.sprintf "the principal's profile is now %s, not %s: restart the host to run as it says"
                     (Option.value p.profile ~default:"none") name)
            | Error _ -> ()
            | Ok _ -> (
                match (C.profile client name, !current) with
                | Ok n, Some o when n <> o ->
                    current := Some n;
                    if n.permissions <> o.permissions then begin
                      t.permissions <- policy_of_string n.permissions;
                      log (Printf.sprintf "profile %s: permissions %s, from now on" name n.permissions)
                    end;
                    if n.model <> o.model then begin
                      t.model <- n.model;
                      t.sandbox_spec <- Option.map (fun (sp : Sandbox.config) -> { sp with model = n.model }) t.sandbox_spec;
                      log (Printf.sprintf "profile %s: model %s, for running sessions from their next turn" name
                             (Option.value n.model ~default:"(the agent's default)"));
                      Hashtbl.iter (fun _ s -> if s.link.alive then apply_model t s) t.sessions
                    end;
                    if n.runtime <> o.runtime || n.command <> o.command then
                      log (Printf.sprintf "profile %s: its runtime changed: restart the host to apply it" name);
                    if n.image <> o.image || n.agent <> o.agent || n.egress_allow <> o.egress_allow || n.open_egress <> o.open_egress
                    then begin
                      t.sandbox_spec <-
                        Option.map
                          (fun (s : Sandbox.config) ->
                            { s with image = n.image; agent = n.agent; egress_allow = n.egress_allow; allow_open_egress = n.open_egress })
                          t.sandbox_spec;
                      log (Printf.sprintf "profile %s: new sandbox settings, for the sandboxes created from now on" name);
                      (* The workstreams whose sandbox keeps the old ones. *)
                      Hashtbl.iter
                        (fun _ s ->
                          match s.link.root with
                          | Some r when s.link.alive && Id.equal r s.task ->
                              ignore
                                (errors t "note"
                                   (C.post client config.project (Entry.Task r) Note
                                      (Printf.sprintf
                                         "The profile **%s** changed its sandbox settings (image, agent or egress). This \
                                          workstream's sandbox keeps the old ones until it is recreated (when it is \
                                          suspended and resumed, or removed)."
                                         name)))
                          | _ -> ())
                        t.sessions;
                      t.poke ()
                    end
                | Ok n, None -> current := Some n
                | _ -> ()));
            watch ()
          in
          forever log "watching the profile" watch))
    config.profile;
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
          if Task.String_map.mem Task.Host.acp_session v.task.fields && not (Hashtbl.mem t.sessions v.task.id) then
            ignore (resume_session t v ~prompt:None ~acks:[]))
        l);
  (* Held notifications, handled again from time to time. *)
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec retry () =
        (* Every 15 seconds, or as soon as an agent becomes reachable. *)
        if not t.retry_asked then
          ignore (Eio.Time.with_timeout clock 15. (fun () -> Ok (Eio.Condition.await_no_mutex t.retry_now)));
        t.retry_asked <- false;
        (* Sessions of an earlier run whose agent was not reachable yet. *)
        let pending = Hashtbl.fold (fun task v acc -> (task, v) :: acc) t.pending_resume [] in
        Hashtbl.reset t.pending_resume;
        List.iter
          (fun (task, v) -> if not (Hashtbl.mem t.sessions task) then ignore (resume_session t v ~prompt:None ~acks:[]))
          pending;
        let ids = List.rev t.held in
        t.held <- [];
        List.iter (fun id -> Option.iter (handle_guarded t) (Hashtbl.find_opt t.in_flight id)) (List.rev ids);
        retry ()
      in
      forever t.log "the retry loop" retry);
  let rec loop backoff =
    match C.inbox ~project:config.project ~wait:60 client with
    | Error (C.Api { status = 401; _ } as e) ->
        (* Its token revoked, or its principal disabled (SPEC §1.3): its
           sandboxes are suspended (the reconciler, cut off, does it), then
           the host stops. *)
        log (Format.asprintf "inbox: %a: no longer authorised; suspending the sandboxes, then stopping" C.pp_error e);
        t.poke ();
        Eio.Time.sleep clock 10.;
        failwith "this host's principal is no longer authorised (token revoked, or disabled)"
    | Error e ->
        log (Format.asprintf "inbox: %a" C.pp_error e);
        Eio.Time.sleep clock backoff;
        loop (Float.min 60. (backoff *. 2.))
    | Ok l ->
        List.iter
          (fun (n : Notification.t) ->
            if not (Hashtbl.mem t.in_flight n.id || Hashtbl.mem t.delivered n.id) then begin
              Hashtbl.replace t.in_flight n.id n;
              handle_guarded t n
            end)
          l;
        (* Everything still in the inbox is being delivered: wait for new
           ones without spinning. *)
        if l <> [] && List.for_all (fun (n : Notification.t) -> Hashtbl.mem t.in_flight n.id || Hashtbl.mem t.delivered n.id) l then
          Eio.Time.sleep clock 1.;
        loop 1.
  in
  loop 1.
