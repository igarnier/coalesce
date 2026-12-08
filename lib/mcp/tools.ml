(* The coalesce toolset (SPEC §10.5): what an agent may do on the board, as
   MCP tools over the typed client. Every tool defaults to the [scope] task
   (the session's task); writes outside the scope's subtree are refused,
   reads are allowed in the whole project. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

(** Signals for the agent host: the agent asked a question, or completed a
    task. *)
type event =
  | Asked of Id.t
  | Completed of Id.t
  | Reviewed of { task : Id.t; approve : bool; body : string }  (** the agent gave its verdict *)

type config = {
  client : C.t;
  project : string;
  scope : Id.t option;  (** the subtree the agent works on; [None]: the whole project *)
  round : int option;
      (** a review's session: the round of [scope] it reviews, sent with its
          verdict there (4dpmaecz); the agent does not say it *)
  on_event : event -> unit;
}

exception Refused of string

(* What reaches the agent goes through Shown (n230e9a9): its results take
   a Shown.t, so that no text from the board reaches it raw. *)
module S = Shown

module Mcp = struct
  include Mcp

  let ok (t : S.t) = ok (S.to_string t)
  let error (t : S.t) = error (S.to_string t)
end

(* A result of the program's own words around ids, links, handles and
   numbers only (never a title, a body or a path from the board). *)
let ok_program fmt = Printf.ksprintf (fun s -> Mcp.ok (S.literal s)) fmt

let refuse fmt = Printf.ksprintf (fun s -> raise (Refused s)) fmt
let api what = function Ok x -> x | Error e -> refuse "%s: %s" what (Format.asprintf "%a" C.pp_error e)

(* ---------- Arguments ---------- *)

let member = Coalesce_api.J.field

let str_opt args k =
  match member k args with
  | Some (`String s) when String.trim s <> "" -> Some s
  | None | Some `Null | Some (`String _) -> None
  | Some _ -> refuse "argument %s: expected a string" k

let str args k = match str_opt args k with Some s -> s | None -> refuse "argument %s is required" k

let bool_opt args k =
  match member k args with Some (`Bool b) -> Some b | None | Some `Null -> None | Some _ -> refuse "argument %s: expected a boolean" k

let strings args k =
  match member k args with
  | Some (`List l) -> List.map (function `String s -> s | _ -> refuse "argument %s: expected strings" k) l
  | None | Some `Null -> []
  | Some _ -> refuse "argument %s: expected an array of strings" k

(* ---------- Tasks and the scope ---------- *)

(* A call's resolutions, kept for the call (its fiber): the wrapper
   resolves a write's targets, and the body the same ids again, at no
   second request. *)
let resolutions : (string, Id.t) Hashtbl.t Eio.Fiber.key = Eio.Fiber.create_key ()

let resolve cfg s =
  let lookup () = api ("task " ^ s) (C.resolve cfg.client cfg.project s) in
  match Eio.Fiber.get resolutions with
  | None -> lookup ()
  | Some h -> (
      match Hashtbl.find_opt h s with
      | Some id -> id
      | None ->
          let id = lookup () in
          Hashtbl.replace h s id;
          id)

(** The task named by argument [k], or else the scope task. *)
let task_arg cfg args k =
  match (str_opt args k, cfg.scope) with
  | Some s, _ -> resolve cfg s
  | None, Some t -> t
  | None, None -> refuse "argument %s is required (this session has no task of its own)" k

(* [task] is the scope or below it. *)
let in_scope cfg task =
  match cfg.scope with
  | None -> true
  | Some root ->
      let rec up id =
        Id.equal id root
        ||
        match (api "task" (C.task cfg.client cfg.project id)).task.parent with Some p -> up p | None -> false
      in
      up task

let writable cfg task =
  if not (in_scope cfg task) then
    refuse "%s is outside your subtree (%s): you may only change tasks there" (Id.to_string task)
      (match cfg.scope with Some r -> Id.to_string r | None -> "")

(* ---------- Access: what a tool may change, declared ---------- *)

(** What a write changes: a task, or the project's root (a task created
    without a parent). *)
type target = Task of Id.t | Project_root

(** A tool's access, declared when it is made (the wrapper checks it, so
    a tool cannot forget): it reads only; it writes these targets, each in
    the session's scope (the project's root only without a scope); or it
    writes outside the scope, for the reason given. *)
type access = Read | Writes of (Yojson.Safe.t -> target list) | Writes_outside of string

let check_target cfg = function
  | Task t -> writable cfg t
  | Project_root -> (
      match cfg.scope with
      | Some r -> refuse "a task at the project's root is outside your subtree (%s): give a parent in it" (Id.to_string r)
      | None -> ())

(* ---------- Rendering ---------- *)

let id = Id.to_string

(* A task's id as a markdown link to its web page, for whoever reads the
   result to pass on (see [instructions]). *)
let link cfg t = Printf.sprintf "[%s](%s)" (id t) (C.task_url cfg.client cfg.project t)

let task_line cfg (v : V1.Bundle.line) =
  S.concat S.empty
    [
      S.literal
        (Printf.sprintf "- %s [%s" (link cfg v.id) (Eff.to_string v.effective_status));
      (* Shown by its text unless ready (a newer server's too). *)
      (if Task_view.is_ready v.readiness then S.empty
       else match v.readiness with Some r -> S.( ^ ) (S.literal ", ") (S.inline (Task_view.readiness_to_string r)) | None -> S.empty);
      S.literal "] ";
      S.inline v.title;
      S.literal (Printf.sprintf " (owner %s)" (Handle.to_string v.owner));
    ]

(** The context bundle (SPEC §5.3) as markdown, for the agent: titles and
    one-line values escaped, bodies framed (Shown), so that no text of the
    board passes for the bundle's own (an entry's header, the host's mark). *)
(* The agents' bundle (j8kjmqq1, SPEC §5.3), bounded by the server
   ([bounded]: nothing unbounded crosses the wire): each section rendered as
   given, with what it left out said from the server's totals. *)
let render_context cfg (c : V1.Bundle.t) =
  let task_line = task_line cfg in
  let parts = ref [] in
  let add t = parts := t :: !parts in
  let l = S.literal and i = S.inline in
  let t = c.task.line in
  add (l "# "); add (i t.title); add (l (Printf.sprintf " (%s)\n\n" (link cfg t.id)));
  add (l (Printf.sprintf "- Status: %s" (Eff.to_string t.effective_status)));
  (match t.readiness with Some r -> add (l " ("); add (i (Task_view.readiness_to_string r)); add (l ")") | None -> ());
  add (l (Printf.sprintf "\n- Owner: %s\n- Priority: %s\n" (Handle.to_string t.owner) (Task.priority_to_string t.priority)));
  Option.iter
    (fun (w : Task.waiting) ->
      add
        (l
           (Printf.sprintf "- Open question by %s, asked of %s; waiting on: %s\n" (Handle.to_string w.by)
              (String.concat ", " (List.map Handle.to_string (Handle.Set.elements w.on)))
              (String.concat ", " (List.map Handle.to_string (Handle.Set.elements (Task.waiting_for w)))))))
    c.task.waiting;
  add (l "\n"); add (S.framed c.task.description); add (l "\n");
  Option.iter (fun a -> add (l "\n## Acceptance criteria\n\n"); add (S.framed a); add (l "\n")) c.task.acceptance;
  if c.ancestors <> [] then begin
    add (l "\n## Enclosing tasks, from the root\n");
    (* The nearest ones, root first; described: the nearest
       [ancestors_described]. *)
    let hidden = c.ancestors_total - List.length c.ancestors in
    if hidden > 0 then
      add (l (Printf.sprintf "\n(%d more enclosing tasks, up to the root, not shown.)\n" hidden));
    List.iter
      (fun (a : V1.Bundle.ancestor) ->
        add (l "\n### "); add (i a.of_.title); add (l (Printf.sprintf " (%s)\n\n" (id a.of_.id)));
        match a.description_ with
        | Some d -> add (S.framed d); add (l "\n")
        | None -> add (l "(Description not shown: read it with context on this task.)\n"))
      c.ancestors
  end;
  (* Each list as given, and how many more. *)
  let section title ?(more = "") ls total =
    if ls <> [] || total > 0 then begin
      add (l (Printf.sprintf "\n## %s\n\n" title));
      List.iter (fun v -> add (task_line v); add (l "\n")) ls;
      let n = total - List.length ls in
      if n > 0 then add (l (Printf.sprintf "(%d more not shown%s.)\n" n more))
    end
  in
  section "Prerequisites" c.prerequisites c.prerequisites_total;
  section "Dependents" c.dependents c.dependents_total;
  section "Subtasks" ~more:(Printf.sprintf ": list them with list, under=%s" (id t.id)) c.children c.children_total;
  let item = function
    | Timeline.Entry (e : Entry.t) ->
        add
          (l
             (Printf.sprintf "\n--- %s %s (%s)\n" (Timestamp.to_string e.at) (Entry.author_shown e)
                (Entry.kind_to_string e.kind)));
        add (S.framed e.body); add (l "\n");
        if e.choices <> [] then begin
          add (l "Choices: "); add (S.concat (l " | ") (List.map i e.choices)); add (l "\n")
        end
    | Timeline.Revision r ->
        add (l (Printf.sprintf "\n--- %s " (Timestamp.to_string r.at))); add (i r.actor); add (l ": "); add (i r.summary); add (l "\n");
        (* Its reason (ba0yx3ht): a reopen's is what the next agent on the
           task needs. Framed as an entry's body. *)
        Option.iter (fun reason -> add (S.framed reason); add (l "\n")) r.reason
  in
  if c.timeline <> [] || c.timeline_pinned <> [] then begin
    add (l "\n## Log\n");
    (* Older than the page, kept whatever their age: the latest handoff, the
       latest decision, the open question. *)
    if c.timeline_pinned <> [] then begin
      add (l "\n(Older entries kept for their weight: the latest handoff, the latest decision, the open question.)\n");
      List.iter item c.timeline_pinned
    end;
    (match c.timeline_earlier with
    | Some cursor ->
        let shown = List.length c.timeline in
        add
          (l
             (Printf.sprintf "\n(%d earlier items not shown, of %d: call context with before=%s to read the page before.)\n"
                (c.timeline_total - shown) c.timeline_total cursor))
    | None -> ());
    List.iter item c.timeline
  end;
  if c.artifacts <> [] || c.artifacts_total > 0 then begin
    add (l "\n## Artifacts\n");
    (* Those the server inlined, the others by name, the rest counted. *)
    List.iter
      (fun (path, content) ->
        match content with
        | Some s -> add (l "\n### "); add (i path); add (l "\n\n"); add (S.framed (Text.normalize_body s)); add (l "\n")
        | None -> add (l "\n- "); add (i path); add (l "\n"))
      c.artifacts;
    let n = c.artifacts_total - List.length c.artifacts in
    if n > 0 then add (l (Printf.sprintf "\n(%d more files not shown: list them with list_artifacts.)\n" n))
  end;
  S.concat S.empty (List.rev !parts)

(* ---------- Schemas ---------- *)

let prop ?(kind = "string") ?enum description : Yojson.Safe.t =
  `Assoc
    ([ ("type", `String kind); ("description", `String description) ]
    @ match enum with Some l -> [ ("enum", `List (List.map (fun s -> `String s) l)) ] | None -> [])

let strings_prop description : Yojson.Safe.t =
  `Assoc [ ("type", `String "array"); ("items", `Assoc [ ("type", `String "string") ]); ("description", `String description) ]

let schema ?(required = []) props : Yojson.Safe.t =
  `Assoc
    [
      ("type", `String "object");
      ("properties", `Assoc props);
      ("required", `List (List.map (fun s -> `String s) required));
      ("additionalProperties", `Bool false);
    ]

let task_prop = ("task", prop "Task id or unique prefix (at least 4 characters); default: your task")

(* ---------- The tools ---------- *)

let max_artifact = 1024 * 1024

(** The fields the agent host keeps on a task (SPEC §10.4, the host.
    fields): its record, which its agent must not forge (the server lets
    the owner write them, and the agent acts as the owner). The names
    before the prefix too, only for sessions that still know them. *)
let host_field = Task.Host.reserved

(* The writes a visit may make, besides every read: a review session (SPEC
   §10.4, Reviews) says and gives its verdict, nothing that changes the
   task it reviews; an answer session (Questions on others' tasks) says,
   not even a verdict. *)
let visit_writes = function `Own -> [] | `Review -> [ "post"; "review" ] | `Answer -> [ "post" ]

(** Whose session the tools serve: its own task's, a review's, or an
    answer's on another's task. *)
type mode = [ `Own | `Review | `Answer ]

(* An artifact's content, as put_artifact reads it: what it is charged
   for too (one reading, so that the charge follows the argument). *)
let artifact_content args = match args with `Assoc l -> (match List.assoc_opt "content" l with Some (`String s) -> Some s | _ -> None) | _ -> None

(* What a call costs against the session's limits (hyvyfy85): a write
   (any tool but a reader, by its declared access), a task created, the
   bytes of an artifact. *)
let cost name access args =
  let writes = match access with Read -> 0 | Writes _ | Writes_outside _ -> 1 in
  let subtasks = if name = "create_subtask" || name = "create_task" then 1 else 0 in
  let bytes =
    if name = "put_artifact" then Option.fold ~none:0 ~some:String.length (artifact_content args) else 0
  in
  (writes, subtasks, bytes)

(* A tool, made only by [wrap] (abstract): so every tool offered gets, by
   construction, the session's limits, its declared access checked before
   its body runs, and every error through Shown. A raw Mcp.tool cannot be
   offered (w32dh5ga). *)
module Tool : sig
  type t

  val wrap :
    ?limits:Limits.t ->
    config ->
    string ->
    string ->
    ?required:string list ->
    access:access ->
    (string * Yojson.Safe.t) list ->
    (Yojson.Safe.t -> Mcp.result) ->
    t

  val name : t -> string
  val access : t -> [ `Read | `Writes | `Writes_outside of string ]
  val to_mcp : t -> Mcp.tool
end = struct
  type t = { tool : Mcp.tool; access : access }

  let wrap ?limits cfg name description ?required ~access props call =
    let run args =
      (* Past the session's limits, refused before anything is done. *)
      (match limits with
      | None -> ()
      | Some l -> (
          let writes, subtasks, bytes = cost name access args in
          match Limits.charge l ~writes ~subtasks ~bytes with Ok () -> () | Error m -> raise (Refused m)));
      (* Its targets in the scope, before its body runs; each id resolved
         once for the call. *)
      Eio.Fiber.with_binding resolutions (Hashtbl.create 4) @@ fun () ->
      (match access with
      | Writes targets -> (
          (* No target is a bug in the tool, not the agent's doing: a write
             with nothing checked would be Writes_outside without its
             reason. *)
          match targets args with
          | [] -> invalid_arg (Printf.sprintf "tool %s: a write declared with no target" name)
          | l -> List.iter (check_target cfg) l)
      | Read | Writes_outside _ -> ());
      call args
    in
    {
      access;
      tool =
        {
          Mcp.name;
          description;
          input_schema = schema ?required props;
          (* Every error through Shown: a refusal (the program's words,
             which may quote a server's, over lines), and any other
             exception, whose message may echo the board (a handle, a path,
             a value). *)
          call =
            (fun args ->
              match run args with
              | r -> r
              | exception Refused m -> Mcp.error (S.block m)
              | exception (Eio.Cancel.Cancelled _ as e) -> raise e
              | exception e -> Mcp.error (S.( ^ ) (S.literal "internal error: ") (S.block (Printexc.to_string e))));
        };
    }

  let name t = t.tool.name
  let access t = match t.access with Read -> `Read | Writes _ -> `Writes | Writes_outside why -> `Writes_outside why
  let to_mcp t = t.tool
end

(* A task argument as a target: given, or else the session's task. *)
let target_arg cfg k args = [ Task (task_arg cfg args k) ]
let target_req cfg k args = [ Task (resolve cfg (str args k)) ]

let surface ?limits cfg : Tool.t list Operations.offer Operations.t =
  let tool name description ?required ~access props call = Tool.wrap ?limits cfg name description ?required ~access props call in
  let p = cfg.project in
  let context_tool =
    tool "context" ~access:(Read)
      "Everything about a task: description, acceptance criteria, enclosing tasks, prerequisites, subtasks, its log \
       (the latest entries, and the latest handoff, decision and open question whatever their age) and the artifacts. \
       Read it before working on a task. What it leaves out it says, with how to read it: before pages back through \
       the log."
      [ task_prop; ("before", prop "A cursor the log gave (\"earlier items not shown\"): the page before it") ]
      (fun args ->
        let t = task_arg cfg args "task" in
        Mcp.ok
          (render_context cfg
             (api "context"
                (C.bundle ~inline:true ?before:(str_opt args "before") cfg.client p t))))
  in
  let post_tool =
    tool "post" ~access:(Writes (target_arg cfg "task"))
      "Append an entry to a task's log. note: progress and findings. decision: a choice that constrains later work, \
       with its reasons. message: something people should see now (it notifies them) but that needs no answer. \
       handoff: before stopping without finishing, a summary readable on its own (State, Next steps, Pitfalls). To \
       ask something, use ask."
      ~required:[ "kind"; "body" ]
      [
        ("kind", prop ~enum:[ "note"; "decision"; "message"; "handoff" ] "The kind of entry");
        ("body", prop "Markdown text");
        task_prop;
      ]
      (fun args ->
        let t = task_arg cfg args "task" in
        let kind =
          match str args "kind" with
          | "note" -> Entry.Note
          | "decision" -> Entry.Decision
          | "message" -> Entry.Message
          | "handoff" -> Entry.Handoff
          | k -> refuse "kind %s: expected note, decision, message or handoff (use ask for questions)" k
        in
        ignore (api "post" (C.post cfg.client p (Entry.Task t) kind (str args "body")));
        (ok_program "Posted a %s on %s." (Entry.kind_to_string kind) (id t)))
  in
  let ask_tool =
    tool "ask" ~access:(Writes (target_arg cfg "task"))
      "Ask a question that needs an answer before you can go on (information, a choice, a confirmation). It goes to \
       your sponsor, or to the people you mention. After asking, end your turn: you will be resumed with the answer. \
       Offer choices when the answer is one of a few options."
      ~required:[ "body" ]
      [
        ("body", prop "The question, with the options you see and your recommendation");
        ("choices", strings_prop "Suggested answers (at most 10, one line each), offered as buttons");
        ("mention", strings_prop "Handles of the people to ask, instead of your sponsor");
        task_prop;
      ]
      (fun args ->
        let t = task_arg cfg args "task" in
        let mentions = strings args "mention" in
        let body =
          match mentions with [] -> str args "body" | l -> String.concat " " (List.map (fun h -> "@" ^ h) l) ^ "\n\n" ^ str args "body"
        in
        ignore (api "ask" (C.post ~choices:(strings args "choices") cfg.client p (Entry.Task t) Question body));
        cfg.on_event (Asked t);
        let v = api "task" (C.task cfg.client p t) in
        let on =
          match v.task.waiting with
          | Some w -> String.concat ", " (List.map Handle.to_string (Handle.Set.elements w.on))
          | None -> "?"
        in
        (* A done task's agent is resumed for nothing (SPEC §10.4): not
           promised. *)
        if Eff.is_terminal v.effective_status then
          ok_program
            "Asked on %s; it waits on %s. The task is %s: you may not be resumed with the reply. If you need it to go \
             on, close this question with resolve and ask on an open task."
            (id t) on (Eff.to_string v.effective_status)
        else
          ok_program
            "Asked on %s; it waits on %s. End your turn now: you will be resumed with each reply (\"replied\": still \
             open, nothing decided yet) and when it is closed (\"closed\": decided). Once you have what you need \
             from replies, close the question with resolve."
            (id t) on)
  in
  let resolve_tool =
    tool "resolve" ~access:(Writes (target_arg cfg "task"))
      "Close the open question on a task, once you have what you need: replies otherwise keep it open (a reply may \
       be a question back to you; answer it with post, kind message). The question's asker, those it waits on, and \
       the task's owner can close it. Picking one of its choices closes it already."
      ~required:[ "body" ]
      [ ("body", prop "Markdown: what was settled, in a sentence or two (posted as a decision)"); task_prop ]
      (fun args ->
        let t = task_arg cfg args "task" in
        ignore (api "resolve" (C.post ~resolve:true cfg.client p (Entry.Task t) Entry.Decision (str args "body")));
        (ok_program "Closed the question on %s." (id t)))
  in
  let create_subtask_tool =
    tool "create_subtask" ~access:(Writes (target_arg cfg "parent"))
      "Create a task under one of yours (default: your task), owned by you. Use it to structure large work; order \
       subtasks with depends_on."
      ~required:[ "title"; "description" ]
      [
        ("title", prop "One line, at most 200 characters");
        ("description", prop "Markdown: what to do");
        ("acceptance", prop "Markdown: when it is done");
        ("depends_on", strings_prop "Tasks that must be done first (ids or prefixes)");
        ("parent", prop "Parent task (id or prefix); default: your task");
      ]
      (fun args ->
        let parent = task_arg cfg args "parent" in
        let depends_on = Id.Set.of_list (List.map (resolve cfg) (strings args "depends_on")) in
        let c =
          Op.create ~title:(str args "title") ~description:(str args "description")
            ~parent ~depends_on ?acceptance:(str_opt args "acceptance") ()
        in
        match (api "create" (C.create_task cfg.client p c)).task with
        | Some v ->
            Mcp.ok (S.concat S.empty [ S.literal (Printf.sprintf "Created %s under %s: " (link cfg v.task.id) (id parent)); S.inline v.task.title ])
        | None -> Mcp.ok (S.literal "Created."))
  in
  let create_task_tool =
    tool "create_task" ~access:(Writes (fun args -> match str_opt args "parent" with Some s -> [ Task (resolve cfg s) ] | None -> [ Project_root ]))
      "Create a task, owned by you: at the project's root (no parent), or under a task (parent). With a task of \
       your own (a session's), only in its subtree: use create_subtask there."
      ~required:[ "title"; "description" ]
      [
        ("title", prop "One line, at most 200 characters");
        ("description", prop "Markdown: what to do");
        ("acceptance", prop "Markdown: when it is done");
        ("depends_on", strings_prop "Tasks that must be done first (ids or prefixes)");
        ("parent", prop "Parent task (id or prefix); none: at the project's root");
      ]
      (fun args ->
        let parent = Option.map (resolve cfg) (str_opt args "parent") in
        let depends_on = Id.Set.of_list (List.map (resolve cfg) (strings args "depends_on")) in
        let c =
          Op.create ~title:(str args "title") ~description:(str args "description")
            ?parent ~depends_on ?acceptance:(str_opt args "acceptance") ()
        in
        match (api "create" (C.create_task cfg.client p c)).task with
        | Some v ->
            Mcp.ok
              (S.concat S.empty
                 [
                   S.literal
                     (Printf.sprintf "Created %s %s: " (link cfg v.task.id)
                        (match parent with Some t -> "under " ^ id t | None -> "at the project's root"));
                   S.inline v.task.title;
                 ])
        | None -> Mcp.ok (S.literal "Created."))
  in
  let claim_tool =
    tool "claim" ~access:(Writes (target_arg cfg "task"))
      "Take a task and start it (default: your task): it becomes yours and in progress. A task with subtasks has no \
       status of its own (it follows its subtasks): it becomes yours, and you claim its subtasks to start them. \
       Refused when someone else has it in progress. On your own task in review, it withdraws it from review (its \
       verdicts dropped), to change it and submit it again with complete."
      [ task_prop ]
      (fun args ->
        let t = task_arg cfg args "task" in
        let v = api "task" (C.task cfg.client p t) in
        if v.leaf && (Task.status v.task) = Task.In_review && Handle.equal v.task.owner (api "whoami" (C.whoami cfg.client)).handle then begin
          (* Withdrawn from review (O5): to change it, then submit again. *)
          ignore (api "withdraw" (C.start cfg.client p t));
          (ok_program "%s is withdrawn from review, in progress again: change it, then call complete to submit it again."
               (link cfg t))
        end
        else if v.leaf then begin
          ignore (api "claim" (C.claim cfg.client p t ~steal:false));
          (ok_program "%s is yours, in progress." (link cfg t))
        end
        else begin
          (* Only leaves start (SPEC O5b): a parent is taken (O6). *)
          ignore (api "take" (C.assign cfg.client p t ~steal:false ()));
          (ok_program
               "%s is yours. It has subtasks, so its status follows theirs: claim a subtask to start working on it."
               (link cfg t))
        end)
  in
  let complete_tool =
    tool "complete" ~access:(Writes (target_arg cfg "task"))
      "Mark a task of yours done (default: your task), once its acceptance criteria hold. A task with unfinished \
       prerequisites needs force and a reason."
      [ task_prop; ("force", prop ~kind:"boolean" "Complete despite unfinished prerequisites"); ("reason", prop "Why, when forcing") ]
      (fun args ->
        let t = task_arg cfg args "task" in
        let force = Option.value (bool_opt args "force") ~default:false in
        (match C.task cfg.client p t with
        | Ok v when (Task.status v.task) = Task.In_review && not (Task.approved v.task) ->
            refuse
              "%s is already in review: to change it, call claim on it to withdraw it from review (its verdicts are \
               dropped), commit your changes, then call complete to submit it again"
              (id t)
        | _ -> ());
        let r = api "complete" (C.complete cfg.client p t ~force ?reason:(str_opt args "reason") ()) in
        cfg.on_event (Completed t);
        (* With reviewers, completing submits it (SPEC §3.2). *)
        match r.task with
        | Some v when (Task.status v.task) = Task.In_review ->
            (ok_program
                 "%s is submitted for review (%s): it is done once they all approve. Your work is pushed (with a pull \
                  request, where the project has one) once this turn ends. The task stays yours meanwhile; requests \
                  for changes come back to you as prompts: commit your fixes, then call complete again."
                 (link cfg t)
                 (String.concat ", " (List.map Handle.to_string (Handle.Set.elements v.task.reviewers))))
        | _ -> (ok_program "%s is done." (id t)))
  in
  let review_tool =
    tool "review" ~access:(Writes_outside "a verdict on a task one reviews, anywhere in the project (the server checks that the caller is its reviewer)")
      "Give your verdict on a task you review, once its owner submitted it (in review): approve it, or request \
       changes saying what and why. Any task of the project you are a reviewer of, not only below yours."
      ~required:[ "task"; "verdict" ]
      [
        ("task", prop "The task you review (id or prefix)");
        ("verdict", prop ~enum:[ "approve"; "request_changes" ] "Your verdict");
        ("body", prop "What you found: for changes, what to change and why (markdown)");
      ]
      (fun args ->
        (* Not confined to the subtree: reviewing others' work is the point;
           the server checks that the caller is a reviewer. *)
        let t = resolve cfg (str args "task") in
        let approve =
          match str args "verdict" with
          | "approve" -> true
          | "request_changes" -> false
          | v -> refuse "verdict: approve or request_changes, not %s" v
        in
        (* The session's round is its own task's, no other's. *)
        let round = match cfg.scope with Some s when Id.equal s t -> cfg.round | Some _ | None -> None in
        (match C.review cfg.client p t ~approve ?round ?body:(str_opt args "body") () with
        | Error (C.Api { details; _ } as e) when round <> None && List.assoc_opt "field" details = Some (`String "round") ->
            refuse "review: %s. The new round is reviewed in another session: end your turn" (Format.asprintf "%a" C.pp_error e)
        | r -> ignore (api "review" r));
        cfg.on_event (Reviewed { task = t; approve; body = Option.value (str_opt args "body") ~default:"" });
        (ok_program "%s %s." (link cfg t) (if approve then "is approved by you" else "goes back to its owner with your changes")))
  in
  let edit_tool =
    tool "edit" ~access:(Writes (target_arg cfg "task"))
      "Change fields of a task in your subtree (default: your task). Only the fields given change."
      [
        task_prop;
        ("title", prop "New title");
        ("description", prop "New description (markdown)");
        ("acceptance", prop "New acceptance criteria (markdown)");
        ("priority", prop ~enum:[ "p0"; "p1"; "p2"; "p3" ] "New priority");
        ("labels", strings_prop "Replace the labels");
        ("due", prop "Due date, YYYY-MM-DD");
        ("links", strings_prop "Replace the links, each REL:TARGET (rel: commit, pr, issue, file, url, other)");
        ("set_fields", strings_prop "Set custom fields, each KEY=VALUE");
        ("unset_fields", strings_prop "Remove custom fields, by key");
        ("watchers", strings_prop "Replace the watchers (handles notified of the task's changes)");
      ]
      (fun args ->
        let t = task_arg cfg args "task" in
        let priority =
          Option.map
            (fun s -> match Task.priority_of_string s with Ok p -> p | Error e -> refuse "%s" e)
            (str_opt args "priority")
        in
        let due =
          Option.map
            (fun s -> match Date.of_string s with Ok d -> Some d | Error e -> refuse "due: %s" e)
            (str_opt args "due")
        in
        let labels = match member "labels" args with None | Some `Null -> None | Some _ -> Some (Task.String_set.of_list (strings args "labels")) in
        let given k = match member k args with None | Some `Null -> false | Some _ -> true in
        let links =
          if not (given "links") then None
          else
            Some
              (List.map
                 (fun l ->
                   match String.index_opt l ':' with
                   | None -> refuse "links: %s is not REL:TARGET" l
                   | Some i -> (
                       let rel = String.sub l 0 i and target = String.sub l (i + 1) (String.length l - i - 1) in
                       match Task.link_rel_of_string rel with
                       | Ok rel when target <> "" -> { Task.rel; target }
                       | Ok _ -> refuse "links: %s has no target" l
                       | Error e -> refuse "links: %s" e))
                 (strings args "links"))
        in
        let set_fields =
          List.map
            (fun kv ->
              match String.index_opt kv '=' with
              | Some i when i > 0 -> (String.sub kv 0 i, String.sub kv (i + 1) (String.length kv - i - 1))
              | _ -> refuse "set_fields: %s is not KEY=VALUE" kv)
            (strings args "set_fields")
        in
        (* The agent host's own record of the task: not the agent's to
           write (84jyqfmf §2.1; the server's side: §3.1). *)
        List.iter
          (fun k ->
            if host_field k then
              refuse "%s is the agent host's field, not yours to change" k)
          (List.map fst set_fields @ strings args "unset_fields");
        let watchers =
          if not (given "watchers") then None
          else
            Some
              (Handle.Set.of_list
                 (List.map
                    (fun h -> match Handle.of_string h with Ok h -> h | Error e -> refuse "watchers: %s" e)
                    (strings args "watchers")))
        in
        let patch =
          {
            Op.title = str_opt args "title";
            description = str_opt args "description";
            acceptance = Option.map Option.some (str_opt args "acceptance");
            priority;
            labels;
            due;
            links;
            watchers;
            set_fields;
            unset_fields = strings args "unset_fields";
            (* A task's reviewers are its project admins' to set, never its
               owner's (it would approve its own work). *)
            reviewers = None;
          }
        in
        ignore (api "edit" (C.edit_task cfg.client p t patch));
        (ok_program "Edited %s." (id t)))
  in
  let add_dependency_tool =
    tool "add_dependency" ~access:(Writes (target_req cfg "dependent"))
      "Make a task in your subtree wait for another task (anywhere in the project) to be done."
      ~required:[ "dependent"; "prerequisite" ]
      [ ("dependent", prop "The task that waits (id or prefix)"); ("prerequisite", prop "The task to finish first (id or prefix)") ]
      (fun args ->
        let dependent = resolve cfg (str args "dependent") and prereq = resolve cfg (str args "prerequisite") in
        ignore (api "add dependency" (C.dep_add cfg.client p ~dependent ~prereq));
        (ok_program "%s now waits for %s." (id dependent) (id prereq)))
  in
  let remove_dependency_tool =
    tool "remove_dependency" ~access:(Writes (target_req cfg "dependent"))
      "Stop a task in your subtree from waiting for another task: the reverse of add_dependency."
      ~required:[ "dependent"; "prerequisite" ]
      [ ("dependent", prop "The task that waits (id or prefix)"); ("prerequisite", prop "The task it waits for (id or prefix)") ]
      (fun args ->
        let dependent = resolve cfg (str args "dependent") and prereq = resolve cfg (str args "prerequisite") in
        ignore (api "remove dependency" (C.dep_rm cfg.client p ~dependent ~prereq));
        (ok_program "%s no longer waits for %s." (id dependent) (id prereq)))
  in
  let put_artifact_tool =
    tool "put_artifact" ~access:(Writes (target_arg cfg "task"))
      "Attach a text file to a task in your subtree (default: your task), or replace it: a report, a design note, a \
       diagram source. People see it on the task page. Code belongs in your git worktree instead."
      ~required:[ "path"; "content" ]
      [
        ("path", prop "File name, may contain directories (e.g. notes/design.md)");
        ("content", prop "The whole text of the file (at most 1 MiB)");
        task_prop;
      ]
      (fun args ->
        let t = task_arg cfg args "task" in
        let path = str args "path" and content = match artifact_content args with Some s -> s | None -> refuse "argument content is required" in
        if String.length content > max_artifact then refuse "content: at most %d bytes" max_artifact;
        ignore (api "put_artifact" (C.put_artifact cfg.client p (Entry.Task t) path content));
        Mcp.ok
          (S.concat S.empty
             [ S.literal "Attached "; S.inline path; S.literal (Printf.sprintf " to %s (%d bytes)." (id t) (String.length content)) ]))
  in
  let get_artifact_tool =
    tool "get_artifact" ~access:(Read)
      "Read a file attached to a task (default: your task), anywhere in the project. Invisible and control characters \
       (other than newlines and tabs) are shown as ⟨U+XXXX⟩: they are not in the stored file, which is unchanged."
      ~required:[ "path" ]
      [ ("path", prop "File name, as list_artifacts gives it"); task_prop ]
      (fun args ->
        let t = task_arg cfg args "task" in
        let content = api "get_artifact" (C.artifact cfg.client p (Entry.Task t) (str args "path")) in
        (* The file alone: escaped (no frame, nothing around it to forge),
           so that it can be used as it is. *)
        if String.is_valid_utf_8 content then Mcp.ok (S.block content)
        else
          Mcp.error
            (S.concat S.empty [ S.inline (str args "path"); S.literal (Printf.sprintf " is a binary file (%d bytes): not shown" (String.length content)) ]))
  in
  let list_artifacts_tool =
    tool "list_artifacts" ~access:(Read)
      "List the files attached to a task (default: your task)."
      [ task_prop ]
      (fun args ->
        let t = task_arg cfg args "task" in
        match api "list_artifacts" (C.artifacts cfg.client p (Entry.Task t)) with
        | [] -> (ok_program "No files attached to %s." (id t))
        | l -> Mcp.ok (S.concat (S.literal "\n") (List.map S.inline l)))
  in
  let list_tool =
    tool "list" ~access:(Read)
      "List tasks, sorted by priority: by default those below your task. One line each: id, status, title, owner."
      [
        ("under", prop "Only tasks below this one (id or prefix); default: your task, or the whole project");
        (* Every effective status, from the type's own list (6wfv0g6f:
           in_review was missing), as the CLI's --status. *)
        ("status", prop ~enum:(List.map Eff.to_string Eff.all) "Effective status");
      ]
      (fun args ->
        let under = match str_opt args "under" with Some s -> Some (resolve cfg s) | None -> cfg.scope in
        let l = api "list" (C.tasks cfg.client p { C.no_filter with under; status = str_opt args "status" }) in
        Mcp.ok (match l with [] -> S.literal "No tasks." | l -> S.concat (S.literal "\n") (List.map (fun v -> task_line cfg (V1.Bundle.line_of_view v)) l)))
  in
  let release_tool =
    tool "release" ~access:(Writes (target_arg cfg "task"))
      "Give back a task you took and cannot finish (default: your task): it becomes todo again, for someone else. Post \
       a handoff first, saying what you found."
      [ task_prop ]
      (fun args ->
        let t = task_arg cfg args "task" in
        ignore (api "release" (C.release cfg.client p t));
        (ok_program "%s is given back (todo)." (link cfg t)))
  in
  let cancel_tool =
    tool "cancel" ~access:(Writes (target_req cfg "task"))
      "Cancel a task below yours that turned out unnecessary (e.g. a subtask you created), with the reason. Not your \
       own task: release it, or complete it, instead."
      ~required:[ "task"; "reason" ]
      [ ("task", prop "The task to cancel (id or prefix)"); ("reason", prop "Why it is not needed") ]
      (fun args ->
        let t = resolve cfg (str args "task") in
        if Option.fold ~none:false ~some:(Id.equal t) cfg.scope then
          refuse "%s is your own task: release it, or complete it, instead" (id t);
        ignore (api "cancel" (C.cancel cfg.client p t ~reason:(str args "reason")));
        (ok_program "%s is cancelled." (link cfg t)))
  in
  let move_tool =
    tool "move" ~access:(Writes (fun args -> target_req cfg "task" args @ target_req cfg "parent" args))
      "Move a task below yours, with its subtasks, under another task of your subtree."
      ~required:[ "task"; "parent" ]
      [ ("task", prop "The task to move (id or prefix)"); ("parent", prop "Its new parent (id or prefix)") ]
      (fun args ->
        let t = resolve cfg (str args "task") and parent = resolve cfg (str args "parent") in
        if Option.fold ~none:false ~some:(Id.equal t) cfg.scope then refuse "%s is your own task: it stays where it is" (id t);
        ignore (api "move" (C.move cfg.client p t (Some parent)));
        (ok_program "%s is now under %s." (link cfg t) (link cfg parent)))
  in
  let remove_artifact_tool =
    tool "remove_artifact" ~access:(Writes (target_arg cfg "task"))
      "Remove a file attached to a task in your subtree (default: your task)."
      ~required:[ "path" ]
      [ ("path", prop "File name, as list_artifacts gives it"); task_prop ]
      (fun args ->
        let t = task_arg cfg args "task" in
        ignore (api "remove_artifact" (C.remove_artifact cfg.client p (Entry.Task t) (str args "path")));
        Mcp.ok (S.concat S.empty [ S.literal "Removed "; S.inline (str args "path"); S.literal (Printf.sprintf " from %s." (id t)) ]))
  in
  let project_log_tool =
    tool "project_log" ~access:(Read)
      "Read the project's own log (entries about the whole project, not one task): the latest first."
      [ ("limit", prop ~kind:"integer" "How many entries (default 20, at most 100)") ]
      (fun args ->
        let limit = match member "limit" args with Some (`Int n) -> max 1 (min 100 n) | _ -> 20 in
        let l = api "project log" (C.entries cfg.client p Entry.Project) in
        let l = List.filteri (fun i _ -> i < limit) (List.rev l) in
        Mcp.ok
          (match l with
          | [] -> S.literal "The project's log is empty."
          | l ->
              S.concat (S.literal "\n\n")
                (List.map
                   (fun (e : Entry.t) ->
                     S.concat S.empty
                       [
                         S.literal
                           (Printf.sprintf "--- %s %s (%s)\n" (Timestamp.to_string e.at) (Entry.author_shown e)
                              (Entry.kind_to_string e.kind));
                         S.framed e.body;
                       ])
                   l)))
  in
  let post_to_project_tool =
    tool "post_to_project" ~access:(Writes_outside "the project's own log, for what concerns the whole project")
      "Append an entry to the project's own log, for what concerns the whole project rather than one task (e.g. \
       announcing an edit to a file others work on). note, decision or message (which notifies the project's members)."
      ~required:[ "kind"; "body" ]
      [ ("kind", prop ~enum:[ "note"; "decision"; "message" ] "The kind of entry"); ("body", prop "Markdown text") ]
      (fun args ->
        let kind =
          match str args "kind" with
          | "note" -> Entry.Note
          | "decision" -> Entry.Decision
          | "message" -> Entry.Message
          | k -> refuse "kind: %s is not note, decision or message" k
        in
        ignore (api "post" (C.post cfg.client p Entry.Project kind (str args "body")));
        Mcp.ok (S.literal "Posted on the project's log."))
  in
  let human why = Operations.Withheld ("a human operation: " ^ why) in
  let one t = Operations.Offered [ t ] in
  {
    Operations.task_create = Offered [ create_subtask_tool; create_task_tool ];
    task_edit = one edit_tool;
    task_links = Via "task_edit";
    task_fields = Via "task_edit";
    task_watchers = Via "task_edit";
    task_move = one move_tool;
    dep_add = one add_dependency_tool;
    dep_rm = one remove_dependency_tool;
    task_start = Via "task_claim";
    task_claim = one claim_tool;
    task_release = one release_tool;
    task_take = Via "task_claim";
    task_assign = human "giving work to someone else is the sponsor's call (an agent hands off with release)";
    task_complete = one complete_tool;
    task_review = one review_tool;
    task_reopen = human "reopening done work is a review decision";
    task_cancel = one cancel_tool;
    task_delete = human "deleting erases history; agents cancel instead";
    task_give_up = human "giving the host's work up is a person's decision about it";
    task_lift = human "lifting a refusal of the host's work is a person's decision";
    task_read = one context_tool;
    task_list = one list_tool;
    post = one post_tool;
    ask = one ask_tool;
    resolve = one resolve_tool;
    project_log_read = one project_log_tool;
    project_log_post = one post_to_project_tool;
    artifact_put = one put_artifact_tool;
    artifact_get = one get_artifact_tool;
    artifact_list = one list_artifacts_tool;
    artifact_rm = one remove_artifact_tool;
    project_create = human "projects are set up by people";
    project_read = Withheld "a session works in the one project its host chose";
    project_settings = human "a project's settings belong to its admins";
    members_read = human "membership is administration";
    member_set = human "membership is administration";
    member_rm = human "membership is administration";
    principals_read = human "the registry is administration";
    principal_add = human "the registry is administration";
    principal_edit = human "the registry is administration";
    principal_disable = human "the registry is administration";
    tokens_read = human "credentials never go through an agent";
    token_create = human "credentials never go through an agent";
    token_revoke = human "credentials never go through an agent";
    password_set = human "credentials never go through an agent";
    profiles_read = human "profiles configure agents; agents don't configure themselves";
    profile_set = human "profiles configure agents; agents don't configure themselves";
    profile_rm = human "profiles configure agents; agents don't configure themselves";
    whoami = Withheld "the session knows its principal: the host tells the agent who it is";
    inbox_read = Withheld "the host delivers the agent's notifications as prompts";
    inbox_ack = Withheld "the host acknowledges what it delivered";
    waiting_read = Via "task_read";
    ready_read = Withheld "the host decides what the agent works on";
    presence_read = Withheld "the host's own business";
  }

(** The tools, in the order of the operations; for a review or an answer
    session, the reads and that visit's writes only ({!visit_writes}). *)
let tools ?(mode : mode = `Own) ?limits cfg =
  List.filter_map
    (fun (t : Tool.t) ->
      let name = Tool.name t in
      match mode with
      | `Own -> Some (Tool.to_mcp t)
      | (`Review | `Answer) as m ->
          if Tool.access t = `Read || List.mem name (visit_writes m) then Some (Tool.to_mcp t) else None)
    (List.concat (Operations.offered (surface ?limits cfg)))

(** What the client tells its model about these tools (MCP server
    instructions): above all, that a task mentioned to a person is a link
    to its page, which nobody can click as a bare id. *)
let instructions cfg =
  let example = Id.of_string_exn "abcd1234" in
  Printf.sprintf
    "These tools act on the coalesce project %s, a task tracker shared by people and agents. Every task has a page in \
     the web UI: %s, with the task's id. When you mention a task to a person anywhere but on the board (in your \
     replies, in a terminal), write it as a markdown link to that page, e.g. %s, with its title when that helps: a \
     bare id cannot be clicked. In posts on the board, a bare id is enough, since the web UI links ids itself. Tool \
     results give each task as such a link.\n\n\
     When a decision or an answer is someone else's to give, ask it with the ask tool, on the task it concerns, rather \
     than only in your conversation: a question asked elsewhere is easily lost, while the board notifies them and \
     shows who is waiting on whom. A task holds one open question at a time, and asking again replaces it: put several \
     decisions in one question, numbered, with the options you see and your recommendation."
    cfg.project
    (C.task_url cfg.client cfg.project example |> fun u -> String.sub u 0 (String.length u - 8) ^ "<id>")
    (link cfg example)

(* [limits]: what the session may write (Limits); the host gives one per
   session, as does the standalone server ('coalesce mcp'). *)
let server ?(name = "coalesce") ?mode ?max_in_flight ?limits cfg =
  Mcp.make ~instructions:(instructions cfg) ?max_in_flight ~name ~version:"1" (tools ?mode ?limits cfg)

module For_tests = struct
  let writes_nothing cfg =
    Tool.to_mcp (Tool.wrap cfg "writes_nothing" "A broken tool." ~access:(Writes (fun _ -> [])) [] (fun _ -> Mcp.ok (S.literal "ran")))
end
