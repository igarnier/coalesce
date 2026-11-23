(* Server state and API v1 request handling (SPEC §9.2). [handle] is a pure
   request -> response function over this state (plus git and file IO), so
   it can be tested without sockets; Http_server adapts it to cohttp-eio. *)

open Coalesce_core
open Coalesce_format
open Coalesce_store
open Coalesce_api
open V1

let server_version = "0.1.0"

type response = { status : int; headers : (string * string) list; body : string }

type t = {
  dd : Datadir.t;
  registry : Registry.t;
  notifier : Notifier.t;
  live : Live_hub.t;  (** events for the SSE streams (Live_endpoint) *)
  sessions : Sessions.t;  (** web sessions (§1.2) *)
  login_limiter : Sessions.Limiter.t;
  secure_cookies : bool;  (** always mark the session cookie [Secure] *)
  stores : (string, Store.t) Hashtbl.t;
  init_store : git_dir:string -> Project_file.t -> actor:Handle.t -> Store.t;
  open_store : git_dir:string -> branch:string -> Store.t;
  timeout : float -> (unit -> unit) -> unit;
      (** [timeout secs f] runs [f], cancelling it after [secs] seconds *)
  idempotency : response Idempotency.t;  (** responses to writes by key (§9.2) *)
  leases : Lease.t;  (** agent hosts' leases on their principals (§9.2) *)
}

type request = {
  meth : Http.Method.t;
  path : string list;  (** decoded segments *)
  query : (string * string) list;
  header : string -> string option;
  body : string;
}


exception Fail of Api_error.t

let fail e = raise (Fail e)

(* ---------- Events and cursors ---------- *)

(** Turn revisions into notifications for project members, then advance the
    project's cursor (§9.3: notifications first, cursor second). Each
    revision and its notifications are also published to the live streams. *)
let sponsor t h =
  match Handle.Map.find_opt h t.registry.Registry.principals with
  | Some { V1.Principal.kind = Agent; sponsor; _ } -> sponsor
  | _ -> None

(* Who may answer a question in project [pid]: a principal whose role
   there is member or admin (§1.3), as the registry says now; not a
   viewer, a disabled principal, or a handle that is nobody. *)
let can_answer t pid h =
  match List.find_opt (fun (p : Registry.project) -> p.id = pid) t.registry.Registry.projects with
  | Some p -> (
      (* Server admins too: they act as admins of every project. *)
      match Handle.Map.find_opt h t.registry.Registry.principals with
      | Some ({ disabled = false; _ } as principal) -> (
          match Registry.role t.registry principal p with
          | Some role -> V1.Role.at_least role ~required:V1.Role.Member
          | None -> false)
      | _ -> false)
  | None -> false

(* Whom an agent's questions go to by default in project [pid] (SPEC
   §5.1): its sponsor, while the sponsor can answer there; otherwise the
   project's admins. *)
let answerers t pid h =
  match sponsor t h with
  | None -> Handle.Set.empty
  | Some s when can_answer t pid s -> Handle.Set.singleton s
  | Some _ -> (
      match List.find_opt (fun (p : Registry.project) -> p.id = pid) t.registry.Registry.projects with
      | None -> Handle.Set.empty
      | Some p ->
          Handle.Map.fold
            (fun x role acc -> if role = V1.Role.Admin && can_answer t pid x then Handle.Set.add x acc else acc)
            p.members Handle.Set.empty)

(* Retire the task_ready notifications that the current state of the
   project contradicts (§6.3), from its members' inboxes. *)
let retire_stale t (project : Registry.project) =
  match Hashtbl.find_opt t.stores project.id with
  | None -> ()
  | Some store ->
      let st = (Store.snapshot store).state in
      let ready id = State.mem st id && State.readiness st id = Some State.Readiness.Ready in
      let removed =
        Handle.Map.fold
          (fun h _ n ->
            if Registry.is_member t.registry project h then n + Notifier.retire_stale t.notifier ~project:project.id ~ready h
            else n)
          t.registry.principals 0
      in
      if removed > 0 then Eio.Condition.broadcast t.notifier.changed

let process t (project : Registry.project) (revs : Store.revision list) =
  List.iter
    (fun (r : Store.revision) ->
      let at = Store.now () in
      let pairs =
        List.concat
          (List.mapi
             (fun index (e : Event.t) ->
               let n = Notification.of_event ~project:project.id ~revision:r.commit ~at ~index e in
               Handle.Set.elements e.recipients
               |> List.filter (Registry.is_member t.registry project)
               |> List.map (fun h -> (h, n)))
             r.events)
      in
      Notifier.deliver t.notifier pairs;
      Live_hub.publish t.live (Live_hub.revision_event ~project:project.id r);
      List.iter (fun (h, n) -> Live_hub.publish t.live (Live_hub.Notification (h, n))) pairs;
      Datadir.atomic_write (Datadir.cursor_file t.dd project.id) (r.commit ^ "\n"))
    revs;
  if revs <> [] then retire_stale t project

(** On startup: open the store and deliver the notifications of revisions
    made while the server was down. *)
let catch_up t (project : Registry.project) =
  let store = t.open_store ~git_dir:(Datadir.store_dir t.dd project.id) ~branch:project.branch in
  Store.set_sponsor store (sponsor t);
  Store.set_answerers store (answerers t project.id);
  Store.set_can_answer store (can_answer t project.id);
  Hashtbl.replace t.stores project.id store;
  let head = (Store.snapshot store).commit in
  match Datadir.read_file (Datadir.cursor_file t.dd project.id) with
  | Some c when String.trim c <> head -> process t project (Store.events_since store ~from:(String.trim c))
  | Some _ -> retire_stale t project
  | None -> Datadir.atomic_write (Datadir.cursor_file t.dd project.id) (head ^ "\n")

let sync_project t (project : Registry.project) =
  match Hashtbl.find_opt t.stores project.id with
  | Some store -> process t project (Store.sync store)
  | None -> ()

let sync_all t = List.iter (sync_project t) t.registry.projects

let create ?session_ttl ?(secure_cookies = false) ~dd ~registry ~init_store ~open_store ~timeout () =
  let t =
    {
      dd;
      registry;
      notifier = Notifier.v dd;
      live = Live_hub.v ();
      sessions = Sessions.load ?ttl:session_ttl dd;
      login_limiter = Sessions.Limiter.v ();
      secure_cookies;
      stores = Hashtbl.create 8;
      init_store;
      open_store;
      timeout;
      idempotency = Idempotency.v ();
      leases = Lease.v ();
    }
  in
  List.iter (catch_up t) registry.projects;
  t

(* ---------- Responses ---------- *)

let json ?(status = 200) ?(headers = []) j =
  { status; headers = ("content-type", "application/json") :: headers; body = J.to_string j ^ "\n" }

let error_response (e : Api_error.t) =
  let headers =
    match (e.code, List.assoc_opt "retry_after" e.details) with
    | "rate_limited", Some (`Int n) -> [ ("retry-after", string_of_int n) ]
    | _ -> []
  in
  json ~status:e.status ~headers (Api_error.to_json e)

let store_error (e : Store.error) =
  let conflict reason ?(details = []) msg =
    Api_error.make ~details:(("reason", J.string reason) :: details) 409 "conflict" msg
  in
  let msg = Format.asprintf "%a" Store.pp_error e in
  match e with
  | Op_error (Op.Not_found _) -> Api_error.not_found msg
  | Op_error (Op.Already_exists _) -> conflict "already_exists" msg
  | Op_error (Op.Not_member _) -> Api_error.bad_request msg
  | Op_error (Op.Not_owner { owner; _ }) -> conflict "not_owner" ~details:[ ("owner", J.handle owner) ] msg
  | Op_error (Op.Steal_required { owner; _ }) ->
      conflict "steal_required" ~details:[ ("owner", J.handle owner) ] msg
  | Op_error (Op.Not_ready { unsatisfied; _ }) ->
      conflict "not_ready"
        ~details:
          [
            ( "unsatisfied",
              J.list
                (fun (p, s) -> J.obj J.[ "id" @: id p; "state" @: string (State.Prereq.to_string s) ])
                unsatisfied );
          ]
        msg
  | Op_error (Op.Precondition _) -> conflict "precondition" msg
  | Op_error (Op.Invariant vs) ->
      Api_error.make 422 "invariant_violation" msg
        ~details:
          [
            ( "violations",
              J.list
                (fun v ->
                  J.obj
                    J.
                      [
                        "invariant" @: string (Validate.invariant v);
                        "code" @: string (Validate.code v);
                        "message" @: string (Format.asprintf "%a" Validate.pp_violation v);
                      ])
                vs );
          ]
  | Read_only ps -> Api_error.make 423 "read_only" msg ~details:[ ("problems", J.list J.string ps) ]
  | Precondition_failed { actual; _ } ->
      Api_error.make 412 "precondition_failed" msg
        ~details:(match actual with Some a -> [ ("etag", J.string a) ] | None -> [])
  | Bad_request m -> Api_error.bad_request m
  | Question_open by -> conflict "question_open" ~details:[ ("asker", J.handle by) ] msg
  | Holds_tasks (h, ids) ->
      conflict "holds_tasks" ~details:[ ("principal", J.handle h); ("tasks", J.list J.id ids) ] msg
  | Busy -> Api_error.make 503 "busy" msg

(* ---------- Request decoding ---------- *)

let body_json (req : request) = match J.decode Fun.id (if req.body = "" then "{}" else req.body) with
  | Ok j -> j
  | Error e -> fail (Api_error.bad_request e)

let decode_body (req : request) f =
  match J.decode_json f (body_json req) with Ok x -> x | Error e -> fail (Api_error.bad_request e)

let query (req : request) k = List.assoc_opt k req.query

let parse_id s = match Id.of_string s with Ok id -> id | Error e -> fail (Api_error.bad_request e)
let parse_handle s = match Handle.of_string s with Ok h -> h | Error e -> fail (Api_error.bad_request e)

(* ---------- Authentication and authorization ---------- *)

(* A request authenticates with an API token (Authorization: Bearer) or,
   failing that, with a web session cookie (§9.2, "Web sessions"). A
   cookie-authenticated request that is not GET or HEAD must also carry the
   session's CSRF token in X-CSRF-Token. *)

type credential = Token | Session of string  (** the session id *)

let csrf_header = "x-csrf-token"

let session_cookie (req : request) =
  match req.header "cookie" with
  | None -> None
  | Some v ->
      List.find_map
        (fun kv ->
          match String.index_opt kv '=' with
          | Some i when String.trim (String.sub kv 0 i) = Sessions.cookie_name ->
              Some (String.trim (String.sub kv (i + 1) (String.length kv - i - 1)))
          | _ -> None)
        (String.split_on_char ';' v)

let active_principal t h =
  match Handle.Map.find_opt h t.registry.principals with
  | Some (p : Principal.t) when not p.disabled -> Some p
  | _ -> None

(* The live session [id] and its principal, if still enabled. *)
let find_session t id =
  match Sessions.find t.sessions id with
  | Some s -> Option.map (fun p -> (s, p)) (active_principal t s.principal)
  | None -> None

let equal_constant_time a b =
  String.length a = String.length b
  &&
  let d = ref 0 in
  String.iteri (fun i c -> d := !d lor (Char.code c lxor Char.code b.[i])) a;
  !d = 0

let check_csrf (req : request) id =
  match req.meth with
  | `GET | `HEAD -> ()
  | _ -> (
      match req.header csrf_header with
      | Some tok when equal_constant_time (String.trim tok) (Sessions.csrf_token id) -> ()
      | _ ->
          fail
            (Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "csrf") ]
               "missing or wrong X-CSRF-Token header (required with a session cookie)"))

let authenticate_with t req =
  match (req.header "authorization", session_cookie req) with
  | Some v, _ when String.starts_with ~prefix:"Bearer " v -> (
      let secret = String.trim (String.sub v 7 (String.length v - 7)) in
      match Registry.authenticate t.registry ~now:(Store.now ()) secret with
      | Some p -> (p, Token)
      | None -> fail (Api_error.unauthenticated "invalid or expired token"))
  | _, Some id -> (
      match find_session t id with
      | Some (_, p) ->
          check_csrf req id;
          (p, Session id)
      | None -> fail (Api_error.unauthenticated "invalid or expired session"))
  | _ -> fail (Api_error.unauthenticated "missing bearer token or session cookie")

let authenticate t req = fst (authenticate_with t req)

(* [h] may no longer work on project [p] (SPEC §1.3: removed, made a
   viewer, disabled): its open tasks to [reassign_to] (else Holds_tasks),
   no longer a watcher or reviewer, its questions back to their askers
   (Store.leave); out of the project's reviewers; that project's
   notifications dropped from its inbox. *)
(* The open tasks [h] owns in a store's current state. *)
let open_owned store h =
  let st = (Store.snapshot store).state in
  List.filter_map
    (fun ((id : Id.t), (x : Task.t)) -> if Handle.equal x.owner h && not (Eff.is_terminal (State.eff st id)) then Some id else None)
    (Id.Map.bindings (State.tasks st))

(* Whether [h] can leave [p] now, and with [reassign_to] taking its open
   tasks: the checks [leaving] makes, made first (so that disabling, over
   several projects, never stops half-way: 84jyqfmf §1.7). *)
let can_leave t (p : Registry.project) store ?reassign_to h =
  (match Store.problems (Store.snapshot store) with
  | [] -> ()
  | ps -> fail (Api_error.make 423 "read_only" ~details:[ ("project", J.string p.id); ("problems", J.list J.string ps) ] ("project " ^ p.id ^ " is read-only")));
  match (open_owned store h, reassign_to) with
  | [], _ -> ()
  | ids, None -> fail (store_error (Store.Holds_tasks (h, ids)))
  | _, Some k ->
      if Handle.equal k h || not (Registry.is_member t.registry p k) then
        fail
          (Api_error.bad_request ~field:"reassign_to"
             (Printf.sprintf "%s cannot take %s's tasks in %s: not a member there, other than the one leaving"
                (Handle.to_string k) (Handle.to_string h) p.id))

let leaving t (caller : Principal.t) (p : Registry.project) store ?reassign_to ?(keep_tasks = false) h =
  if not keep_tasks then can_leave t p store ?reassign_to h;
  let ctx = { Op.actor = caller.handle; now = Store.now (); is_member = Registry.is_member t.registry p } in
  (match Store.leave store ~ctx ?reassign_to ~keep_tasks h with
  | Error e -> fail (store_error e)
  | Ok (pending, own) -> process t p (pending @ Option.to_list own));
  (match
     Store.set_project store ~actor:caller.handle (fun (pf : Project_file.t) ->
         if List.exists (Handle.equal h) pf.reviewers then
           Ok { pf with reviewers = List.filter (fun x -> not (Handle.equal x h)) pf.reviewers }
         else Ok pf)
   with
  | Ok (pending, own) -> process t p (pending @ Option.to_list own)
  | Error _ -> ());
  Notifier.forget_project t.notifier ~project:p.id h

(* A project keeps an admin (SPEC §1.3): [h] losing that role must not
   leave none. *)
let keeps_an_admin t (p : Registry.project) h =
  Handle.Map.exists
    (fun x role ->
      (not (Handle.equal x h))
      && role = Role.Admin
      && match Handle.Map.find_opt x t.registry.principals with Some pr -> not pr.Principal.disabled | None -> false)
    p.members

let project_for t (caller : Principal.t) pid ~required =
  match Registry.find_project t.registry pid with
  | None -> fail (Api_error.not_found ("no such project " ^ pid))
  | Some p -> (
      match Registry.role t.registry caller p with
      | None -> fail (Api_error.not_found ("no such project " ^ pid))
      | Some role when not (Role.at_least role ~required) -> fail (Api_error.forbidden (Role.to_string required))
      | Some role ->
          let store = Hashtbl.find t.stores pid in
          (* Reads and writes see pushed commits (§9.2). *)
          process t p (Store.sync store);
          (p, role, store))

let require_server_admin (caller : Principal.t) =
  if not caller.server_admin then fail (Api_error.forbidden "server admin")

let require_self_or_admin (caller : Principal.t) h =
  if not (caller.server_admin || Handle.equal caller.handle h) then fail (Api_error.forbidden "server admin")

(* ---------- Views ---------- *)

let view (snap : Store.snapshot) id =
  Task_view.of_state snap.state ~etag:(Option.value (Id.Map.find_opt id snap.etags) ~default:"") id

let task_or_404 (snap : Store.snapshot) id =
  if State.mem snap.state id then id else fail (Api_error.not_found ("no such task " ^ Id.to_string id))

let task_response snap id =
  let v = view snap id in
  json ~headers:[ ("etag", "\"" ^ v.etag ^ "\"") ] (Task_view.to_json v)

let write_response t project store subject result =
  match result with
  | Error e -> error_response (store_error e)
  | Ok (pending, own) ->
      process t project (pending @ Option.to_list own);
      let snap = Store.snapshot store in
      json
        (Write_result.to_json
           {
             revision = Option.map (fun (r : Store.revision) -> r.commit) own;
             task = (if State.mem snap.state subject then Some (view snap subject) else None);
           })

let revision_response t project result =
  match result with
  | Error e -> error_response (store_error e)
  | Ok (pending, own) ->
      process t project (pending @ Option.to_list own);
      json (J.obj J.[ "revision" @: (match own with Some (r : Store.revision) -> string r.commit | None -> `Null) ])

let if_match (req : request) =
  Option.map
    (fun s ->
      let s = String.trim s in
      if String.length s >= 2 && s.[0] = '"' && s.[String.length s - 1] = '"' then String.sub s 1 (String.length s - 2)
      else s)
    (req.header "if-match")

let priority_rank (p : Task.priority) = match p with P0 -> 0 | P1 -> 1 | P2 -> 2 | P3 -> 3

let list_tasks (req : request) (snap : Store.snapshot) =
  let st = snap.state in
  let under = Option.map (fun s -> Id.Set.of_list (State.descendants st (parse_id s))) (query req "under") in
  let owner = Option.map parse_handle (query req "owner") in
  let waiting_on = Option.map parse_handle (query req "waiting_on") in
  let keep id =
    let t = State.get st id in
    (match under with Some s -> Id.Set.mem id s | None -> true)
    && (match owner with Some h -> Handle.equal t.owner h | None -> true)
    && (match query req "status" with Some s -> Eff.to_string (State.eff st id) = s | None -> true)
    && (match query req "label" with Some l -> Task.String_set.mem l t.labels | None -> true)
    && (match query req "readiness" with
       | Some r -> Option.map State.Readiness.to_string (State.readiness st id) = Some r
       | None -> true)
    && (match waiting_on with
       | Some h -> (
           (* Open questions only: a closed task waits on nobody. *)
           (not (Eff.is_terminal (State.eff st id)))
           && ((match t.waiting with Some w -> Handle.Set.mem h (Task.waiting_for w) | None -> false)
              (* A review owed (SPEC §3.2). *)
              || Handle.Set.mem h (Task.awaiting_review t)))
       | None -> true)
    && (match query req "leaf" with Some b -> string_of_bool (State.is_leaf st id) = b | None -> true)
    && match query req "prefix" with Some p -> Id.has_prefix ~prefix:p id | None -> true
  in
  Id.Map.fold (fun id _ acc -> if keep id then id :: acc else acc) (State.tasks st) []
  |> List.map (fun id -> (State.get st id, id))
  |> List.sort (fun ((a : Task.t), _) ((b : Task.t), _) ->
         compare (priority_rank a.priority, a.id) (priority_rank b.priority, b.id))
  |> List.map (fun (_, id) -> Task_view.to_json (view snap id))

let timeline store id =
  let entries = List.map (fun e -> Timeline.Entry e) (Store.entries store (Entry.Task id)) in
  let revisions =
    List.filter_map
      (fun (l : Git.log_entry) ->
        match Timestamp.of_string l.date with
        | Ok at ->
            Some (Timeline.Revision { revision = l.commit; at; actor = l.author; op = l.op; summary = l.subject })
        | Error _ -> None)
      (List.rev (Store.task_history store id))
  in
  (* Stable merge by time: revisions before entries at equal times. *)
  List.stable_sort (fun a b -> Timestamp.compare (Timeline.at a) (Timeline.at b)) (revisions @ entries)

let max_inline = 64 * 1024

let context (req : request) store id =
  let snap = Store.snapshot store in
  let st = snap.state in
  let views ids = List.map (view snap) ids in
  let inline = query req "inline" = Some "true" in
  let target = Entry.Task id in
  {
    Context.task = view snap id;
    ancestors = views (List.rev (State.ancestors st id));
    prerequisites = views (List.filter (State.mem st) (List.map fst (State.prereqs st id)));
    dependents = views (Id.Set.elements (State.dependents st id));
    children = views (Id.Set.elements (State.children st id));
    timeline = timeline store id;
    artifacts =
      List.map
        (fun path ->
          let content =
            if not inline then None
            else
              match Store.artifact store target path with
              | Some c when String.length c <= max_inline && Text.is_valid_utf8 c -> Some c
              | _ -> None
          in
          (path, content))
        (Store.artifacts store target);
  }

(* ---------- Handlers ---------- *)

let ok_empty () = json (`Assoc [])

let task_action t (req : request) caller project store id action =
  let ctx = { Op.actor = caller.Principal.handle; now = Store.now (); is_member = Registry.is_member t.registry project } in
  let bool k j = J.default k J.get_bool false j in
  let op =
    match (action, req.meth) with
    | "move", `POST -> Op.Move { task = id; parent = J.opt_field "parent" J.get_id (body_json req) }
    | "start", `POST -> Op.Start id
    | "release", `POST -> Op.Release id
    | "assign", `POST ->
        let j = body_json req in
        Op.Assign
          { task = id; owner = J.default "owner" J.get_handle caller.handle j; steal = bool "steal" j }
    | "claim", `POST -> Op.Claim { task = id; steal = bool "steal" (body_json req) }
    | "complete", `POST ->
        let j = body_json req in
        Op.Complete { task = id; force = bool "force" j; reason = J.opt_field "reason" J.get_string j }
    | "reopen", `POST -> Op.Reopen { task = id; reason = J.default "reason" J.get_string "" (body_json req) }
    | "cancel", `POST -> Op.Cancel { task = id; reason = J.default "reason" J.get_string "" (body_json req) }
    | "review", `POST ->
        let j = body_json req in
        let approve =
          match J.req "verdict" J.get_string j with
          | "approve" -> true
          | "request_changes" -> false
          | v -> fail (Api_error.bad_request ~field:"verdict" ("approve or request_changes, not " ^ v))
        in
        Op.Review { task = id; approve }
    | _ -> fail (Api_error.not_found "no such endpoint")
  in
  let result = Store.apply store ~ctx ?if_match:(if_match req) op in
  let response = write_response t project store id result in
  (* A verdict comes with a message saying it (and why), which tells the
     owner and the task's followers. *)
  (match (op, result) with
  | Op.Review { approve; _ }, Ok _ -> (
      let body = String.trim (J.default "body" J.get_string "" (body_json req)) in
      let head = if approve then "**Approved.**" else "**Changes requested.**" in
      match
        Store.post store ~actor:ctx.actor ~now:(Store.now ()) (Entry.Task id) Entry.Message
          (if body = "" then head else head ^ "\n\n" ^ body)
      with
      | Ok (pending, own) -> process t project (pending @ Option.to_list own)
      | Error _ -> ())
  | _ -> ());
  response

let log_target store pid seg =
  match seg with
  | [ "project" ] -> Entry.Project
  | [ "tasks"; id ] ->
      let id = parse_id id in
      ignore (task_or_404 (Store.snapshot store) id);
      Entry.Task id
  | _ -> fail (Api_error.not_found ("no such endpoint in project " ^ pid))

(* Routes under .../project/... and .../tasks/{id}/{entries,artifacts}/... *)
let split_log_route = function
  | "project" :: tail -> Some ([ "project" ], tail)
  | "tasks" :: id :: (("entries" | "artifacts") :: _ as tail) -> Some ([ "tasks"; id ], tail)
  | _ -> None

let handle_log t (req : request) caller pid prefix tail =
  let read () = project_for t caller pid ~required:Role.Viewer in
  let write () = project_for t caller pid ~required:Role.Member in
  match (req.meth, tail) with
  | `GET, [ "entries" ] ->
      let _, _, store = read () in
      json (J.list Entry_json.to_json (Store.entries store (log_target store pid prefix)))
  | `POST, [ "entries" ] ->
      let p, _, store = write () in
      let target = log_target store pid prefix in
      let kind, body, choices, resolves =
        decode_body req (fun j ->
            ( J.req "kind" (fun v -> J.of_result (Entry.kind_of_string (J.get_string v))) j,
              J.req "body" J.get_string j,
              J.list_field "choices" J.get_string j,
              Option.value ~default:false (J.opt_field "resolve" J.get_bool j) ))
      in
      revision_response t p (Store.post ~choices ~resolves store ~actor:caller.Principal.handle ~now:(Store.now ()) target kind body)
  | `GET, [ "artifacts" ] ->
      let _, _, store = read () in
      json (J.list J.string (Store.artifacts store (log_target store pid prefix)))
  | `GET, "artifacts" :: (_ :: _ as path) -> (
      let _, _, store = read () in
      match Store.artifact store (log_target store pid prefix) (String.concat "/" path) with
      | Some content -> { status = 200; headers = [ ("content-type", "application/octet-stream") ]; body = content }
      | None -> error_response (Api_error.not_found "no such artifact"))
  | (`PUT | `DELETE), "artifacts" :: (_ :: _ as path) ->
      let p, _, store = write () in
      let target = log_target store pid prefix in
      let content = if req.meth = `PUT then Some req.body else None in
      revision_response t p (Store.put_artifact store ~actor:caller.handle target (String.concat "/" path) content)
  | _ -> error_response (Api_error.not_found "no such endpoint")

(* Writes with an Idempotency-Key header (§9.2): a repeat of the same
   request gets the first response, marked with Idempotent-Replayed; the
   same key with another request is refused. Server errors are not
   recorded. *)
let idempotent t (req : request) caller pid f =
  let run () = try f () with Fail e -> error_response e in
  match (req.meth, req.header "idempotency-key") with
  | (`POST | `PUT | `PATCH | `DELETE), Some key -> (
      if not (Idempotency.valid key) then
        fail (Api_error.bad_request ~field:"Idempotency-Key" "Idempotency-Key: 1 to 255 visible ASCII characters");
      let fingerprint =
        Digest.to_hex
          (Digest.string
             (String.concat "\000" [ Http.Method.to_string req.meth; String.concat "/" req.path; req.body ]))
      in
      match
        Idempotency.run t.idempotency
          ~scope:(pid ^ "\000" ^ Handle.to_string caller.Principal.handle)
          ~key ~fingerprint
          ~keep:(fun (r : response) -> r.status < 500)
          run
      with
      | `Fresh r -> r
      | `Replayed r -> { r with headers = ("idempotent-replayed", "true") :: r.headers }
      | `Reused ->
          error_response
            (Api_error.make 422 "idempotency_key_reused" "this Idempotency-Key was used for another request"))
  | _ -> f ()

let max_warnings = 50

let project_info ?(warnings = false) t (p : Registry.project) role store : Project_info.t =
  let snap = Store.snapshot store in
  (* W1–W3 (84jyqfmf §3.2), only when asked ([?warnings=true]: a pass over
     every task); W3 against membership as the operations see it (a role
     of member or more, not disabled). At most [max_warnings], then a
     count. *)
  let warnings =
    if not warnings then []
    else
      let all =
        Validate.warnings
          ~known_principal:(fun h -> Handle.Map.mem h t.registry.principals)
          ~is_member:(Registry.is_member t.registry p)
          snap.state
      in
      let n = List.length all in
      List.map (Format.asprintf "%a" Validate.pp_warning) (List.filteri (fun i _ -> i < max_warnings) all)
      @ if n > max_warnings then [ Printf.sprintf "and %d more" (n - max_warnings) ] else []
  in
  {
    id = p.id;
    name = p.name;
    role;
    revision = Some snap.commit;
    problems = Store.problems snap;
    warnings;
    repository =
      Option.map
        (fun (r : Project_file.repository) ->
          { Project_info.kind = (match r.kind with `Git -> "git"); url = r.url; branch = r.branch })
        snap.project.repository;
    reviewers = snap.project.reviewers;
  }

let handle_project t (req : request) caller pid rest =
  match split_log_route rest with
  | Some (prefix, tail) -> handle_log t req caller pid prefix tail
  | None ->
  let read () = project_for t caller pid ~required:Role.Viewer in
  let write () = project_for t caller pid ~required:Role.Member in
  let ctx (project : Registry.project) =
    { Op.actor = caller.handle; now = Store.now (); is_member = Registry.is_member t.registry project }
  in
  match (req.meth, rest) with
  | `GET, [] ->
      let p, role, store = read () in
      json (Project_info.to_json (project_info ~warnings:(query req "warnings" = Some "true") t p role store))
  | `PATCH, [] -> (
      (* The project's settings (§7, coalesce.toml): for now its repository;
         null removes it. *)
      let p, role, store = project_for t caller pid ~required:Role.Admin in
      let fields = match body_json req with `Assoc l -> l | _ -> fail (Api_error.bad_request "a JSON object is expected") in
      (* Reviewers: principals who may work on the project (members or
         admins), asked to review every pull request. *)
      let reviewers =
        match List.assoc_opt "reviewers" fields with
        | None -> None
        | Some (`List l) ->
            Some
              (List.map
                 (fun j ->
                   match j with
                   | `String s -> (
                       match Handle.of_string s with
                       | Error e -> fail (Api_error.bad_request ~field:"reviewers" e)
                       | Ok h -> (
                           match Handle.Map.find_opt h t.registry.principals with
                           | None -> fail (Api_error.bad_request ~field:"reviewers" ("no such principal " ^ s))
                           | Some pr -> (
                               match Registry.role t.registry pr p with
                               | Some (Role.Member | Role.Admin) -> h
                               | _ -> fail (Api_error.bad_request ~field:"reviewers" (s ^ " is not a member of the project")))))
                   | _ -> fail (Api_error.bad_request ~field:"reviewers" "handles expected"))
                 l)
        | Some _ -> fail (Api_error.bad_request ~field:"reviewers" "a list of handles")
      in
      let repository =
        match `Assoc fields with
        | `Assoc l -> (
            match List.assoc_opt "repository" l with
            | None -> `Keep
            | Some `Null -> `Remove
            | Some j -> (
                match J.decode Project_info.repository_of_json (Yojson.Safe.to_string j) with
                | Ok r -> `Set r
                | Error e -> fail (Api_error.bad_request ~field:"repository" e)))
        | _ -> fail (Api_error.bad_request "a JSON object is expected")
      in
      let edit (pf : Project_file.t) =
        let pf = match reviewers with Some reviewers -> { pf with reviewers } | None -> pf in
        match repository with
        | `Keep -> Ok pf
        | `Remove -> Ok { pf with repository = None }
        | `Set (r : Project_info.repository) -> (
            if r.kind <> "git" then Error "repository.kind: only \"git\" is supported"
            else
              match Project_file.check_repository { kind = `Git; url = r.url; branch = r.branch } with
              | Ok repo -> Ok { pf with repository = Some repo }
              | Error e -> Error e)
      in
      match Store.set_project store ~actor:caller.handle edit with
      | Error e -> error_response (store_error e)
      | Ok (pending, own) ->
          process t p (pending @ Option.to_list own);
          json (Project_info.to_json (project_info t p role store)))
  | `GET, [ "members" ] ->
      let p, _, _ = read () in
      json (J.list (fun (handle, role) -> Member.to_json { handle; role }) (Handle.Map.bindings p.members))
  | `PUT, [ "members"; h ] ->
      let p, _, store = project_for t caller pid ~required:Role.Admin in
      let h = parse_handle h in
      if not (Handle.Map.mem h t.registry.principals) then fail (Api_error.not_found "no such principal");
      let role, reassign_to =
        decode_body req (fun j -> (J.req "role" Role.of_json j, J.opt_field "reassign_to" J.get_handle j))
      in
      let previous = Handle.Map.find_opt h p.members in
      if previous = Some Role.Admin && role <> Role.Admin && not (keeps_an_admin t p h) then
        fail (Api_error.make 409 "conflict" ~details:[ ("reason", J.string "last_admin") ] "the project's last admin");
      (* Made a viewer: it may no longer work on the project. *)
      if role = Role.Viewer && (previous = Some Role.Member || previous = Some Role.Admin) then
        leaving t caller p store ?reassign_to h;
      let p = Option.value (Registry.find_project t.registry pid) ~default:p in
      Registry.update_project t.registry { p with members = Handle.Map.add h role p.members };
      Registry.save t.dd t.registry;
      json (Member.to_json { handle = h; role })
  | `DELETE, [ "members"; h ] ->
      let p, _, store = project_for t caller pid ~required:Role.Admin in
      let h = parse_handle h in
      if Handle.Map.find_opt h p.members = Some Role.Admin && not (keeps_an_admin t p h) then
        fail (Api_error.make 409 "conflict" ~details:[ ("reason", J.string "last_admin") ] "the project's last admin");
      let reassign_to = Option.map parse_handle (query req "reassign_to") in
      if Handle.Map.mem h p.members then leaving t caller p store ?reassign_to h;
      let p = Option.value (Registry.find_project t.registry pid) ~default:p in
      Registry.update_project t.registry { p with members = Handle.Map.remove h p.members };
      Registry.save t.dd t.registry;
      ok_empty ()
  | `GET, [ "tasks" ] ->
      let _, _, store = read () in
      json (`List (list_tasks req (Store.snapshot store)))
  | `POST, [ "tasks" ] ->
      let p, role, store = write () in
      let rec fresh () =
        let id = Id.generate (Random.State.make_self_init ()) in
        if State.mem (Store.snapshot store).state id then fresh () else id
      in
      let id = fresh () in
      let c = decode_body req (Request.create_of_json ~id) in
      (* Reviewers (SPEC §3.2): a subtask's parent's by default, as they
         are when it is created (splitting a task does not escape its review:
         a7fbb3f9), otherwise the project's; others only from its admins, so
         that no one picks the reviewers of their own work. *)
      let c =
        match c.reviewers with
        | None ->
            let snap = Store.snapshot store in
            let default =
              match Option.bind c.parent (State.find snap.state) with
              | Some parent -> Handle.Set.elements parent.reviewers
              | None -> snap.project.reviewers
            in
            (* Not those who left since (a backstop: leaving removes them). *)
            { c with reviewers = Some (Handle.Set.of_list (List.filter (Registry.is_member t.registry p) default)) }
        | Some _ when role = Role.Admin || caller.server_admin -> c
        | Some _ -> fail (Api_error.forbidden "a project admin, to choose a task's reviewers")
      in
      write_response t p store id (Store.apply store ~ctx:(ctx p) (Op.Create c))
  | `GET, [ "tasks"; id ] ->
      let _, _, store = read () in
      let snap = Store.snapshot store in
      task_response snap (task_or_404 snap (parse_id id))
  | `PATCH, [ "tasks"; id ] ->
      let p, role, store = write () in
      let id = parse_id id in
      let patch = decode_body req Request.patch_of_json in
      if patch.reviewers <> None && not (role = Role.Admin || caller.server_admin) then
        fail (Api_error.forbidden "a project admin, to change a task's reviewers");
      write_response t p store id
        (Store.apply store ~ctx:(ctx p) ?if_match:(if_match req) (Op.Edit { task = id; patch }))
  | `DELETE, [ "tasks"; id ] ->
      let p, _, store = write () in
      let id = parse_id id in
      write_response t p store id (Store.apply store ~ctx:(ctx p) ?if_match:(if_match req) (Op.Delete id))
  | (`PUT | `DELETE), [ "tasks"; id; "deps"; prereq ] ->
      let p, _, store = write () in
      let dependent = parse_id id and prereq = parse_id prereq in
      let op =
        if req.meth = `PUT then Op.Dep_add { dependent; prereq } else Op.Dep_rm { dependent; prereq }
      in
      write_response t p store dependent (Store.apply store ~ctx:(ctx p) ?if_match:(if_match req) op)
  | `GET, [ "tasks"; id; "context" ] ->
      let _, _, store = read () in
      let id = task_or_404 (Store.snapshot store) (parse_id id) in
      json (Context.to_json (context req store id))
  | `GET, [ "tasks"; id; "timeline" ] ->
      let _, _, store = read () in
      let id = task_or_404 (Store.snapshot store) (parse_id id) in
      json (J.list Timeline.to_json (timeline store id))
  | `POST, [ "tasks"; id; action ] ->
      let p, _, store = write () in
      task_action t req caller p store (task_or_404 (Store.snapshot store) (parse_id id)) action
  | _ -> error_response (Api_error.not_found "no such endpoint")

(* ---------- Web sessions and passwords (§1.2) ---------- *)

let rate_limited secs =
  Api_error.make 429 "rate_limited" ~details:[ ("retry_after", J.int secs) ] "too many failed attempts; retry later"

(* Behind a TLS-terminating proxy that says so, the cookie is [Secure]. *)
let forwarded_https (req : request) =
  let first s = String.trim (List.hd (String.split_on_char ',' s)) in
  (match req.header "x-forwarded-proto" with
  | Some p -> String.lowercase_ascii (first p) = "https"
  | None -> false)
  ||
  match req.header "forwarded" with
  | Some f ->
      List.exists
        (fun kv -> String.trim kv = "proto=https")
        (String.split_on_char ';' (String.lowercase_ascii (first f)))
  | None -> false

let session_cookie_header t req ~value ~max_age =
  ( "set-cookie",
    Printf.sprintf "%s=%s; Path=/api; Max-Age=%d; HttpOnly; SameSite=Strict%s" Sessions.cookie_name value max_age
      (if t.secure_cookies || forwarded_https req then "; Secure" else "") )

let session_body (s : Sessions.session) id principal =
  Session.to_json { principal; csrf_token = Sessions.csrf_token id; expires_at = s.expires_at }

(* Check [password] against [p]'s hash, within the failed-attempt limit for
   [key]. An unknown handle, or one without a password, costs a verification
   too, so that timing does not tell them apart. *)
let check_password t ~key (p : Principal.t option) password =
  Option.iter (fun secs -> fail (rate_limited secs)) (Sessions.Limiter.retry_after t.login_limiter key);
  let encoded = Option.bind p (fun (p : Principal.t) -> Handle.Map.find_opt p.handle t.registry.passwords) in
  let ok =
    String.length password <= Password.max_length
    &&
    match encoded with
    | Some encoded -> Password.verify ~encoded password
    | None ->
        ignore (Password.verify ~encoded:(Password.dummy ()) password);
        false
  in
  if ok then Sessions.Limiter.succeeded t.login_limiter key else Sessions.Limiter.failed t.login_limiter key;
  ok

let current_session t req =
  match session_cookie req with
  | None -> fail (Api_error.unauthenticated "no session cookie")
  | Some id -> (
      match find_session t id with
      | Some (s, p) -> (id, s, p)
      | None -> fail (Api_error.unauthenticated "invalid or expired session"))

let handle_session t (req : request) =
  match req.meth with
  | `POST ->
      let handle, password =
        decode_body req (fun j -> (J.req "handle" J.get_string j, J.req "password" J.get_string j))
      in
      let principal =
        match Handle.of_string handle with
        | Ok h -> (
            match active_principal t h with Some ({ kind = Human; _ } as p) -> Some p | _ -> None)
        | Error _ -> None
      in
      if not (check_password t ~key:handle principal password) then
        fail (Api_error.unauthenticated "wrong handle or password");
      let p = Option.get principal in
      (* A new id at every login; the browser's previous session ends. *)
      Option.iter (Sessions.remove t.sessions) (session_cookie req);
      let s, id = Sessions.create t.sessions p.handle in
      json ~status:201
        ~headers:[ session_cookie_header t req ~value:id ~max_age:(int_of_float t.sessions.ttl) ]
        (session_body s id p)
  | `GET ->
      let id, s, p = current_session t req in
      json (session_body s id p)
  | `DELETE ->
      let id, _, _ = current_session t req in
      check_csrf req id;
      Sessions.remove t.sessions id;
      json ~headers:[ session_cookie_header t req ~value:"" ~max_age:0 ] (`Assoc [])
  | _ -> fail (Api_error.not_found "no such endpoint")

let set_password t (req : request) ~via (caller : Principal.t) h =
  require_self_or_admin caller h;
  let target =
    match Handle.Map.find_opt h t.registry.principals with
    | Some p -> p
    | None -> fail (Api_error.not_found "no such principal")
  in
  if target.kind <> Human then fail (Api_error.bad_request "agents authenticate with API tokens only");
  let password, current =
    decode_body req (fun j -> (J.req "password" J.get_string j, J.opt_field "current_password" J.get_string j))
  in
  (match Password.check password with Error e -> fail (Api_error.bad_request ~field:"password" e) | Ok () -> ());
  (* From a web session, one's own password changes only with the current one. *)
  (match via with
  | Session _ when Handle.equal caller.handle h ->
      let current = Option.value current ~default:"" in
      if not (check_password t ~key:(Handle.to_string h) (Some target) current) then
        fail
          (Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "current_password") ]
             "wrong or missing current_password")
  | _ -> ());
  let encoded = Password.hash password in
  t.registry.passwords <- Handle.Map.add h encoded t.registry.passwords;
  Registry.save t.dd t.registry;
  (* The principal's other sessions end. *)
  Sessions.remove_principal ?except:(match via with Session id -> Some id | Token -> None) t.sessions h;
  json (`Assoc [])

let project_entry t caller (p : Registry.project) =
  match Registry.role t.registry caller p with
  | Some role -> Some (J.obj J.[ "id" @: string p.id; "name" @: string p.name; "role" @: Role.to_json role ])
  | None -> None

let handle_v1 t (req : request) ~via caller rest =
  match (req.meth, rest) with
  | `GET, [ "whoami" ] -> json (Principal.to_json caller)
  | `GET, [ "projects" ] -> json (`List (List.filter_map (project_entry t caller) t.registry.projects))
  | `POST, [ "projects" ] ->
      require_server_admin caller;
      let pid, pname = decode_body req (fun j -> (J.req "id" J.get_string j, J.req "name" J.get_string j)) in
      if not (Project_file.valid_id pid) then
        fail (Api_error.bad_request ~field:"id" ("invalid project id " ^ pid));
      if Registry.find_project t.registry pid <> None then
        fail
          (Api_error.make 409 "conflict" ~details:[ ("reason", J.string "already_exists") ]
             ("project exists: " ^ pid));
      let project =
        { Registry.id = pid; name = pname; branch = "coalesce"; members = Handle.Map.singleton caller.handle Role.Admin }
      in
      Datadir.mkdir_p (Datadir.project_dir t.dd pid);
      let store =
        t.init_store ~git_dir:(Datadir.store_dir t.dd pid) { Project_file.id = pid; name = pname; repository = None; reviewers = [] } ~actor:caller.handle
      in
      Store.set_sponsor store (sponsor t);
      Store.set_answerers store (answerers t pid);
      Store.set_can_answer store (can_answer t pid);
      Hashtbl.replace t.stores pid store;
      t.registry.projects <- t.registry.projects @ [ project ];
      Registry.save t.dd t.registry;
      Datadir.atomic_write (Datadir.cursor_file t.dd pid) ((Store.snapshot store).commit ^ "\n");
      json ~status:201 (J.obj J.[ "id" @: string pid; "name" @: string pname; "role" @: Role.to_json Role.Admin ])
  | _, "projects" :: pid :: rest -> idempotent t req caller pid (fun () -> handle_project t req caller pid rest)
  | `GET, [ "inbox" ] ->
      let project = query req "project" in
      let wait =
        match query req "wait" with
        | None -> 0.
        | Some s -> (
            match float_of_string_opt s with
            | Some w when w >= 0. -> Float.min w 300.
            | _ -> fail (Api_error.bad_request ~field:"wait" "wait must be a number of seconds"))
      in
      let deadline = Unix.gettimeofday () +. wait in
      let rec loop () =
        let l = Notifier.list ?project t.notifier caller.handle in
        let remaining = deadline -. Unix.gettimeofday () in
        if l <> [] || remaining <= 0. then l
        else begin
          t.timeout remaining (fun () -> Eio.Condition.await_no_mutex t.notifier.changed);
          loop ()
        end
      in
      json (J.list Notification.to_json (loop ()))
  | `POST, [ "inbox"; "ack" ] ->
      let which =
        decode_body req (fun j ->
            if J.default "all" J.get_bool false j then `All else `Ids (J.list_field "ids" J.get_string j))
      in
      json (J.obj J.[ "acked" @: int (Notifier.ack t.notifier caller.handle which) ])
  | `GET, [ "presence" ] ->
      let now = Unix.gettimeofday () in
      json
        (J.list Presence.to_json
           (List.map
              (fun (handle, (l : Lease.lease)) ->
                let online = Lease.online l ~now in
                { Presence.handle; online; host = l.host; since = l.since; last_seen = l.renewed; offers = (if online then l.offers else None) })
              (List.sort (fun (a, _) (b, _) -> Handle.compare a b) (Lease.bindings t.leases))))
  | (`POST | `DELETE), [ "principals"; h; "lease" ] -> (
      (* A principal's own lease: only it takes, renews or releases it. *)
      let h = parse_handle h in
      if not (Handle.equal h caller.handle) then
        fail (Api_error.make 403 "forbidden" "only a principal itself holds its lease");
      let j = body_json req in
      let holder = J.req "holder" J.get_string j in
      if req.meth = `DELETE then begin
        Lease.release t.leases h ~holder ~stamp:(Store.now ());
        ok_empty ()
      end
      else
        let ttl = float_of_int (min 300 (max 10 (J.default "ttl" J.get_int 60 j))) in
        let host = J.default "host" J.get_string "" j in
        let force = J.default "force" J.get_bool false j in
        let offers = J.opt_field "offers" Offers.of_json j in
        match Lease.take ~force ?offers t.leases h ~holder ~host ~ttl ~now:(Unix.gettimeofday ()) ~stamp:(Store.now ()) with
        | Ok _ -> json (J.obj J.[ "ttl" @: int (int_of_float ttl) ])
        | Error l ->
            error_response
              (Api_error.make 409 "conflict"
                 ~details:[ ("reason", J.string "lease_held"); ("host", J.string l.host); ("since", J.timestamp l.since) ]
                 (Printf.sprintf "another agent host holds %s's lease: %s, since %s" (Handle.to_string h) l.host
                    (Timestamp.to_string l.since))))
  | `GET, [ "principals" ] ->
      json (J.list Principal.to_json (List.map snd (Handle.Map.bindings t.registry.principals)))
  | `POST, [ "principals" ] ->
      require_server_admin caller;
      let p =
        decode_body req (fun j ->
            {
              Principal.handle = J.req "handle" J.get_handle j;
              kind = J.req "kind" (fun v -> J.of_result (Principal.kind_of_string (J.get_string v))) j;
              display_name = J.default "display_name" J.get_string "" j;
              sponsor = J.opt_field "sponsor" J.get_handle j;
              disabled = false;
              server_admin = false;
              profile = J.opt_field "profile" J.get_string j;
              github = None;
            })
      in
      (match p.profile with
      | Some _ when p.kind <> Agent -> fail (Api_error.bad_request ~field:"profile" "only agents have a profile")
      | Some name when not (List.exists (fun (x : Profile.t) -> x.name = name) t.registry.profiles) ->
          fail (Api_error.bad_request ~field:"profile" ("no such profile " ^ name))
      | _ -> ());
      if Handle.Map.mem p.handle t.registry.principals then
        fail (Api_error.make 409 "conflict" ~details:[ ("reason", J.string "already_exists") ] "principal exists");
      t.registry.principals <- Handle.Map.add p.handle p t.registry.principals;
      Registry.save t.dd t.registry;
      json ~status:201 (Principal.to_json p)
  | `PATCH, [ "principals"; h ] -> (
      (* An agent's profile: server admins, or its sponsor choosing among
         the existing ones (§9.2, Profiles). Its GitHub login: also the
         principal itself. null removes either. *)
      let h = parse_handle h in
      match Handle.Map.find_opt h t.registry.principals with
      | None -> fail (Api_error.not_found "no such principal")
      | Some p ->
          let sponsor = match p.sponsor with Some s -> Handle.equal s caller.handle | None -> false in
          let fields = match body_json req with `Assoc l -> l | _ -> fail (Api_error.bad_request "a JSON object is expected") in
          (* Disabling (SPEC §1.3): server admins; revoked at once, then
             it leaves each project it can, its open tasks to
             [reassign_to] where that one is a member (else kept); a
             project that fails is skipped; all of it reported. *)
          (* What disabling left, per project, for the caller to see (SPEC
             §1.3): tasks kept by the disabled principal, a project skipped
             (left for later), a project without an enabled admin. *)
          let report = ref [] in
          (match List.assoc_opt "disabled" fields with
          | None -> ()
          | Some (`Bool d) ->
              if not caller.server_admin then fail (Api_error.forbidden "server admin, to disable or enable a principal");
              if d && not p.disabled then begin
                if Handle.equal p.handle caller.handle then fail (Api_error.bad_request ~field:"disabled" "not oneself");
                (* Revoke first, clean up after (ilias, 7nqpj7x0): disabled at
                   once, whatever its projects hold (it is also what is done
                   about a leaked token); then, in each project it can be,
                   it leaves: its open tasks to [reassign_to] where that one
                   is a member, else kept with a note; a read-only project
                   is left for later (removing it then cleans up). *)
                let reassign_to =
                  match List.assoc_opt "reassign_to" fields with
                  | Some (`String s) -> Some (parse_handle s)
                  | _ -> None
                in
                t.registry.principals <- Handle.Map.add p.handle { p with disabled = true } t.registry.principals;
                Registry.save t.dd t.registry;
                Sessions.remove_principal t.sessions p.handle;
                List.iter
                  (fun (pr : Registry.project) ->
                    if Handle.Map.mem p.handle pr.members then begin
                      let reassign_to =
                        Option.bind reassign_to (fun k ->
                            if (not (Handle.equal k p.handle)) && Registry.is_member t.registry pr k then Some k else None)
                      in
                      let no_admin = Handle.Map.find_opt p.handle pr.members = Some Role.Admin && not (keeps_an_admin t pr p.handle) in
                      (* One project's failure, whatever it is, does not stop
                         the others': it is reported as skipped. *)
                      (* Its open tasks, read first: skipped, they stay its own
                         too, and are reported. *)
                      let owned = try Option.fold ~none:[] ~some:(fun s -> open_owned s p.handle) (Hashtbl.find_opt t.stores pr.id) with
                        | Eio.Cancel.Cancelled _ as e -> raise e
                        | _ -> [] in
                      let kept, skipped =
                        try
                          let store = Hashtbl.find t.stores pr.id in
                          leaving t caller pr store ?reassign_to ~keep_tasks:(reassign_to = None) p.handle;
                          ((if reassign_to = None then owned else []), None)
                        with
                        | Eio.Cancel.Cancelled _ as e -> raise e
                        | Fail e -> (owned, Some e.message)
                        | e -> (owned, Some (Printexc.to_string e))
                      in
                      Option.iter
                        (fun why ->
                          prerr_endline (Printf.sprintf "coalesce: disabling %s, project %s skipped: %s" (Handle.to_string p.handle) pr.id why))
                        skipped;
                      if kept <> [] || skipped <> None || no_admin then
                        report :=
                          J.obj
                            J.[
                                "project" @: string pr.id;
                                "kept_tasks" @: list (fun i -> string (Id.to_string i)) kept;
                                opt "skipped" string skipped;
                                "no_admin" @: bool no_admin;
                              ]
                          :: !report
                    end)
                  t.registry.projects
              end
          | Some _ -> fail (Api_error.bad_request ~field:"disabled" "a boolean"));
          let disabled = match List.assoc_opt "disabled" fields with Some (`Bool d) -> d | _ -> p.disabled in
          let fields = List.filter (fun (k, _) -> k <> "disabled" && k <> "reassign_to") fields in
          let self = Handle.equal caller.handle p.handle in
          if not (caller.server_admin || sponsor || (self && List.for_all (fun (k, _) -> k = "github") fields)) then
            fail (Api_error.forbidden "server admin or the agent's sponsor (or oneself, for one's GitHub login)");
          let github =
            match List.assoc_opt "github" fields with
            | None -> p.github
            | Some `Null -> None
            | Some (`String s) -> (
                match Principal.check_github s with
                | Error e -> fail (Api_error.bad_request ~field:"github" e)
                | Ok s ->
                    (* One principal per login: reviews map back to it. *)
                    let lower = String.lowercase_ascii s in
                    (match
                       Handle.Map.fold
                         (fun _ (o : Principal.t) acc ->
                           match o.github with
                           | Some g when String.lowercase_ascii g = lower && not (Handle.equal o.handle p.handle) -> Some o.handle
                           | _ -> acc)
                         t.registry.principals None
                     with
                    | Some other ->
                        fail
                          (Api_error.make 409 "conflict"
                             (Printf.sprintf "GitHub login %s is already %s's" s (Handle.to_string other)))
                    | None -> ());
                    Some s)
            | Some _ -> fail (Api_error.bad_request ~field:"github" "a GitHub login or null")
          in
          let profile =
            match `Assoc fields with
            | `Assoc l -> (
                match List.assoc_opt "profile" l with
                | None -> p.profile
                | Some `Null -> None
                | Some (`String name) ->
                    if p.kind <> Agent then fail (Api_error.bad_request ~field:"profile" "only agents have a profile");
                    if not (List.exists (fun (x : Profile.t) -> x.name = name) t.registry.profiles) then
                      fail (Api_error.bad_request ~field:"profile" ("no such profile " ^ name));
                    Some name
                | Some _ -> fail (Api_error.bad_request ~field:"profile" "a profile name or null"))
            | _ -> fail (Api_error.bad_request "a JSON object is expected")
          in
          let p = { p with profile; github; disabled } in
          t.registry.principals <- Handle.Map.add h p t.registry.principals;
          Registry.save t.dd t.registry;
          match (Principal.to_json p, !report) with
          | `Assoc l, (_ :: _ as r) -> json (`Assoc (l @ [ ("disabling", `List (List.rev r)) ]))
          | j, _ -> json j)
  | `GET, [ "profiles" ] -> json (J.list Profile.to_json t.registry.profiles)
  | `GET, [ "profiles"; name ] -> (
      match List.find_opt (fun (x : Profile.t) -> x.name = name) t.registry.profiles with
      | Some x -> json (Profile.to_json x)
      | None -> fail (Api_error.not_found "no such profile"))
  | `PUT, [ "profiles"; name ] ->
      (* Created or replaced whole, by server admins (§9.2, Profiles). *)
      require_server_admin caller;
      let x = decode_body req (fun j -> Profile.of_json (match j with `Assoc l -> `Assoc (("name", `String name) :: List.remove_assoc "name" l) | j -> j)) in
      (match Profile.check x with Error e -> fail (Api_error.bad_request e) | Ok () -> ());
      let existed = List.exists (fun (y : Profile.t) -> y.name = name) t.registry.profiles in
      t.registry.profiles <-
        (if existed then List.map (fun (y : Profile.t) -> if y.name = name then x else y) t.registry.profiles
         else t.registry.profiles @ [ x ]);
      Registry.save t.dd t.registry;
      json ~status:(if existed then 200 else 201) (Profile.to_json x)
  | `DELETE, [ "profiles"; name ] ->
      require_server_admin caller;
      if not (List.exists (fun (y : Profile.t) -> y.name = name) t.registry.profiles) then
        fail (Api_error.not_found "no such profile");
      let users =
        Handle.Map.fold (fun h (p : Principal.t) acc -> if p.profile = Some name then Handle.to_string h :: acc else acc) t.registry.principals []
      in
      if users <> [] then
        fail
          (Api_error.make 409 "conflict" ~details:[ ("reason", J.string "in_use") ]
             ("the profile is in use by " ^ String.concat ", " (List.rev users)));
      t.registry.profiles <- List.filter (fun (y : Profile.t) -> y.name <> name) t.registry.profiles;
      Registry.save t.dd t.registry;
      ok_empty ()
  | `GET, [ "principals"; h; "tokens" ] ->
      let h = parse_handle h in
      require_self_or_admin caller h;
      json
        (J.list Token_info.to_json
           (List.filter_map
              (fun (tok : Registry.token) ->
                if Handle.equal tok.principal h then Some (Registry.token_info tok) else None)
              t.registry.tokens))
  | `POST, [ "principals"; h; "tokens" ] ->
      let h = parse_handle h in
      require_self_or_admin caller h;
      if not (Handle.Map.mem h t.registry.principals) then fail (Api_error.not_found "no such principal");
      let name, expires_at =
        decode_body req (fun j -> (J.default "name" J.get_string "" j, J.opt_field "expires_at" J.get_timestamp j))
      in
      let tok, secret = Registry.new_token t.registry ~principal:h ~name ~now:(Store.now ()) ?expires_at () in
      Registry.save t.dd t.registry;
      json ~status:201 (J.obj J.[ "id" @: string tok.id; "token" @: string secret ])
  | `PUT, [ "principals"; h; "password" ] -> set_password t req ~via caller (parse_handle h)
  | `DELETE, [ "principals"; h; "tokens"; tid ] ->
      let h = parse_handle h in
      require_self_or_admin caller h;
      let before = List.length t.registry.tokens in
      t.registry.tokens <-
        List.filter (fun (tok : Registry.token) -> not (tok.id = tid && Handle.equal tok.principal h)) t.registry.tokens;
      if List.length t.registry.tokens = before then fail (Api_error.not_found "no such token");
      Registry.save t.dd t.registry;
      ok_empty ()
  | _ -> error_response (Api_error.not_found "no such endpoint")

let handle t (req : request) =
  try
    match req.path with
    | [ "api" ] when req.meth = `GET ->
        json (J.obj J.[ "versions" @: list string [ V1.version ]; "server" @: string server_version ])
    | [ "api"; "v1"; "session" ] -> handle_session t req
    | "api" :: "v1" :: rest ->
        let caller, via = authenticate_with t req in
        handle_v1 t req ~via caller rest
    | "api" :: _ -> error_response (Api_error.not_found "no such endpoint")
    | path ->
        (* The web UI (§9.2, "Web UI"). *)
        let status, headers, body = Static.serve ~meth:req.meth ~header:req.header path in
        { status; headers; body }
  with
  | Fail e -> error_response e
  (* A body (or a field of it) that does not decode, wherever it was read:
     the client's mistake (84jyqfmf §1.1). *)
  | J.Error msg -> error_response (Api_error.bad_request msg)
  | Store.Invalid_store msg | Failure msg -> error_response (Api_error.make 500 "internal" msg)
  | Git.Error _ as e -> error_response (Api_error.make 500 "internal" (Printexc.to_string e))
  (* Anything else is a bug: answered, not a dropped connection. Eio's
     cancellation is not ours to catch. *)
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e ->
      (* The detail in the server's log, not to the client: it may name the
         data directory's paths. *)
      prerr_endline ("coalesce: internal error: " ^ Printexc.to_string e);
      error_response (Api_error.make 500 "internal" "internal error (see the server's log)")
