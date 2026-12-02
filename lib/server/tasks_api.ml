(* The tasks of a project in API v1 (SPEC §9.2): their views (a task, the
   list, its context, its timeline), their changes (create, edit, delete,
   dependencies, actions), and the log of entries and artifacts on a task
   or the project. *)

open Coalesce_core
open Coalesce_format
open Coalesce_store
open Coalesce_api
open V1
open Api_http
open Server_state
open Auth

(* ---------- Views ---------- *)

let view (snap : Store.snapshot) id =
  Task_view.of_state snap.state ~etag:(match Id.Map.find_opt id snap.etags with Some o -> (o :> string) | None -> "") id

let task_or_404 (snap : Store.snapshot) id =
  if State.mem snap.state id then id else fail (Api_error.not_found ~what:Task ("no such task " ^ Id.to_string id))

let task_response snap id =
  let v = view snap id in
  json ~headers:[ ("etag", "\"" ^ v.etag ^ "\"") ] (Task_view.to_json v)

(* A request's texts at the edge (7qc1qcd7), by the predicate I1 uses
   (Text.is_blank): an optional one blank is absent (a tool's caller, an
   agent, fills an optional parameter with "" as a matter of course); a
   required one blank or missing is the request's shape, 400 naming it. *)
let optional_text key j = match J.opt_field key J.get_string j with Some s when Text.is_blank s -> None | o -> o

let required_text key j =
  match J.opt_field key J.get_string j with
  | Some s when not (Text.is_blank s) -> s
  | _ -> fail (Api_error.bad_request ~field:key (key ^ ": required, and not blank"))

(* A result that breaks I1's field rules only on fields the request
   supplied is the request's fault: 400 naming the field (its reason the
   invariant's), not 422. A field it did not touch (a stored task already
   malformed) leaves the answer as it was. *)
let request_fault ~task ~supplied = function
  | Error (Store.Op_error (Op.Invariant (_ :: _ as vs)))
    when List.for_all (function Invariants.Malformed m -> Id.equal m.task task && supplied m.field | _ -> false) vs -> (
      match vs with
      | Invariants.Malformed m :: _ -> Some (Api_error.bad_request ~field:m.field (m.field ^ ": " ^ m.reason))
      | _ -> None)
  | _ -> None

let patch_supplies (p : Op.patch) = function
  | "title" -> p.title <> None
  | "description" -> p.description <> None
  | "labels" -> p.labels <> None
  | "links" -> p.links <> None
  | "acceptance" -> p.acceptance <> None
  | "fields" -> p.set_fields <> []
  | _ -> false

let write_response t project store subject result =
  match result with
  | Error e -> error_response (store_error e)
  | Ok (pending, own) ->
      Publish.process t project (pending @ Option.to_list own);
      let snap = Store.snapshot store in
      json
        (Write_result.to_json
           {
             revision = Option.map (fun (r : Store.revision) -> (r.commit :> string)) own;
             task = (if State.mem snap.state subject then Some (view snap subject) else None);
           })

let revision_response ?(extra = fun _ -> []) t project result =
  match result with
  | Error e -> error_response (store_error e)
  | Ok (pending, own) ->
      Publish.process t project (pending @ Option.to_list own);
      json (J.obj J.(("revision" @: (match own with Some (r : Store.revision) -> string (r.commit :> string) | None -> `Null)) :: extra own))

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
  (* A readiness this server does not know matches nothing it could give:
     a 400 rather than silently nothing (rgt4g15b). *)
  let readiness =
    Option.map
      (fun r ->
        match State.Readiness.of_string r with
        | Some r -> r
        | None -> fail (Api_error.bad_request ~field:"readiness" "readiness: ready, blocked or broken"))
      (query req "readiness")
  in
  let keep id =
    let t = State.get st id in
    (match under with Some s -> Id.Set.mem id s | None -> true)
    && (match owner with Some h -> Handle.equal t.owner h | None -> true)
    && (match query req "status" with Some s -> Eff.to_string (State.eff st id) = s | None -> true)
    && (match query req "label" with Some l -> Task.String_set.mem l t.labels | None -> true)
    && (match readiness with Some r -> State.readiness st id = Some r | None -> true)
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

(* A task's timeline, each item with its cursor: what identifies it (an
   entry's key, a revision's commit), opaque to clients (j8kjmqq1). *)
let timeline_items store id =
  let entries =
    List.map (fun (l : Entry.logged) -> ("e:" ^ Entry.Key.to_string l.key, Timeline.Entry l.entry)) (Store.entries store (Entry.Task id))
  in
  let revisions =
    List.filter_map
      (fun (l : Git.log_entry) ->
        match Timestamp.of_string l.date with
        (* The host's own bookkeeping (O14) is not an item: the timeline,
           the context bundle and the web all read it from here. *)
        | Ok _ when l.op = Some "host" -> None
        | Ok at ->
            Some
              ( "r:" ^ (l.commit :> string),
                Timeline.Revision
                  { revision = (l.commit :> string); at; actor = l.author; op = l.op; summary = l.subject; reason = Store.revision_reason store l } )
        | Error _ -> None)
      (List.rev (Store.task_history store id))
  in
  (* Stable merge by time: revisions before entries at equal times. *)
  List.stable_sort (fun (_, a) (_, b) -> Timestamp.compare (Timeline.at a) (Timeline.at b)) (revisions @ entries)

let timeline store id = List.map snd (timeline_items store id)

(* A page of the timeline: the [limit] latest items before the item
   [before] names (all of them, without either). A cursor names an item,
   not a position: an item added since, earlier in time than the cursor,
   comes in the next page, once. With the total, and the cursor of the
   page before, if there is one. *)
(* An item's size as the bundle counts it: an entry's body and choices, a
   revision's summary. *)
let item_bytes = function
  | Timeline.Entry (e : Entry.t) -> String.length e.body + List.fold_left (fun n c -> n + String.length c) 0 e.choices
  | Timeline.Revision r -> String.length r.summary + Option.fold ~none:0 ~some:String.length r.reason

(* The page with its items' cursors (keys), for the bundle's cut. *)
let timeline_page_keyed ?limit ?max_bytes ?before items =
  let total = List.length items in
  let upto =
    match before with
    | None -> total
    | Some c -> (
        let rec find i = function [] -> None | (k, _) :: rest -> if k = c then Some i else find (i + 1) rest in
        match find 0 items with Some i -> i | None -> fail (Api_error.bad_request ~field:"before" "no item has this cursor"))
  in
  let from = match limit with Some n -> max 0 (upto - n) | None -> 0 in
  (* And at most [max_bytes] of text, the latest first: one item always. *)
  let from =
    match max_bytes with
    | None -> from
    | Some budget ->
        let arr = Array.of_list items in
        let rec back i used = if i < from then from else
          let used = used + item_bytes (snd arr.(i)) in
          if used > budget && i < upto - 1 then i + 1 else back (i - 1) used
        in
        if upto = 0 then from else back (upto - 1) 0
  in
  let page = List.filteri (fun i _ -> i >= from && i < upto) items in
  let earlier = if from > 0 then Some (fst (List.nth items from)) else None in
  (page, total, earlier)

let timeline_page ?limit ?max_bytes ?before items =
  let page, total, earlier = timeline_page_keyed ?limit ?max_bytes ?before items in
  (List.map snd page, total, earlier)

let page_params req =
  let int k lo hi =
    match query req k with
    | None -> None
    | Some s -> (
        match int_of_string_opt s with
        | Some n when n >= lo && n <= hi -> Some n
        | _ -> fail (Api_error.bad_request ~field:k (Printf.sprintf "%s: %d to %d" k lo hi)))
  in
  (int "limit" 1 1000, int "max_bytes" 1024 (16 * 1024 * 1024), query req "before")

(* What a bounded bundle keeps whatever its age, when it is older than the
   page (j8kjmqq1): the latest handoff, the latest decision, and the entry
   of the open question; each at most once. *)
(* With their keys (the bundle's cut compares by key, never by the
   items' identity). *)
let pinned_keyed store id (items : (string * Timeline.item) list) ~from_cursor =
  let before_page =
    match from_cursor with
    | None -> []
    | Some c ->
        let rec take acc = function [] -> List.rev acc | (k, _) :: _ when k = c -> List.rev acc | x :: rest -> take (x :: acc) rest in
        take [] items
  in
  let latest kind =
    List.fold_left (fun acc (k, it) -> match it with Timeline.Entry (e : Entry.t) when e.kind = kind -> Some (k, it) | _ -> acc) None before_page
  in
  let question =
    match (State.find (Store.snapshot store).state id) with
    | Some { waiting = Some w; _ } ->
        let k = "e:" ^ Entry.Key.to_string w.entry in
        List.find_opt (fun (k', _) -> k' = k) before_page
    | _ -> None
  in
  let keep = List.filter_map (Option.map fst) [ latest Entry.Handoff; latest Entry.Decision; question ] in
  (* In timeline order, each once. *)
  List.filter (fun (k, _) -> List.mem k keep) before_page

let pinned store id items ~from_cursor = List.map snd (pinned_keyed store id items ~from_cursor)

let max_inline = 64 * 1024

(* The bounded bundle (j8kjmqq1, SPEC §5.3): what [bounded=true] gives, the
   agents' context, bounded where it is built, so that nothing unbounded
   crosses the wire either. Each section says what it left out (the
   context's totals). *)
module Bundle = struct
  let log_items = 100
  let log_bytes = 192 * 1024
  let ancestor_titles = 20
  let ancestor_bytes = 64 * 1024
  let list_lines = 50
  let artifact_names = 100
  let inline_bytes = 64 * 1024
end

let first n l = List.filteri (fun k _ -> k < n) l

let context (req : request) store id =
  let snap = Store.snapshot store in
  let st = snap.state in
  let views ids = List.map (view snap) ids in
  let inline = query req "inline" = Some "true" in
  let target = Entry.Task id in
  let limit, max_bytes, before = page_params req in
  let items = timeline_items store id in
  let page, total, earlier = timeline_page ?limit ?max_bytes ?before items in
  let pinned = if query req "pinned" = Some "true" then pinned store id items ~from_cursor:earlier else [] in
  let list ids = views ids in
  let prerequisites = List.filter (State.mem st) (List.map fst (State.prereqs st id)) in
  let dependents = Id.Set.elements (State.dependents st id) in
  let children = Id.Set.elements (State.children st id) in
  let ancestors_all = List.rev (State.ancestors st id) in
  let ancestors, described = (views ancestors_all, List.length ancestors_all) in
  (* With their sizes: a file is read only if it may be inlined. *)
  let paths = Store.artifacts_sized store target in
  let shown_paths = paths in
  let budget = ref max_int in
  {
    Context.task = view snap id;
    ancestors;
    ancestors_total = List.length ancestors_all;
    ancestors_described = described;
    prerequisites = list prerequisites;
    prerequisites_total = List.length prerequisites;
    dependents = list dependents;
    dependents_total = List.length dependents;
    children = list children;
    children_total = List.length children;
    timeline = page;
    timeline_total = total;
    timeline_earlier = earlier;
    timeline_pinned = pinned;
    artifacts =
      List.map
        (fun (path, size) ->
          let content =
            if (not inline) || size > max_inline || size > !budget then None
            else
              match Store.artifact store target path with
              | Some c when String.length c <= max_inline && String.length c <= !budget && Text.is_valid_utf8 c ->
                  Some c
              | _ -> None
          in
          (Artifact_path.to_string path, content))
        shown_paths;
    artifacts_total = List.length paths;
  }

(* The agents' bundle (bounded=true; SPEC §5.3; vebfwbj9): the narrow
   types (V1.Bundle), each section bounded as it is built, and the whole
   under [max_bundle] by measure, not by a sum: the encoded size counted
   (each item once), the log cut from its oldest end (down to its one
   item, the pinned entries recomputed for the page that remains, the
   cursor its first item's), then the inlined artifacts, last first; still
   over, an error naming the largest section, never a bundle over it. *)
let max_bundle = 1024 * 1024

let bundle (req : request) store id =
  let snap = Store.snapshot store in
  let st = snap.state in
  let inline = query req "inline" = Some "true" in
  let target = Entry.Task id in
  let limit, max_bytes, before = page_params req in
  let limit = Option.value limit ~default:Bundle.log_items and max_bytes = Option.value max_bytes ~default:Bundle.log_bytes in
  let items = timeline_items store id in
  let page, total, earlier = timeline_page_keyed ~limit ~max_bytes ?before items in
  let lines ids = List.map (fun i -> V1.Bundle.line_of_view (view snap i)) (first Bundle.list_lines ids) in
  let prerequisites = List.filter (State.mem st) (List.map fst (State.prereqs st id)) in
  let dependents = Id.Set.elements (State.dependents st id) in
  let children = Id.Set.elements (State.children st id) in
  let ancestors_all = List.rev (State.ancestors st id) in
  (* The nearest ones, described nearest first while their descriptions
     fit, the rest by their line. *)
  let ancestors =
    let nearest = first Bundle.ancestor_titles (List.rev ancestors_all) in
    let rec describe budget = function
      | [] -> []
      | (v : Task_view.t) :: rest when String.length v.task.description <= budget ->
          { V1.Bundle.of_ = V1.Bundle.line_of_view v; description_ = Some v.task.description }
          :: describe (budget - String.length v.task.description) rest
      | rest -> List.map (fun v -> { V1.Bundle.of_ = V1.Bundle.line_of_view v; description_ = None }) rest
    in
    List.rev (describe Bundle.ancestor_bytes (List.map (view snap) nearest))
  in
  let paths = first Bundle.artifact_names (Store.artifacts_sized store target) in
  let budget = ref Bundle.inline_bytes in
  let artifacts =
    List.map
      (fun (path, size) ->
        let content =
          if (not inline) || size > max_inline || size > !budget then None
          else
            match Store.artifact store target path with
            | Some c when String.length c <= max_inline && String.length c <= !budget && Text.is_valid_utf8 c ->
                budget := !budget - String.length c;
                Some c
            | _ -> None
        in
        (Artifact_path.to_string path, content))
      paths
  in
  let b0 =
    {
      V1.Bundle.task = V1.Bundle.task_of_view (view snap id);
      ancestors;
      ancestors_total = List.length ancestors_all;
      prerequisites = lines prerequisites;
      prerequisites_total = List.length prerequisites;
      dependents = lines dependents;
      dependents_total = List.length dependents;
      children = lines children;
      children_total = List.length children;
      timeline = [];
      timeline_total = total;
      timeline_earlier = earlier;
      timeline_pinned = [];
      artifacts = List.map (fun (p, _) -> (p, None)) artifacts;
      artifacts_total = List.length (Store.artifacts_sized store target);
    }
  in
  (* Sizes: the rest once, each item and content once (a comma each). *)
  let size j = String.length (Yojson.Safe.to_string j) in
  (* With room for a cursor and the pinned section's own key. *)
  let base = size (V1.Bundle.to_json { b0 with timeline_earlier = Some (String.make 64 'k') }) + 64 in
  let item_size = Hashtbl.create 64 in
  let of_item (k, it) =
    match Hashtbl.find_opt item_size k with
    | Some n -> n
    | None ->
        let n = size (Timeline.to_json it) + 1 in
        Hashtbl.replace item_size k n;
        n
  in
  let content_size = function Some c -> size (`String c) + String.length {|,"content":|} | None -> 0 in
  let keyed_pinned page_earlier =
    (* As [pinned], keyed: the items older than the page kept for their
       weight, by the page's first cursor. *)
    pinned_keyed store id items ~from_cursor:page_earlier
  in
  let sum l = List.fold_left (fun a x -> a + of_item x) 0 l in
  let contents a = List.fold_left (fun n (_, c) -> n + content_size c) 0 a in
  (* The page's cursor: none when it starts at the log's first item. *)
  let earlier_of = function
    | [] -> earlier
    | (k, _) :: _ -> ( match items with (k0, _) :: _ when k0 = k -> None | _ -> Some k)
  in
  let rec cut_log page =
    let earlier = earlier_of page in
    let pinned = keyed_pinned earlier in
    let n = base + sum page + sum pinned + contents artifacts in
    if n > max_bundle && List.length page > 1 then cut_log (List.tl page) else (page, earlier, pinned, n)
  in
  let page, earlier, pinned, n = cut_log page in
  let rec cut_artifacts arts n =
    if n <= max_bundle then (arts, n)
    else
      match List.rev (List.filter (fun (_, c) -> c <> None) arts) with
      | [] -> (arts, n)
      | (p, c) :: _ -> cut_artifacts (List.map (fun (q, d) -> if q = p then (q, None) else (q, d)) arts) (n - content_size c)
  in
  let artifacts, n = cut_artifacts artifacts n in
  let result = { b0 with timeline = List.map snd page; timeline_earlier = earlier; timeline_pinned = List.map snd pinned; artifacts } in
  (* The count chose what to cut; the bound is on the bytes that go out:
     the encoded bundle measured once, before it is sent. *)
  let n = if n > max_bundle then n else size (V1.Bundle.to_json result) in
  if n > max_bundle then begin
    let sections =
      [
        ("the task", size (V1.Bundle.to_json { b0 with ancestors = []; prerequisites = []; dependents = []; children = []; artifacts = [] }));
        ("the enclosing tasks", size (`List (List.map (fun a -> V1.Bundle.line_to_json a.V1.Bundle.of_) ancestors)) + List.fold_left (fun n a -> n + Option.fold ~none:0 ~some:String.length a.V1.Bundle.description_) 0 ancestors);
        ("the lists", size (`List (List.map V1.Bundle.line_to_json (b0.prerequisites @ b0.dependents @ b0.children))));
        ("the log", sum page + sum pinned);
      ]
    in
    let name, largest = List.fold_left (fun (a, x) (b, y) -> if y > x then (b, y) else (a, x)) ("", 0) sections in
    fail
      (Api_error.make 500 "bundle_too_large"
         (Printf.sprintf "the bounded bundle does not fit in %s: %s is the largest section (%s)" (Sizes.kib max_bundle) name (Sizes.kib largest)))
  end
  else result

(* ---------- Handlers ---------- *)

let task_action t (req : request) caller ~role project store id action =
  let ctx = op_ctx t ~kind:(Caller.actor_kind req caller) (Caller.handle caller) project in
  let bool k j = J.default k J.get_bool false j in
  (* Every body through decode_body: a malformed one is the request's 400. *)
  let body f = decode_body req f in
  (* A verdict's message, said with it (below). *)
  let message = ref "" in
  let op =
    match (action, req.meth) with
    | "move", `POST -> Op.Move { task = id; parent = body (J.opt_field "parent" J.get_id) }
    | "start", `POST -> Op.Start id
    | "release", `POST -> Op.Release id
    | "assign", `POST ->
        let owner, steal = body (fun j -> (J.default "owner" J.get_handle (Caller.handle caller) j, bool "steal" j)) in
        Op.Assign { task = id; owner; steal }
    | "claim", `POST -> Op.Claim { task = id; steal = body (bool "steal") }
    | "complete", `POST ->
        let force, reason = body (fun j -> (bool "force" j, optional_text "reason" j)) in
        Op.Complete { task = id; force; reason }
    | "reopen", `POST -> Op.Reopen { task = id; reason = body (required_text "reason") }
    | "cancel", `POST -> Op.Cancel { task = id; reason = body (required_text "reason") }
    | "review", `POST ->
        let verdict, said = body (fun j -> (J.req "verdict" J.get_string j, J.default "body" J.get_string "" j)) in
        message := said;
        let approve =
          match verdict with
          | "approve" -> true
          | "request_changes" -> false
          | v -> fail (Api_error.bad_request ~field:"verdict" ("approve or request_changes, not " ^ v))
        in
        Op.Review { task = id; approve }
    | ("give_up" | "lift"), `POST ->
        (* O15, O16: a person's (core refuses an agent). Which person: the
           one behind the task's owner (its sponsor, for an agent's task;
           the owner, for a person's), or a project admin. *)
        let me = Caller.handle caller in
        let owner = match State.find (Store.snapshot store).state id with Some x -> x.owner | None -> me in
        let behind = match Registry.sponsor t.registry owner with Some s -> s | None -> owner in
        if (not (Handle.equal behind me)) && not (role = Role.Admin || Caller.server_admin caller) then
          fail
            (Api_error.forbidden
               "the person behind the task (its owner, or an agent's sponsor) or a project admin, to give its work up or lift a refusal");
        if action = "give_up" then Op.Give_up { task = id; reason = body (required_text "reason") } else Op.Lift id
    | "hosted", `POST ->
        (* O14: guarded by its own compare-and-sets, never by an etag, so
           that no caller takes one for the guard of a set_work. *)
        if if_match req <> None then
          fail (Api_error.bad_request "the host's value is guarded by its compare-and-sets, not by If-Match");
        Op.Host { task = id; updates = body Hosted_json.updates_of_json }
    | _ -> fail (Api_error.not_found "no such endpoint")
  in
  (* A verdict comes with a message saying it (and why), which tells the
     owner and the task's followers: in the same revision (84jyqfmf §3.3). *)
  let say =
    match op with
    | Op.Review { approve; _ } ->
        let body = String.trim !message in
        let head = if approve then "**Approved.**" else "**Changes requested.**" in
        Some (if body = "" then head else head ^ "\n\n" ^ body)
    | _ -> None
  in
  let result = Store.apply store ~ctx ?if_match:(if_match req) ?say op in
  write_response t project store id result

let log_target store pid seg =
  match seg with
  | [ "project" ] -> Entry.Project
  | [ "tasks"; id ] ->
      let id = parse_id id in
      ignore (task_or_404 (Store.snapshot store) id);
      Entry.Task id
  | _ -> fail (Api_error.not_found ("no such endpoint in project " ^ pid))

(* An artifact's path from the route's raw segments (ydc9why4): each
   percent-decoded once, exactly (a malformed escape, or one decoding to
   '/', refused), joined with '/', then checked: the strict rule for a
   write ([fresh]), what is stored for a read or a removal. *)
let decoded_path segs =
  List.fold_right
    (fun seg acc ->
      match (Artifact_path.decode_segment seg, acc) with
      | Ok s, Ok l -> Ok (s :: l)
      | Error e, _ | _, Error e -> Error e)
    segs (Ok [])
  |> function
  | Ok l -> String.concat "/" l
  | Error e -> fail (Api_error.bad_request ("artifact path: " ^ e))

let checked = function Ok p -> p | Error e -> fail (Api_error.bad_request ("artifact path: " ^ e))
let fresh_path segs = checked (Artifact_path.Fresh.of_string (decoded_path segs))
let stored_path segs = checked (Artifact_path.stored (decoded_path segs))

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
      json (J.list Entry_json.logged_to_json (Store.entries store (log_target store pid prefix)))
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
      let via_host = Caller.via_host req caller in
      (* With the new entry's key in its log (SPEC §9.2). *)
      (match Store.post ~choices ~resolves ~via_host store ~actor:(Caller.handle caller) ~now:(Store.now ()) target kind body with
      | Error e -> revision_response t p (Error e)
      | Ok (r, posted) ->
          revision_response
            ~extra:(fun _ ->
              J.
                [
                  "entry" @: string (Entry.Key.to_string posted.key);
                  (match posted.asks with Some on -> "asks" @: list handle (Handle.Set.elements on) | None -> None);
                ])
            t p (Ok r))
  | `GET, [ "artifacts" ] ->
      let _, _, store = read () in
      json (J.list (fun p -> J.string (Artifact_path.to_string p)) (Store.artifacts store (log_target store pid prefix)))
  | `GET, "artifacts" :: (_ :: _ as path) -> (
      let _, _, store = read () in
      match Store.artifact store (log_target store pid prefix) (stored_path path) with
      | Some content ->
          (* Bytes anyone with post rights chose (an agent included), from
             the page's own origin: downloaded, never rendered here. *)
          {
            status = 200;
            headers =
              [
                ("content-type", "application/octet-stream");
                ("content-disposition", "attachment");
                ("content-security-policy", "default-src 'none'; sandbox");
              ];
            body = content;
          }
      | None -> error_response (Api_error.not_found "no such artifact"))
  | (`PUT | `DELETE), "artifacts" :: (_ :: _ as path) ->
      let p, _, store = write () in
      let target = log_target store pid prefix in
      if req.meth = `PUT then Auth.charge t caller ~bytes:(String.length req.body) ();
      revision_response t p
        (let kind = Caller.actor_kind req caller in
         if req.meth = `PUT then Store.put_artifact ~kind store ~actor:(Caller.handle caller) target (fresh_path path) req.body
         else Store.remove_artifact ~kind store ~actor:(Caller.handle caller) target (stored_path path))
  | _ -> error_response (Api_error.not_found "no such endpoint")

(* Writes with an Idempotency-Key header (§9.2): a repeat of the same
   request gets the first response, marked with Idempotent-Replayed; the
   same key with another request is refused. Server errors are not
   recorded. *)

let handle t (req : request) caller pid rest =
  let read () = project_for t caller pid ~required:Role.Viewer in
  let write () = project_for t caller pid ~required:Role.Member in
  let ctx (project : Registry.project) = op_ctx t ~kind:(Caller.actor_kind req caller) (Caller.handle caller) project in
  match (req.meth, rest) with
  (* C1's wipe (80f2dfbq, 7b1b): every task's typed value emptied, for a
     switch after going back. A project admin's, refused while any member
     of the project holds an agent host's lease (the hosts stopped), and
     never an agent's (a person's decision, as O15 and O16): one commit,
     with a note on the project. *)
  | `POST, [ "hosted"; "wipe" ] ->
      let p, _, store = project_for t caller pid ~required:Role.Admin in
      if Caller.kind caller <> Principal.Human then
        fail (Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "not_a_person") ] "the typed values' wipe is a person's");
      (* Every agent host of the project stopped: one running through the
         wipe would mark again under the rules being left. *)
      let now = Unix.gettimeofday () in
      let running =
        List.filter_map
          (fun (h, (l : Lease.lease)) ->
            if Handle.Map.mem h p.members && Lease.online l ~now then Some (Printf.sprintf "%s's on %s" (Handle.to_string h) l.host) else None)
          (Lease.bindings t.leases)
      in
      if running <> [] then
        fail
          (conflict ~reason:"hosts_running" ~details:[ ("hosts", J.list J.string running) ]
             (Printf.sprintf "agent hosts are running (%s): stop them first" (String.concat "; " running)));
      let own =
        match Store.wipe_hosted store ~ctx:(ctx p) with
        | Ok (pending, own) ->
            Publish.process t p (pending @ Option.to_list own);
            own
        | Error e -> fail (store_error e)
      in
      (* How many: the task files its revision wrote (none: no revision). *)
      let wiped =
        match own with
        | None -> 0
        | Some r -> List.length (List.filter (fun path -> match Layout.classify path with Layout.Task_file _ -> true | _ -> false) r.paths)
      in
      json (J.obj J.[ "wiped" @: int wiped ])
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
      let c = decode_body req Request.create_of_json in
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
        | Some _ when role = Role.Admin || (Caller.server_admin caller) -> c
        | Some _ -> fail (Api_error.forbidden "a project admin, to choose a task's reviewers")
      in
      Auth.charge t caller ~tasks:1 ();
      let result = Store.apply store ~ctx:(ctx p) (Op.Create { id; task = c }) in
      (match request_fault ~task:id ~supplied:(fun _ -> true) result with Some e -> fail e | None -> ());
      write_response t p store id result
  | `GET, [ "tasks"; id ] ->
      let _, _, store = read () in
      let snap = Store.snapshot store in
      task_response snap (task_or_404 snap (parse_id id))
  | `PATCH, [ "tasks"; id ] ->
      let p, role, store = write () in
      let id = parse_id id in
      let patch = decode_body req Request.patch_of_json in
      if patch.reviewers <> None && not (role = Role.Admin || (Caller.server_admin caller)) then
        fail (Api_error.forbidden "a project admin, to change a task's reviewers");
      let result = Store.apply store ~ctx:(ctx p) ?if_match:(if_match req) (Op.Edit { task = id; patch }) in
      (match request_fault ~task:id ~supplied:(patch_supplies patch) result with Some e -> fail e | None -> ());
      write_response t p store id result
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
      if query req "bounded" = Some "true" then json (V1.Bundle.to_json (bundle req store id))
      else json (Context.to_json (context req store id))
  | `GET, [ "tasks"; id; "timeline" ] ->
      let _, _, store = read () in
      let id = task_or_404 (Store.snapshot store) (parse_id id) in
      let limit, max_bytes, before = page_params req in
      let page, _, _ = timeline_page ?limit ?max_bytes ?before (timeline_items store id) in
      json (J.list Timeline.to_json page)
  | `POST, [ "tasks"; id; action ] ->
      let p, role, store = write () in
      task_action t req caller ~role p store (task_or_404 (Store.snapshot store) (parse_id id)) action
  | _ -> error_response (Api_error.not_found "no such endpoint")
