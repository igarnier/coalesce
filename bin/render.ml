(* Human-readable output. *)

open Coalesce_core
open Coalesce_api
open V1

(* Everything printed goes through Shown (n230e9a9): text from the board
   as [inline] (one line) or [framed] (a body, each line marked), the
   program's own as [literal]; [out] is the only printer. *)
module S = Shown

let out t = print_string (S.to_string t)
let ( ^ ) = S.( ^ )
let l = S.literal
let i = S.inline
let nl = l "\n"
let id x = l (Id.to_string x)
let handle h = l (Handle.to_string h)
let ts x = l (Timestamp.to_string x)
let pad n t = let s = S.to_string t in if String.length s >= n then t else t ^ l (String.make (n - String.length s) ' ')

let short_status (v : Task_view.t) =
  let eff = Eff.to_string v.effective_status in
  if V1.Task_view.is_ready v.readiness then l eff
  else match v.readiness with Some r -> S.concat S.empty [ l eff; l "/"; i (V1.Task_view.readiness_to_string r) ] | None -> l eff

let task_line (v : Task_view.t) =
  (* As "%s  %-20s %s  %-10s %s". *)
  S.concat S.empty
    [ id v.task.id; l "  "; pad 20 (short_status v); l " "; l (Task.priority_to_string v.task.priority); l "  "; pad 10 (handle v.task.owner); l " "; i v.task.title ]

let tasks ls = List.iter (fun v -> out (task_line v ^ nl)) ls

(** Print tasks as a forest, following parents present in the list. *)
let tree (ls : Task_view.t list) =
  let by_id = Hashtbl.create 64 in
  List.iter (fun (v : Task_view.t) -> Hashtbl.replace by_id v.task.id v) ls;
  let roots =
    List.filter
      (fun (v : Task_view.t) ->
        match v.task.parent with Some p -> not (Hashtbl.mem by_id p) | None -> true)
      ls
  in
  let rec go indent (v : Task_view.t) =
    (* As "%s%s  %-20s %s %s". *)
    out (S.concat S.empty [ l indent; id v.task.id; l "  "; pad 20 (short_status v); l " "; handle v.task.owner; l " "; i v.task.title; nl ]);
    List.iter
      (fun c -> match Hashtbl.find_opt by_id c with Some cv -> go (Stdlib.( ^ ) indent "  ") cv | None -> ())
      v.children
  in
  List.iter (go "") roots

let show (v : Task_view.t) =
  let t = v.task in
  let p k s = out (pad 14 (l (String.concat "" [ k; ":" ])) ^ l " " ^ s ^ nl) in
  let ids xs = S.concat (l ", ") (List.map id xs) in
  p "id" (id t.id);
  p "title" (i t.title);
  p "status"
    (l (Printf.sprintf "%s (stored: %s)" (Eff.to_string v.effective_status) (Task.status_to_string (Task.status t)))
    ^ match v.readiness with Some r -> l ", " ^ i (Task_view.readiness_to_string r) | None -> S.empty);
  p "owner" (handle t.owner);
  Option.iter (fun x -> p "parent" (id x)) t.parent;
  if v.prerequisites <> [] then
    p "prerequisites" (S.concat (l ", ") (List.map (fun (x, st) -> id x ^ l " (" ^ i st ^ l ")") v.prerequisites));
  if v.dependents <> [] then p "dependents" (ids v.dependents);
  if v.children <> [] then p "children" (ids v.children);
  p "priority" (l (Task.priority_to_string t.priority));
  if not (Task.String_set.is_empty t.labels) then
    p "labels" (S.concat (l ", ") (List.map i (Task.String_set.elements t.labels)));
  Option.iter (fun d -> p "due" (l (Date.to_string d))) t.due;
  if not (Handle.Set.is_empty t.watchers) then
    p "watchers" (S.concat (l ", ") (List.map handle (Handle.Set.elements t.watchers)));
  List.iter (fun (lk : Task.link) -> p (String.concat "" [ "link "; Task.link_rel_to_string lk.rel ]) (i lk.target)) t.links;
  Task.String_map.iter (fun k x -> out (pad 14 (i k ^ l ":") ^ l " " ^ i x ^ nl)) t.fields;
  p "created" (ts t.created_at ^ l " by " ^ handle t.created_by);
  Option.iter (fun (c : Task.closure) -> p "closed" (ts c.at ^ l " by " ^ handle c.by)) (Task.closed t);
  Option.iter (fun r -> p "close reason" (i r)) (Task.close_reason t);
  if not (Id.Set.is_empty (Task.forced_over t)) then p "forced over" (ids (Id.Set.elements (Task.forced_over t)));
  Option.iter
    (fun (w : Task.waiting) ->
      p "waiting on"
        (S.concat (l ", ") (List.map handle (Handle.Set.elements (Task.waiting_for w)))
        ^ l " (question by " ^ handle w.by ^ l ", " ^ ts w.since
        ^ l (match w.turn with Task.On -> ")" | Task.By -> ", replied)")))
    t.waiting;
  out (nl ^ S.framed t.description ^ nl);
  Option.iter (fun a -> out (l "\nAcceptance criteria:\n\n" ^ S.framed a ^ nl)) t.acceptance

let entry (e : Entry.t) =
  out (l "--- " ^ ts e.at ^ l " " ^ handle e.author ^ l (if e.via_host then " (its agent host)" else "") ^ l " (" ^ l (Entry.kind_to_string e.kind) ^ l ")\n" ^ S.framed e.body ^ l "\n\n")

let timeline_item = function
  | Timeline.Entry e -> entry e
  | Timeline.Revision r ->
      out (l "--- " ^ ts r.at ^ l " " ^ i r.actor ^ l ": " ^ i r.summary ^ l "\n");
      (* Its reason, its author's words, framed as an entry's body is
         (ba0yx3ht). *)
      Option.iter (fun reason -> out (S.framed reason ^ l "\n")) r.reason;
      out (l "\n")

(** The context bundle as one markdown document (SPEC §5.3). *)
let context (c : Context.t) =
  let t = c.task.task in
  out (l "# " ^ i t.title ^ l " (" ^ id t.id ^ l ")\n\n");
  out
    (l "- Status: " ^ l (Eff.to_string c.task.effective_status)
    ^ (match c.task.readiness with Some r -> l " (" ^ i (Task_view.readiness_to_string r) ^ l ")" | None -> S.empty)
    ^ l "\n- Owner: " ^ handle t.owner ^ l "\n- Priority: " ^ l (Task.priority_to_string t.priority) ^ l "\n\n");
  out (S.framed t.description ^ nl);
  Option.iter (fun a -> out (l "\n## Acceptance criteria\n\n" ^ S.framed a ^ nl)) t.acceptance;
  if c.ancestors <> [] then begin
    out (l "\n## Context: enclosing tasks, from the root\n\n");
    List.iter
      (fun (v : Task_view.t) -> out (l "### " ^ i v.task.title ^ l " (" ^ id v.task.id ^ l ")\n\n" ^ S.framed v.task.description ^ l "\n\n"))
      c.ancestors
  end;
  let section title ls =
    if ls <> [] then begin
      out (l (String.concat "" [ "\n## "; title; "\n\n" ]));
      List.iter (fun v -> out (l "- " ^ task_line v ^ nl)) ls
    end
  in
  section "Prerequisites" c.prerequisites;
  section "Dependents" c.dependents;
  section "Subtasks" c.children;
  if c.timeline <> [] then begin
    out (l "\n## Timeline\n\n");
    List.iter timeline_item c.timeline
  end;
  if c.artifacts <> [] then begin
    out (l "\n## Artifacts\n\n");
    List.iter
      (fun (path, content) ->
        match content with
        | None -> out (l "- " ^ i path ^ nl)
        | Some s -> out (l "### " ^ i path ^ l "\n\n" ^ S.framed (Text.normalize_body s) ^ l "\n\n"))
      c.artifacts
  end

let notification (n : Notification.t) =
  (* As "%s  %-16s %s  %s". *)
  out (S.concat S.empty [ i n.id; l "  "; pad 16 (i (Notification.kind_to_string n.kind)); l " "; i n.project; l "  "; i n.message; nl ])
