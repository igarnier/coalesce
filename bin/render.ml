(* Human-readable output. *)

open Coalesce_core
open Coalesce_api
open V1

let id = Id.to_string
let short_status (v : Task_view.t) =
  let eff = Eff.to_string v.effective_status in
  match v.readiness with Some r when r <> "ready" -> eff ^ "/" ^ r | _ -> eff

let task_line (v : Task_view.t) =
  Printf.sprintf "%s  %-20s %s  %-10s %s" (id v.task.id) (short_status v)
    (Task.priority_to_string v.task.priority)
    (Handle.to_string v.task.owner) v.task.title

let tasks l = List.iter (fun v -> print_endline (task_line v)) l

(** Print tasks as a forest, following parents present in the list. *)
let tree (l : Task_view.t list) =
  let by_id = Hashtbl.create 64 in
  List.iter (fun (v : Task_view.t) -> Hashtbl.replace by_id v.task.id v) l;
  let roots =
    List.filter
      (fun (v : Task_view.t) ->
        match v.task.parent with Some p -> not (Hashtbl.mem by_id p) | None -> true)
      l
  in
  let rec go indent (v : Task_view.t) =
    Printf.printf "%s%s  %-20s %s %s\n" indent (id v.task.id) (short_status v)
      (Handle.to_string v.task.owner) v.task.title;
    List.iter
      (fun c -> match Hashtbl.find_opt by_id c with Some cv -> go (indent ^ "  ") cv | None -> ())
      v.children
  in
  List.iter (go "") roots

let show (v : Task_view.t) =
  let t = v.task in
  let p k s = Printf.printf "%-14s %s\n" (k ^ ":") s in
  let ids l = String.concat ", " (List.map id l) in
  p "id" (id t.id);
  p "title" t.title;
  p "status"
    (Printf.sprintf "%s (stored: %s)%s" (Eff.to_string v.effective_status) (Task.status_to_string t.status)
       (match v.readiness with Some r -> ", " ^ r | None -> ""));
  p "owner" (Handle.to_string t.owner);
  Option.iter (fun x -> p "parent" (id x)) t.parent;
  if v.prerequisites <> [] then
    p "prerequisites" (String.concat ", " (List.map (fun (x, s) -> id x ^ " (" ^ s ^ ")") v.prerequisites));
  if v.dependents <> [] then p "dependents" (ids v.dependents);
  if v.children <> [] then p "children" (ids v.children);
  p "priority" (Task.priority_to_string t.priority);
  if not (Task.String_set.is_empty t.labels) then
    p "labels" (String.concat ", " (Task.String_set.elements t.labels));
  Option.iter (fun d -> p "due" (Date.to_string d)) t.due;
  if not (Handle.Set.is_empty t.watchers) then
    p "watchers" (String.concat ", " (List.map Handle.to_string (Handle.Set.elements t.watchers)));
  List.iter (fun (l : Task.link) -> p ("link " ^ Task.link_rel_to_string l.rel) l.target) t.links;
  Task.String_map.iter (fun k x -> p k x) t.fields;
  p "created" (Timestamp.to_string t.created_at ^ " by " ^ Handle.to_string t.created_by);
  Option.iter
    (fun (c : Task.closure) -> p "closed" (Timestamp.to_string c.at ^ " by " ^ Handle.to_string c.by))
    t.closed;
  Option.iter (p "close reason") t.close_reason;
  if not (Id.Set.is_empty t.forced_over) then p "forced over" (ids (Id.Set.elements t.forced_over));
  Option.iter
    (fun (w : Task.waiting) ->
      p "waiting on"
        (Printf.sprintf "%s (question by %s, %s%s)"
           (String.concat ", " (List.map Handle.to_string (Handle.Set.elements (Task.waiting_for w))))
           (Handle.to_string w.by) (Timestamp.to_string w.since)
           (match w.turn with Task.On -> "" | Task.By -> ", replied")))
    t.waiting;
  print_newline ();
  print_endline t.description;
  Option.iter (fun a -> print_endline "\nAcceptance criteria:\n"; print_endline a) t.acceptance

let entry (e : Entry.t) =
  Printf.printf "--- %s %s (%s)\n%s\n\n" (Timestamp.to_string e.at) (Handle.to_string e.author)
    (Entry.kind_to_string e.kind) e.body

let timeline_item = function
  | Timeline.Entry e -> entry e
  | Timeline.Revision r ->
      Printf.printf "--- %s %s: %s\n\n" (Timestamp.to_string r.at) r.actor r.summary

(** The context bundle as one markdown document (SPEC §5.3). *)
let context (c : Context.t) =
  let t = c.task.task in
  Printf.printf "# %s (%s)\n\n" t.title (id t.id);
  Printf.printf "- Status: %s%s\n- Owner: %s\n- Priority: %s\n" (Eff.to_string c.task.effective_status)
    (match c.task.readiness with Some r -> " (" ^ r ^ ")" | None -> "")
    (Handle.to_string t.owner) (Task.priority_to_string t.priority);
  print_endline "";
  print_endline t.description;
  Option.iter (fun a -> Printf.printf "\n## Acceptance criteria\n\n%s\n" a) t.acceptance;
  if c.ancestors <> [] then begin
    print_endline "\n## Context: enclosing tasks, from the root\n";
    List.iter
      (fun (v : Task_view.t) -> Printf.printf "### %s (%s)\n\n%s\n\n" v.task.title (id v.task.id) v.task.description)
      c.ancestors
  end;
  let section title l =
    if l <> [] then begin
      Printf.printf "\n## %s\n\n" title;
      List.iter (fun v -> Printf.printf "- %s\n" (task_line v)) l
    end
  in
  section "Prerequisites" c.prerequisites;
  section "Dependents" c.dependents;
  section "Subtasks" c.children;
  if c.timeline <> [] then begin
    print_endline "\n## Timeline\n";
    List.iter timeline_item c.timeline
  end;
  if c.artifacts <> [] then begin
    print_endline "\n## Artifacts\n";
    List.iter
      (fun (path, content) ->
        match content with
        | None -> Printf.printf "- %s\n" path
        | Some s -> Printf.printf "### %s\n\n```\n%s\n```\n\n" path (Text.normalize_body s))
      c.artifacts
  end

let notification (n : Notification.t) = Printf.printf "%s  %-16s %s  %s\n" n.id n.kind n.project n.message
