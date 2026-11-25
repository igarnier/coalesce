(* The task tree of a project (SPEC §10.2): every task with its effective
   status and readiness, filtered by text, owner, label, status and
   readiness. Pure: the tasks come from GET /projects/{p}/tasks (app.ml).

   A task is shown if it matches the filters, or if one of its descendants
   does; ancestors shown only for context are dimmed. The rows are a flat
   list (indented by depth) computed in [update], and a row record is
   reused when nothing in it changed, so that [Dom.memo] skips its DOM.

   Siblings follow the dependencies (a topological order): when a task in
   one sibling's subtree depends on a task in another's, the latter comes
   first, so that reading top-down follows a feasible schedule. Otherwise,
   and within a cycle, the server's order: priority, then id. *)

open Coalesce_core
open Coalesce_api

type filter = {
  text : string;  (** substring of the title, or id prefix; case-insensitive *)
  owner : string;  (** "" = any *)
  label : string;
  status : string;  (** effective status, "open" (not terminal), or "" *)
  readiness : string;
}

let default_filter = { text = ""; owner = ""; label = ""; status = "open"; readiness = "" }

type toggle = No_children | Expanded | Collapsed

type row = {
  project : string;
  view : V1.Task_view.t;
  depth : int;
  toggle : toggle;
  dim : bool;  (** shown for context only: does not match the filters *)
  offline : bool;  (** in progress, by an agent whose host is not running *)
}

type t = {
  project : string;
  tasks : V1.Task_view.t list;  (** as the server sorts them: priority, then id *)
  filter : filter;
  collapsed : Id.Set.t;
  owners : string list;  (** for the owner filter *)
  labels : string list;
  rows : row list;  (** derived from the fields above *)
  matching : int;
  cache : row Id.Map.t;  (** rows of the previous computation, by id *)
  offline : Handle.Set.t;  (** agents whose host is not running (§9.2, presence) *)
}

type field = Text | Owner | Label | Status | Readiness

type msg =
  | Set_filter of field * string
  | Clear_filters
  | Toggle of Id.t
  | Expand_all
  | Collapse_all

(* ---------- Rows ---------- *)

let lowercase = String.lowercase_ascii

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  n = 0 || go 0

let matches f (v : V1.Task_view.t) =
  let t = v.task in
  (f.text = ""
  || contains ~sub:(lowercase f.text) (lowercase t.title)
  || String.starts_with ~prefix:(lowercase f.text) (Id.to_string t.id))
  && (f.owner = "" || Handle.to_string t.owner = f.owner)
  && (f.label = "" || Task.String_set.mem f.label t.labels)
  && (match f.status with
     | "" -> true
     | "open" -> not (Eff.is_terminal v.effective_status)
     | s -> Eff.to_string v.effective_status = s)
  && (f.readiness = "" || Option.map V1.Task_view.readiness_to_string v.readiness = Some f.readiness)

let same_row (a : row) (b : row) =
  a.view == b.view && a.depth = b.depth && a.toggle = b.toggle && a.dim = b.dim && a.project = b.project
  && a.offline = b.offline

(** [order ~by_id] sorts each group of siblings topologically (see the
    top): each dependency [u] on [p] is a constraint between the two
    children of their deepest common ancestor (or two roots) that contain
    them, the one containing [p] first; none when one contains the other.
    Stable: among what is free to come next, the earliest in [l]. *)
let order ~by_id =
  let chain id =
    (* From the topmost ancestor down to [id]. *)
    let rec up id acc =
      match Hashtbl.find_opt by_id id with
      | Some (v : V1.Task_view.t) -> (
          match v.task.parent with Some p when Hashtbl.mem by_id p -> up p (id :: acc) | _ -> id :: acc)
      | None -> acc
    in
    up id []
  in
  let group = function Some p -> Id.to_string p | None -> "" in
  let constraints = Hashtbl.create 64 in
  Hashtbl.iter
    (fun _ (v : V1.Task_view.t) ->
      Id.Set.iter
        (fun p ->
          if Hashtbl.mem by_id p then
            let rec diverge parent a b =
              match (a, b) with
              | x :: xs, y :: ys when Id.equal x y -> diverge (Some x) xs ys
              | x :: _, y :: _ -> Some (parent, y, x)
              | _ -> None
            in
            match diverge None (chain v.task.id) (chain p) with
            | Some (g, first, later) ->
                let k = group g in
                Hashtbl.replace constraints k ((first, later) :: Option.value (Hashtbl.find_opt constraints k) ~default:[])
            | None -> ())
        v.task.depends_on)
    by_id;
  fun parent (l : V1.Task_view.t list) ->
    match Hashtbl.find_opt constraints (group parent) with
    | None -> l
    | Some cs ->
        let rec go remaining acc =
          match remaining with
          | [] -> List.rev acc
          | first :: _ ->
              let waiting (v : V1.Task_view.t) =
                List.exists
                  (fun (b, a) ->
                    Id.equal a v.task.id && List.exists (fun (r : V1.Task_view.t) -> Id.equal r.task.id b) remaining)
                  cs
              in
              (* A cycle leaves nothing free: the earliest, then. *)
              let next = match List.find_opt (fun v -> not (waiting v)) remaining with Some v -> v | None -> first in
              go (List.filter (fun v -> v != next) remaining) (next :: acc)
        in
        go l []

let compute_rows m =
  let by_id = Hashtbl.create 256 in
  List.iter (fun (v : V1.Task_view.t) -> Hashtbl.replace by_id v.task.id v) m.tasks;
  let children = Hashtbl.create 256 in
  let roots =
    List.fold_left
      (fun roots (v : V1.Task_view.t) ->
        match v.task.parent with
        | Some p when Hashtbl.mem by_id p ->
            Hashtbl.replace children p (v :: Option.value (Hashtbl.find_opt children p) ~default:[]);
            roots
        | _ -> v :: roots)
      [] m.tasks
  in
  let order = order ~by_id in
  let roots = order None (List.rev roots) in
  let ordered = Hashtbl.create 256 in
  let children_of id =
    match Hashtbl.find_opt ordered id with
    | Some l -> l
    | None ->
        let l = order (Some id) (List.rev (Option.value (Hashtbl.find_opt children id) ~default:[])) in
        Hashtbl.replace ordered id l;
        l
  in
  (* shown: matches, or has a shown descendant; memoised. *)
  let shown = Hashtbl.create 256 in
  let rec is_shown (v : V1.Task_view.t) =
    match Hashtbl.find_opt shown v.task.id with
    | Some b -> b
    | None ->
        let self = matches m.filter v in
        (* Evaluate every child, so that the table is complete. *)
        let below = List.fold_left (fun acc c -> is_shown c || acc) false (children_of v.task.id) in
        let b = self || below in
        Hashtbl.replace shown v.task.id b;
        b
  in
  List.iter (fun v -> ignore (is_shown v)) roots;
  let rows = ref [] in
  let cache = ref Id.Map.empty in
  let rec walk depth (v : V1.Task_view.t) =
    if Hashtbl.find shown v.task.id then begin
      let dim = not (matches m.filter v) in
      let kids = List.filter (fun (c : V1.Task_view.t) -> Hashtbl.find shown c.task.id) (children_of v.task.id) in
      let toggle =
        if kids = [] then No_children else if Id.Set.mem v.task.id m.collapsed then Collapsed else Expanded
      in
      let offline = (Task.status v.task) = Task.In_progress && Handle.Set.mem v.task.owner m.offline in
      let r = { project = m.project; view = v; depth; toggle; dim; offline } in
      let r = match Id.Map.find_opt v.task.id m.cache with Some o when same_row o r -> o | _ -> r in
      rows := r :: !rows;
      cache := Id.Map.add v.task.id r !cache;
      if toggle = Expanded then List.iter (walk (depth + 1)) kids
    end
  in
  List.iter (walk 0) roots;
  let matching = List.length (List.filter (matches m.filter) m.tasks) in
  { m with rows = List.rev !rows; matching; cache = !cache }

let set_tasks m tasks =
  let owners = List.sort_uniq compare (List.map (fun (v : V1.Task_view.t) -> Handle.to_string v.task.owner) tasks) in
  let labels =
    Task.String_set.elements
      (List.fold_left (fun s (v : V1.Task_view.t) -> Task.String_set.union s v.task.labels) Task.String_set.empty tasks)
  in
  compute_rows { m with tasks = Common.merge_views m.tasks tasks; owners; labels }

(** The agents now offline (presence): their tasks in progress say so. *)
let set_offline m offline = if Handle.Set.equal offline m.offline then m else compute_rows { m with offline }

let init ?(offline = Handle.Set.empty) ~project tasks =
  set_tasks
    {
      offline;
      project;
      tasks = [];
      filter = default_filter;
      collapsed = Id.Set.empty;
      owners = [];
      labels = [];
      rows = [];
      matching = 0;
      cache = Id.Map.empty;
    }
    tasks

let update m = function
  | Set_filter (field, v) ->
      let f = m.filter in
      let filter =
        match field with
        | Text -> { f with text = v }
        | Owner -> { f with owner = v }
        | Label -> { f with label = v }
        | Status -> { f with status = v }
        | Readiness -> { f with readiness = v }
      in
      compute_rows { m with filter }
  | Clear_filters -> compute_rows { m with filter = default_filter }
  | Toggle id ->
      let collapsed =
        if Id.Set.mem id m.collapsed then Id.Set.remove id m.collapsed else Id.Set.add id m.collapsed
      in
      compute_rows { m with collapsed }
  | Expand_all -> compute_rows { m with collapsed = Id.Set.empty }
  | Collapse_all ->
      let collapsed =
        List.fold_left
          (fun s (v : V1.Task_view.t) -> if v.leaf then s else Id.Set.add v.task.id s)
          Id.Set.empty m.tasks
      in
      compute_rows { m with collapsed }

(* ---------- View ---------- *)

(* One row. A top-level function, so that [Dom.memo] can recognise it. *)
let row_view (r : row) =
  let v = r.view and t = r.view.task in
  let id = Id.to_string t.id in
  let href = Common.task_href r.project t.id in
  Dom.elt "li" ~key:id
    ~a:
      [
        Dom.class_ ("row " ^ Common.status_class v.effective_status ^ if r.dim then " dim" else "");
        Dom.attr "data-id" id;
        Dom.style "padding-left" (Printf.sprintf "%.1fem" (0.4 +. (1.4 *. float_of_int r.depth)));
      ]
    [
      (match r.toggle with
      | No_children -> Dom.txt_span ~a:[ Dom.class_ "toggle" ] ""
      | Expanded | Collapsed ->
          Dom.elt "button"
            ~a:
              [
                Dom.class_ "toggle";
                Dom.type_button;
                Dom.attr "aria-expanded" (if r.toggle = Expanded then "true" else "false");
                Dom.onclick (fun _ -> Toggle t.id);
              ]
            [ Dom.text (if r.toggle = Expanded then "▾" else "▸") ]);
      Common.link ~cls:"id" href [ Dom.text id ];
      Common.link ~cls:"title" href [ Dom.line t.title ];
      Common.labels t;
      Common.waiting_badge v;
      Dom.elt "span" ~a:[ Dom.class_ "state" ]
        [ Common.status_badge v.effective_status; Common.readiness_badge v.readiness ];
      Dom.txt_span ~a:[ Dom.class_ "priority" ] (Common.priority t);
      (if r.offline then
         Dom.txt_span
           ~a:[ Dom.class_ "owner offline"; Dom.attr "title" "In progress by an agent whose host is not running" ]
           (Handle.to_string t.owner ^ " · offline")
       else Dom.txt_span ~a:[ Dom.class_ "owner" ] (Handle.to_string t.owner));
    ]

let select ~cls ~label value options f =
  Dom.elt "label"
    ~a:[ Dom.class_ cls ]
    [
      Dom.text label;
      Dom.elt "select"
        ~a:[ Dom.onchange f ]
        (List.map
           (fun (v, text) -> Dom.elt "option" ~a:[ Dom.value v; Dom.bool_prop "selected" (v = value) ] [ Dom.text text ])
           options);
    ]

let filters m =
  let f = m.filter in
  let any = ("", "any") in
  Dom.div
    ~a:[ Dom.class_ "filters" ]
    [
      Dom.input
        ~a:
          [
            Dom.class_ "filter-text";
            Dom.type_ "search";
            Dom.attr "placeholder" "Filter: title or id";
            Dom.value f.text;
            Dom.oninput (fun s -> Set_filter (Text, s));
          ]
        [];
      select ~cls:"filter-status" ~label:"Status " f.status
        (* Every effective status, from the type's own list (Eff.all), so
           that a new one is offered by construction (frpf4jfv). *)
        ([ ("open", "open"); ("", "any") ]
        @ List.map (fun s -> let v = Eff.to_string s in (v, String.map (function '_' -> ' ' | c -> c) v)) Eff.all)
        (fun s -> Set_filter (Status, s));
      select ~cls:"filter-readiness" ~label:"Readiness " f.readiness
        [ any; ("ready", "ready"); ("blocked", "blocked"); ("broken", "broken") ]
        (fun s -> Set_filter (Readiness, s));
      select ~cls:"filter-owner" ~label:"Owner " f.owner
        (any :: List.map (fun o -> (o, o)) m.owners)
        (fun s -> Set_filter (Owner, s));
      select ~cls:"filter-label" ~label:"Label " f.label
        (any :: List.map (fun l -> (l, l)) m.labels)
        (fun s -> Set_filter (Label, s));
      Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Clear_filters) ] [ Dom.text "Reset" ];
      Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Expand_all) ] [ Dom.text "Expand all" ];
      Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Collapse_all) ] [ Dom.text "Collapse all" ];
    ]

let summary m = Printf.sprintf "%d of %d tasks match" m.matching (List.length m.tasks)

let view m =
  Dom.div
    ~a:[ Dom.class_ "tree" ]
    [
      filters m;
      Dom.elt "p" ~a:[ Dom.class_ "summary" ] [ Dom.text (summary m) ];
      Dom.elt "ul" ~a:[ Dom.class_ "rows" ]
        (List.map (fun (r : row) -> Dom.memo ~key:(Id.to_string r.view.task.id) row_view r) m.rows);
    ]
