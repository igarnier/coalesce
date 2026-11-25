(* Helpers shared by the views: task representations kept physically equal
   when unchanged (so that [Dom.memo] skips their rows), and small view
   fragments (badges, links). Pure. *)

open Coalesce_core
open Coalesce_api

(* Structural equality of two views. Task.t holds sets and maps, which
   polymorphic equality does not compare reliably: use Task.equal for it. *)
let view_equal (a : V1.Task_view.t) (b : V1.Task_view.t) =
  a == b || (Task.equal a.task b.task && { a with task = b.task } = b)

(** [fresh] as received from the server, reusing the views of [old] that did
    not change. *)
let merge_views (old : V1.Task_view.t list) (fresh : V1.Task_view.t list) =
  let index = List.fold_left (fun m (v : V1.Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty old in
  List.map
    (fun (v : V1.Task_view.t) ->
      match Id.Map.find_opt v.task.id index with Some o when view_equal o v -> o | _ -> v)
    fresh

let merge_view (old : V1.Task_view.t option) (fresh : V1.Task_view.t) =
  match old with Some o when view_equal o fresh -> o | _ -> fresh

(* ---------- View fragments ---------- *)

let task_href project id = Route.to_hash (Route.Task (project, id))

let link ?(cls = "") href children =
  Dom.elt "a" ~a:((Dom.attr "href" href :: if cls = "" then [] else [ Dom.class_ cls ])) children

(** [text] with the task ids in it as links to their pages in [project]. An
    id is a word of exactly {!Id.length} id characters. Many English words
    are such words too ("strength"), so a word is taken for an id only if it
    holds a digit or is in [known] (ids the page already knows exist). *)
let linkify ?(known = Id.Set.empty) project text =
  let n = String.length text in
  let is_word_char c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false in
  let as_id w =
    match Id.of_string w with
    | Ok i when String.exists (function '0' .. '9' -> true | _ -> false) w || Id.Set.mem i known -> Some i
    | _ -> None
  in
  (* Scan words; [start] is where the pending plain text begins. *)
  let rec go acc start i =
    if i >= n then List.rev (if start < n then Dom.text (String.sub text start (n - start)) :: acc else acc)
    else if not (is_word_char text.[i]) then go acc start (i + 1)
    else
      let j = ref i in
      while !j < n && is_word_char text.[!j] do incr j done;
      let w = String.sub text i (!j - i) in
      match as_id w with
      | Some id ->
          let acc = if start < i then Dom.text (String.sub text start (i - start)) :: acc else acc in
          go (link ~cls:"id-ref" (task_href project id) [ Dom.text w ] :: acc) !j !j
      | None -> go acc start !j
  in
  go [] 0 0

(** Class of an element showing a task with effective status [s], e.g.
    ["st-done"]: the stylesheet strikes the titles of done tasks. *)
let status_class (s : Eff.t) = "st-" ^ Eff.to_string s

let status_badge (s : Eff.t) =
  let s = Eff.to_string s in
  Dom.txt_span ~a:[ Dom.class_ ("badge status-" ^ s) ] (String.map (function '_' -> ' ' | c -> c) s)

(** "waiting on ilias": whose turn it is in the task's open question (SPEC
    §5.1), unless the task is closed. *)
let waiting_badge (v : V1.Task_view.t) =
  match v.task.waiting with
  | Some w when not (Eff.is_terminal v.effective_status) ->
      Dom.txt_span
        ~a:[ Dom.class_ "badge waiting"; Dom.attr "title" ("Question by " ^ Handle.to_string w.by) ]
        ("waiting on " ^ String.concat ", " (List.map Handle.to_string (Handle.Set.elements (Task.waiting_for w))))
  | _ -> Dom.text ""

(** Readiness is extensible (SPEC §9.2): unknown values are shown verbatim. *)
(* Shown by its text, a newer server's too. *)
let readiness_badge = function
  | None -> Dom.text ""
  | Some r ->
      let r = V1.Task_view.readiness_to_string r in
      Dom.txt_span ~a:[ Dom.class_ ("badge readiness-" ^ r) ] r

let priority (t : Task.t) = Task.priority_to_string t.priority

let labels (t : Task.t) =
  Dom.elt "span" ~a:[ Dom.class_ "labels" ]
    (List.map (fun l -> Dom.line_span ~a:[ Dom.class_ "label" ] l) (Task.String_set.elements t.labels))

(** "2026-11-11 15:37 UTC" from an RFC 3339 timestamp (UTC, SPEC §3.1). *)
let time ts =
  let s = Timestamp.to_string ts in
  if String.length s >= 16 then String.sub s 0 10 ^ " " ^ String.sub s 11 5 ^ " UTC" else s

(** The Agents area's tabs (SPEC §10.2): what the agents do, their
    profiles, the principals; [current] is the one shown. *)
let agents_tabs current =
  let tab route label =
    let cls = if current = route then "tab current" else "tab" in
    link ~cls (Route.to_hash route) [ Dom.text label ]
  in
  Dom.elt "nav"
    ~a:[ Dom.class_ "tabs agents-tabs" ]
    [ tab Route.Agents "Activity"; tab Route.Profiles "Profiles"; tab Route.Principals "Principals" ]

let error_line = function
  | None -> Dom.text ""
  | Some e -> Dom.elt "p" ~a:[ Dom.class_ "error" ] [ Dom.text e ]
