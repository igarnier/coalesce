(* Helpers shared by the views: task representations kept physically equal
   when unchanged (so that [Vdom.memo] skips their rows), and small view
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
  Vdom.elt "a" ~a:((Vdom.attr "href" href :: if cls = "" then [] else [ Vdom.class_ cls ])) children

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
    if i >= n then List.rev (if start < n then Vdom.text (String.sub text start (n - start)) :: acc else acc)
    else if not (is_word_char text.[i]) then go acc start (i + 1)
    else
      let j = ref i in
      while !j < n && is_word_char text.[!j] do incr j done;
      let w = String.sub text i (!j - i) in
      match as_id w with
      | Some id ->
          let acc = if start < i then Vdom.text (String.sub text start (i - start)) :: acc else acc in
          go (link ~cls:"id-ref" (task_href project id) [ Vdom.text w ] :: acc) !j !j
      | None -> go acc start !j
  in
  go [] 0 0

(** Class of an element showing a task with effective status [s], e.g.
    ["st-done"]: the stylesheet strikes the titles of done tasks. *)
let status_class (s : Eff.t) = "st-" ^ Eff.to_string s

let status_badge (s : Eff.t) =
  let s = Eff.to_string s in
  Vdom.txt_span ~a:[ Vdom.class_ ("badge status-" ^ s) ] (String.map (function '_' -> ' ' | c -> c) s)

(** "waiting on ilias": whose turn it is in the task's open question (SPEC
    §5.1), unless the task is closed. *)
let waiting_badge (v : V1.Task_view.t) =
  match v.task.waiting with
  | Some w when not (Eff.is_terminal v.effective_status) ->
      Vdom.txt_span
        ~a:[ Vdom.class_ "badge waiting"; Vdom.attr "title" ("Question by " ^ Handle.to_string w.by) ]
        ("waiting on " ^ String.concat ", " (List.map Handle.to_string (Handle.Set.elements (Task.waiting_for w))))
  | _ -> Vdom.text ""

(** Readiness is extensible (SPEC §9.2): unknown values are shown verbatim. *)
let readiness_badge = function
  | None -> Vdom.text ""
  | Some r -> Vdom.txt_span ~a:[ Vdom.class_ ("badge readiness-" ^ r) ] r

let priority (t : Task.t) = Task.priority_to_string t.priority

let labels (t : Task.t) =
  Vdom.elt "span" ~a:[ Vdom.class_ "labels" ]
    (List.map (fun l -> Vdom.txt_span ~a:[ Vdom.class_ "label" ] l) (Task.String_set.elements t.labels))

(** "2026-11-11 15:37 UTC" from an RFC 3339 timestamp (UTC, SPEC §3.1). *)
let time ts =
  let s = Timestamp.to_string ts in
  if String.length s >= 16 then String.sub s 0 10 ^ " " ^ String.sub s 11 5 ^ " UTC" else s

(** The Agents area's tabs (SPEC §10.2): what the agents do, their
    profiles, the principals; [current] is the one shown. *)
let agents_tabs current =
  let tab route label =
    let cls = if current = route then "tab current" else "tab" in
    link ~cls (Route.to_hash route) [ Vdom.text label ]
  in
  Vdom.elt "nav"
    ~a:[ Vdom.class_ "tabs agents-tabs" ]
    [ tab Route.Agents "Activity"; tab Route.Profiles "Profiles"; tab Route.Principals "Principals" ]

let error_line = function
  | None -> Vdom.text ""
  | Some e -> Vdom.elt "p" ~a:[ Vdom.class_ "error" ] [ Vdom.text e ]
