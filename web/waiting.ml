(* "Waiting on you" (SPEC §5.1, §10.2): the open questions waiting on the
   caller, in every project of theirs. app.ml fetches each project's part
   (GET .../tasks?waiting_on=me), at sign-in and after revisions of that
   project. Pure. *)

open Coalesce_core
open Coalesce_api

(** Per project, in the order of the project list. *)
type t = (string * V1.Task_view.t list) list

let empty : t = []
let query ~me = [ ("waiting_on", Handle.to_string me) ]

(** Replace one project's part, keeping unchanged views physically equal. *)
let set (w : t) project views : t =
  let old = Option.value (List.assoc_opt project w) ~default:[] in
  let views = Common.merge_views old views in
  if List.mem_assoc project w then List.map (fun (p, l) -> if p = project then (p, views) else (p, l)) w
  else w @ [ (project, views) ]

let count (w : t) = List.fold_left (fun n (_, l) -> n + List.length l) 0 w

(* ---------- View ---------- *)

let row project (v : V1.Task_view.t) =
  let t = v.task in
  let href = Common.task_href project t.id in
  let by, since =
    match t.waiting with
    | Some w -> (Handle.to_string w.by ^ (if w.turn = Task.By then " (replied)" else ""), Common.time w.since)
    | None -> ("", "")
  in
  Dom.elt "li" ~key:(project ^ "/" ^ Id.to_string t.id)
    ~a:[ Dom.class_ "row waiting-row"; Dom.attr "data-id" (Id.to_string t.id) ]
    [
      Common.link ~cls:"id" href [ Dom.text (Id.to_string t.id) ];
      Common.link ~cls:"title" href [ Dom.line t.title ];
      Dom.txt_span ~a:[ Dom.class_ "owner" ] by;
      Dom.txt_span ~a:[ Dom.class_ "at" ] since;
    ]

(* Oldest question first: it has waited longest. *)
let since (v : V1.Task_view.t) = match v.task.waiting with Some w -> Timestamp.to_string w.since | None -> ""

(** By project, in the order of the project list ([name] gives a project's
    display name), oldest question first in each. *)
let view ?(name = fun p -> p) (w : t) =
  let groups = List.filter (fun (_, l) -> l <> []) w in
  Dom.div
    [
      Dom.elt "h2" [ Dom.text "Waiting on you" ];
      (match groups with
      | [] -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "No question is waiting on you." ]
      | groups ->
          Dom.div
            (Dom.elt "p" ~a:[ Dom.class_ "summary" ]
               [ Dom.text "Questions asked on these tasks wait for your answer: reply with a message on the task." ]
            :: List.map
                 (fun (p, l) ->
                   let l = List.sort (fun a b -> compare (since a) (since b)) l in
                   Dom.elt "section" ~key:p
                     ~a:[ Dom.class_ "waiting-project"; Dom.attr "data-project" p ]
                     [
                       Dom.elt "h3"
                         [
                           Common.link (Route.to_hash (Route.Tree p)) [ Dom.text (name p) ];
                           Dom.txt_span ~a:[ Dom.class_ "count waiting-count" ] (string_of_int (List.length l));
                         ];
                       Dom.elt "ul" ~a:[ Dom.class_ "rows" ] (List.map (row p) l);
                     ])
                 groups));
    ]
