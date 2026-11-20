(* The ready view (SPEC §10.2): the ready leaves of a project, the caller's
   by default (like `coalesce ready`), or everyone's. Rows are those of the
   tree, reused when unchanged. Pure; app.ml fetches and refreshes it. *)

open Coalesce_core
open Coalesce_api

type t = { project : string; all : bool; tasks : V1.Task_view.t list; rows : Tree.row list }

let query ~me ~all = ("readiness", "ready") :: (if all then [] else [ ("owner", Handle.to_string me) ])

let set m tasks =
  let tasks = Common.merge_views m.tasks tasks in
  let old = List.fold_left (fun acc (r : Tree.row) -> Id.Map.add r.view.task.id r acc) Id.Map.empty m.rows in
  let rows =
    List.map
      (fun (v : V1.Task_view.t) ->
        match Id.Map.find_opt v.task.id old with
        | Some r when r.view == v -> r
        | _ -> { Tree.project = m.project; view = v; depth = 0; toggle = No_children; dim = false; offline = false })
      tasks
  in
  { m with tasks; rows }

let init ~project ~all tasks = set { project; all; tasks = []; rows = [] } tasks

(* [on_row] maps the row messages (rows here have no toggle, so none
   arises in practice). *)
let view ~scope ~on_row m =
  Vdom.div
    ~a:[ Vdom.class_ "ready" ]
    [
      Vdom.elt "h2"
        [
          Vdom.text (if m.all then "Ready tasks" else "My ready tasks");
          Vdom.elt "button"
            ~a:[ Vdom.type_button; Vdom.class_ "scope"; Vdom.onclick (fun _ -> scope (not m.all)) ]
            [ Vdom.text (if m.all then "Only mine" else "Everyone's") ];
        ];
      (match m.rows with
      | [] -> Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text "Nothing is ready." ]
      | rows ->
          Vdom.map on_row
            (Vdom.elt "ul" ~a:[ Vdom.class_ "rows" ]
               (List.map (fun (r : Tree.row) -> Vdom.memo ~key:(Id.to_string r.view.task.id) Tree.row_view r) rows)));
    ]
