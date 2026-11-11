(* Spike (task yr0x6yak): an Elm-architecture task list on ocaml-vdom.

   Pure: no DOM access, so it is unit-tested natively (test/web). The
   browser entry point (main.ml) hands it to Vdom_blit.

   The model holds the API v1 representations (V1.Task_view.t) as received
   from the server. Completing a task is simulated locally with the same
   coalesce.core code the server runs (SPEC §12.1): the views are rebuilt
   from the new state, and the views that did not change are kept
   physically equal so that [Vdom.memo] skips their rows. *)

open Coalesce_core
open Coalesce_api

type model = { tasks : V1.Task_view.t list; error : string option }

type msg =
  | Complete of Id.t  (** O7, applied locally by coalesce.core *)
  | Replace of V1.Task_view.t  (** a fresh representation, e.g. from a write result *)

let init tasks = { tasks; error = None }

(* Structural equality of two views. Task.t holds sets and maps, which
   polymorphic equality does not compare reliably: use Task.equal for it. *)
let view_equal (a : V1.Task_view.t) (b : V1.Task_view.t) =
  Task.equal a.task b.task && { a with task = b.task } = b

let state_of tasks = State.of_tasks (List.map (fun (v : V1.Task_view.t) -> v.task) tasks)

(* Rebuild every view from [st], reusing the old value when nothing changed. *)
let refresh st tasks =
  List.map
    (fun (v : V1.Task_view.t) ->
      let v' = V1.Task_view.of_state st ~etag:v.etag v.task.id in
      if view_equal v v' then v else v')
    tasks

let update ~now model = function
  | Complete id -> (
      let st = state_of model.tasks in
      match State.find st id with
      | None -> { model with error = Some ("unknown task " ^ Id.to_string id) }
      | Some task -> (
          (* Act as the owner: only the owner may complete a leaf (O7). *)
          let ctx = { Op.actor = task.owner; now = now (); is_member = (fun _ -> true) } in
          match Op.apply ctx st (Op.Complete { task = id; force = false; reason = None }) with
          | Ok (st', _) -> { tasks = refresh st' model.tasks; error = None }
          | Error e -> { model with error = Some (Format.asprintf "%a" Op.pp_error e) }))
  | Replace v ->
      let tasks =
        List.map
          (fun (old : V1.Task_view.t) -> if Id.equal old.task.id v.task.id then v else old)
          model.tasks
      in
      { model with tasks }

(* ---------- View ---------- *)

let completable (v : V1.Task_view.t) = v.leaf && v.readiness = Some "ready"

let status_text (v : V1.Task_view.t) =
  Eff.to_string v.effective_status
  ^ match v.readiness with Some r -> " · " ^ r | None -> ""

(* One row. A top-level function, so that [Vdom.memo] can recognise it
   (memo compares the function and its argument physically). *)
let row (v : V1.Task_view.t) =
  let t = v.task in
  let id = Id.to_string t.id in
  Vdom.elt "li" ~key:id
    ~a:[ Vdom.class_ ("task status-" ^ Eff.to_string v.effective_status); Vdom.attr "data-id" id ]
    [
      Vdom.elt "code" [ Vdom.text id ];
      Vdom.txt_span ~a:[ Vdom.class_ "title" ] t.title;
      Vdom.txt_span ~a:[ Vdom.class_ "owner" ] (Handle.to_string t.owner);
      Vdom.txt_span ~a:[ Vdom.class_ "status" ] (status_text v);
      Vdom.elt "button"
        ~a:[ Vdom.type_button; Vdom.disabled (not (completable v)); Vdom.onclick (fun _ -> Complete t.id) ]
        [ Vdom.text "Complete" ];
    ]

let summary tasks =
  let n = List.length tasks in
  let closed =
    List.length (List.filter (fun (v : V1.Task_view.t) -> Eff.is_terminal v.effective_status) tasks)
  in
  Printf.sprintf "%d tasks, %d closed" n closed

let view model =
  Vdom.div
    ~a:[ Vdom.class_ "task-list" ]
    [
      Vdom.elt "p" ~a:[ Vdom.class_ "summary" ] [ Vdom.text (summary model.tasks) ];
      Vdom.elt "p" ~a:[ Vdom.class_ "error" ] [ Vdom.text (Option.value model.error ~default:"") ];
      Vdom.elt "ul"
        (List.map
           (fun (v : V1.Task_view.t) -> Vdom.memo ~key:(Id.to_string v.task.id) row v)
           model.tasks);
    ]

let app ~now tasks = Vdom.simple_app ~init:(init tasks) ~update:(update ~now) ~view ()
