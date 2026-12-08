(* What a principal owes on tasks, and who of its own would see to it
   (SPEC §10.4, Reviews; Questions on others' tasks): one statement of
   each rule, pure over a lookup of task views, for the reconciler (the
   views it has) and the host (the server, task by task). *)

open Coalesce_core
open Coalesce_api
open V1

type lookup = Id.t -> Task_view.t option

let open_ (v : Task_view.t) = not (Eff.is_terminal v.effective_status)
let mine ~me (v : Task_view.t) = Handle.equal v.task.owner me

(* Whatever the task's status (Question): one asked on a done task waits for
   its answer. *)
let asked ~me (v : Task_view.t) =
  match v.task.waiting with Some w -> Handle.Set.mem me (Task.waiting_for w) | None -> false

let awaiting_verdict ~me (v : Task_view.t) = (not (mine ~me v)) && Handle.Set.mem me (Task.awaiting_review v.task)

(* Its round's work pushed: the typed value at the forge for the task's
   round (80f2dfbq, B3c; host.export_round no longer read). *)
let pushed (v : Task_view.t) =
  match v.task.hosted.work with At_forge { round = Some r; _ } -> (r :> int) = v.task.round | _ -> false

let reviews ~expects_push ~me (v : Task_view.t) =
  (* Once the round's work is pushed (its typed value: [pushed]): an agent
     reviews the pushed branch, so not before it exists; or at once if no
     host will push it (e576j2md). *)
  v.leaf && awaiting_verdict ~me v && (pushed v || not (expects_push v))

let rec recorded_session ~me (lookup : lookup) id =
  match lookup id with
  | None -> None
  | Some v ->
      if mine ~me v && open_ v && v.task.hosted.session <> None then Some v
      else match v.task.parent with Some p -> recorded_session ~me lookup p | None -> None

let owes_answer ~review_runs ~me lookup (v : Task_view.t) =
  asked ~me v
  && (not (mine ~me v))
  (* A review it does covers the question (short overlap: before the
     round is pushed, an answer visit; a round never pushed, no review,
     so the question is answered); one the host gave up does not. *)
  && (not (review_runs v))
  && match v.task.parent with Some p -> recorded_session ~me lookup p = None | None -> true
