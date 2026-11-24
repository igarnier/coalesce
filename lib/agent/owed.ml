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

let asked ~me (v : Task_view.t) =
  open_ v && match v.task.waiting with Some w -> Handle.Set.mem me (Task.waiting_for w) | None -> false

let awaiting_verdict ~me (v : Task_view.t) = (not (mine ~me v)) && Handle.Set.mem me (Task.awaiting_review v.task)

let reviews ~me (v : Task_view.t) =
  (* Once the round's work is pushed (its host's [export_round]): an agent
     reviews the pushed branch, so not before it exists. *)
  let pushed = Task.String_map.find_opt Task.Host.export_round v.task.fields = Some (string_of_int v.task.round) in
  v.leaf && pushed && awaiting_verdict ~me v

let rec recorded_session ~me (lookup : lookup) id =
  match lookup id with
  | None -> None
  | Some v ->
      if mine ~me v && open_ v && Task.String_map.mem Task.Host.acp_session v.task.fields then Some v
      else match v.task.parent with Some p -> recorded_session ~me lookup p | None -> None

let owes_answer ?review_runs ~me lookup (v : Task_view.t) =
  let review_runs = Option.value review_runs ~default:(reviews ~me) in
  asked ~me v
  && (not (mine ~me v))
  (* A review it does covers the question (short overlap: before the
     round is pushed, an answer visit; a round never pushed, no review,
     so the question is answered); one the host gave up does not. *)
  && (not (review_runs v))
  && match v.task.parent with Some p -> recorded_session ~me lookup p = None | None -> true
