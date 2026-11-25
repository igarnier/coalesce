(* A principal's workstreams (SPEC §10.4): the agent host's rule and the
   web UI's Agents page, one definition (xmtg3j0s). See workstreams.mli. *)

open Coalesce_core
open V1

let open_ (v : Task_view.t) = not (Eff.is_terminal v.effective_status)

let root_of ~me (views : Task_view.t Id.Map.t) id =
  let mine (v : Task_view.t) = Handle.equal v.task.owner me && open_ v in
  let rec up id =
    match Id.Map.find_opt id views with
    | Some ({ task = { parent = Some p; _ }; _ } : Task_view.t) -> (
        match Id.Map.find_opt p views with Some pv when mine pv -> up p | _ -> id)
    | _ -> id
  in
  (* Which sandbox a task's sessions are in: one of its own climbs to its
     workstream's root (the topmost open task of its own above it); another's
     (a visit: a review, an answer) is its own sandbox's, wherever it sits,
     under a task of its own too. *)
  match Id.Map.find_opt id views with Some v when not (Handle.equal v.task.owner me) -> id | _ -> up id

let list ~me (views : Task_view.t Id.Map.t) =
  (* Grouped by root, in id order (a map's fold is ascending, each group
     built in reverse). *)
  let groups =
    Id.Map.fold
      (fun id (v : Task_view.t) acc ->
        if Handle.equal v.task.owner me && open_ v then
          Id.Map.update (root_of ~me views id) (fun l -> Some (v :: Option.value l ~default:[])) acc
        else acc)
      views Id.Map.empty
  in
  List.map
    (fun (r, rev_members) ->
      let root, rest = List.partition (fun (v : Task_view.t) -> Id.equal v.task.id r) (List.rev rev_members) in
      (r, root @ rest))
    (Id.Map.bindings groups)
