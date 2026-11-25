(* The rules of workstreams and their sandboxes (SPEC §10.4): which
   sandbox each task wants, and the plan that makes the actual sandboxes
   match. Pure, over task views and records. See sandbox_rules.mli. *)

open Coalesce_core
open Coalesce_api
open V1
open Control_plane

(** The desired state of a sandbox (the reconciler's). *)
type desired = Running | Suspended | Absent

(** The reviews [me] does now ({!Owed.reviews}): a verdict owed this round
    on a leaf whose round's work is pushed, or which no host will push. *)
let reviewing ~expects_push ~me (views : Task_view.t Id.Map.t) =
  Id.Map.fold (fun id v acc -> if Owed.reviews ~expects_push ~me v then id :: acc else acc) views []

(* ---------- Workstreams ---------- *)

(** A workstream (SPEC §10.4): a task assigned to the principal and the
    part of its subtree that stays the principal's. One sandbox serves it,
    and one agent session works in it. Its root: the topmost task, among a
    task and its ancestors, owned by [me] and open, reached through tasks
    owned by [me] and open. *)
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

(** Whether some done task of [me]'s at or below [root] (by the parent
    chain) has no [export]: work to export from [root]'s sandbox, kept for
    it (0s9a39pm). One predicate for the reconciler, which keeps the
    sandbox, and the host, which exports from it. *)
let unexported_under ~me (views : Task_view.t Id.Map.t) root =
  let rec under id =
    Id.equal root id
    || match Option.bind (Id.Map.find_opt id views) (fun (v : Task_view.t) -> v.task.parent) with Some p -> under p | None -> false
  in
  Id.Map.exists
    (fun id (v : Task_view.t) ->
      Handle.equal v.task.owner me
      && v.effective_status = Eff.Done
      && (not (Task.String_map.mem Task.Host.export v.task.fields))
      && under id)
    views

(* The questions it owes on others' tasks (Owed.owes_answer). *)
let answering ~review_runs ~me (views : Task_view.t Id.Map.t) =
  Id.Map.fold
    (fun id v acc -> if Owed.owes_answer ~review_runs ~me (fun i -> Id.Map.find_opt i views) v then id :: acc else acc)
    views []

(** The open workstreams: each root with its members (the root first). *)
let workstreams ~me (views : Task_view.t Id.Map.t) =
  let tbl = Hashtbl.create 8 in
  Id.Map.iter
    (fun id (v : Task_view.t) ->
      if Handle.equal v.task.owner me && open_ v then begin
        let r = root_of ~me views id in
        let l = Option.value (Hashtbl.find_opt tbl r) ~default:[] in
        Hashtbl.replace tbl r (if Id.equal r id then l @ [ v ] else v :: l)
      end)
    views;
  Hashtbl.fold
    (fun r members acc ->
      (* The root first. *)
      let root, rest = List.partition (fun (v : Task_view.t) -> Id.equal v.task.id r) members in
      (r, root @ rest) :: acc)
    tbl []

(** The desired state of a workstream's sandbox:
    - running while some member is workable (a ready leaf, in progress
      included);
    - suspended while some member's question waits on someone other than
      [me], unless a turn runs ([busy]: the agent may wait for a permission);
    - absent when nothing in it is workable, unless a session is still open
      on it ([attached]: its last turn, e.g. a handoff); but while some
      member is in review (field [review] = [open]: its pull request waits
      on its reviewers) and no turn runs, suspended, kept for the agent to
      come back to with the reviewers' feedback. *)
let desired_ws ?(busy = false) ?(attached = false) ~me (members : Task_view.t list) =
  let waiting_on_others (v : Task_view.t) =
    match v.task.waiting with Some w -> not (Handle.Set.mem me (Task.waiting_for w)) | None -> false
  in
  (* In review, and its round's work pushed: nothing to do but wait. *)
  let in_review (v : Task_view.t) =
    v.task.status = Task.In_review
    && Task.String_map.find_opt Task.Host.export_round v.task.fields = Some (string_of_int v.task.round)
  in
  let workable (v : Task_view.t) = v.leaf && v.readiness = Some "ready" && not (in_review v) in
  if not (List.exists workable members) then
    (* In review: set aside even with its session open (the agent comes
       back to it with the reviewers' feedback), but not mid-turn. *)
    if (not busy) && List.exists in_review members then Suspended else if attached then Running else Absent
  else if (not busy) && List.exists waiting_on_others members then Suspended
  else Running

(* ---------- Plan ---------- *)

(* What stops or destroys a sandbox takes it as this server's (Owned):
   another server's, or one made before the label, is never touched. *)
type action =
  | Create of Id.t
  | Recreate of Id.t * Owned.t  (** it stopped while it should run *)
  | Suspend of Id.t * Owned.t
  | Resume of Id.t * record  (** suspended on purpose, wanted again (ours or adoptable) *)
  | Remove of Owned.t  (** not wanted, or of no task we know *)

let pp_action ppf = function
  | Create t -> Format.fprintf ppf "create %a" Id.pp t
  | Recreate (t, o) -> let r = Owned.record o in Format.fprintf ppf "recreate %a (%s: %s)" Id.pp t (State.to_string r.state) r.detail
  | Suspend (t, o) -> Format.fprintf ppf "suspend %a (%s)" Id.pp t (Owned.record o).id
  | Resume (t, r) -> Format.fprintf ppf "resume %a (%s)" Id.pp t r.id
  | Remove o ->
      let r = Owned.record o in
      Format.fprintf ppf "remove %s%s" r.id
        (match task_of r with Some t -> " (" ^ Id.to_string t ^ ")" | None -> "")

(* What the plan does with a sandbox by its state (rgt4g15b), every state
   named: live (kept), stopped by itself (a crash: recreated), being
   deleted (left), or left alone: paused without being suspended (paused
   outside control, or a resume in progress: never broken, experiments-01)
   and a state the host does not know. Left alone means: present (no
   second sandbox for its task), never recreated nor suspended, removed
   only when its task is absent; the reconciler says it once. The one
   place a left-alone sandbox is acted on: when the principal is cut off
   from the project, it is suspended with the rest (Sandbox, the cut-off
   path). [Gone] (a kept volume's record) never reaches the plan, whose
   records come from the control plane's listing of sandboxes; were it to,
   Stopped is its reading: no sandbox there, one made on its volumes. *)
let condition r =
  match r.state with
  | State.Creating | Running -> `Live
  | Exited | Gone -> `Stopped
  | Deleting -> `Deleting
  | Paused | Unknown _ -> `Left_alone

(** The actions that make [records] (the actual sandboxes) match [tasks]
    (the desired state by task; missing tasks are [Absent]). Nothing is
    created unless [can_create]. A sandbox being deleted is left alone. *)
let plan ~can_create ~(tasks : (Id.t * desired) list) records =
  let want t = Option.value (List.assoc_opt t tasks) ~default:Absent in
  let for_records =
    List.filter_map
      (function
        | `Not_ours _ -> None
        | `Adoptable a -> (
            (* Ours by its key, made before the label: brought back when
               wanted, never stopped or removed. *)
            let r = Owned.Adoptable.record a in
            match (task_of r, r.suspended, r.state) with
            | Some t, Some _, (Creating | Running | Paused | Exited | Gone) when want t = Running -> Some (Resume (t, r))
            (* Being deleted, or a state not known: left alone. *)
            | _, _, (Creating | Running | Paused | Exited | Gone | Deleting | Unknown _) -> None)
        | `Ours o -> (
            let r = Owned.record o in
            match condition r with
            | `Deleting -> None
            | (`Live | `Stopped | `Left_alone) as c -> (
              match task_of r with
              | None -> Some (Remove o)
              | Some t -> (
                  match (want t, r.suspended, c) with
                  | Absent, _, _ -> Some (Remove o)
                  (* Left alone, whatever is wanted (but its removal). *)
                  | (Running | Suspended), _, `Left_alone -> (
                      (* Suspended by control and paused: its own; resumed
                         when wanted, as any suspended one. *)
                      match (r.state, r.suspended, want t) with
                      | Paused, Some _, Running -> Some (Resume (t, r))
                      | _ -> None)
                  (* Set aside on purpose: brought back when wanted again. *)
                  | Running, Some _, (`Live | `Stopped) -> Some (Resume (t, r))
                  | Suspended, Some _, (`Live | `Stopped) -> None
                  | Running, None, `Live -> None
                  (* Stopped by itself: a crash. *)
                  | Running, None, `Stopped -> if can_create then Some (Recreate (t, o)) else None
                  | Suspended, None, (`Live | `Stopped) -> Some (Suspend (t, o))))))
      records
  in
  (* Ours and adoptable: there already (no second one created). *)
  let present = List.filter_map (function `Ours o -> Some (Owned.record o) | `Adoptable a -> Some (Owned.Adoptable.record a) | `Not_ours _ -> None) records in
  let has t = List.exists (fun r -> task_of r = Some t) present in
  let creates =
    if not can_create then []
    else List.filter_map (fun (t, d) -> if d = Running && not (has t) then Some (Create t) else None) tasks
  in
  for_records @ creates

