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

(* Workstreams: one definition with the web UI's (Coalesce_api.Workstreams). *)
let open_ = Workstreams.open_
let root_of = Workstreams.root_of

(* The questions it owes on others' tasks (Owed.owes_answer). *)
let answering ~review_runs ~me (views : Task_view.t Id.Map.t) =
  Id.Map.fold
    (fun id v acc -> if Owed.owes_answer ~review_runs ~me (fun i -> Id.Map.find_opt i views) v then id :: acc else acc)
    views []

(** The open workstreams: each root with its members (the root first). *)
let workstreams = Workstreams.list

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
  (* In review, and its round's work pushed: nothing to do but wait. Or
     its push waiting from the host's mirror, for this round (t56b6ag3):
     its work is out of the sandbox, which would run for nothing. *)
  let in_review (v : Task_view.t) =
    (Task.status v.task) = Task.In_review
    && (Owed.pushed v
       ||
       (* Its push waiting in the mirror for this round (the typed value,
          80f2dfbq B3c). *)
       match v.task.hosted.work with Waiting { round = Some r; _ } -> (r :> int) = v.task.round | _ -> false)
  in
  let workable (v : Task_view.t) = v.leaf && Task_view.is_ready v.readiness && not (in_review v) in
  if not (List.exists workable members) then
    (* In review: set aside even with its session open (the agent comes
       back to it with the reviewers' feedback), but not mid-turn. *)
    if (not busy) && List.exists in_review members then Suspended else if attached then Running else Absent
  else if (not busy) && List.exists waiting_on_others members then Suspended
  else Running

(* ---------- Plan ---------- *)

(* What stops or destroys a sandbox takes it as this server's (Owned):
   another server's, or one made before the label, is never touched. *)
(* Which sandbox (twfe5hap, row 11): a task may have several of this
   host's at once, one per purpose (its workstream's, a review's, an
   answer's), each under its own key. Every rule keys by slot, never by
   task alone. *)
type purpose =
  | Work
  | Review of int option
      (** of that round (s1f4mb1t): a sandbox of another is never this one's;
          none for one made before its key said it *)
  | Answer
type slot = { purpose : purpose; task : Id.t }

let work task = { purpose = Work; task }

let purpose_of r = if is_review r then Review (review_round r) else if is_answer r then Answer else Work

(* A record's slot, from its own labels: a visit's by its label, otherwise
   a workstream's. *)
let slot_of r =
  Option.map (fun task -> { purpose = purpose_of r; task }) (task_of r)

let pp_slot ppf s =
  Format.fprintf ppf "%a%s" Id.pp s.task (match s.purpose with Work -> "" | Review (Some n) -> Printf.sprintf " (review, round %d)" n | Review None -> " (review)" | Answer -> " (answer)")

type why = Stopped | Resume_failed | Problem of Problem_kind.recreatable | Egress_not_accepted

type refused = Again | Nothing_created

type action =
  | Create of slot
  | Recreate of slot * Owned.t * why
  | Persists of slot * Owned.t * Recreate_log.cause
  | Refuse_egress of slot * Owned.t * refused
  | Suspend of slot * Owned.t
  | Resume of slot * record  (** suspended on purpose, wanted again (ours or adoptable) *)
  | Remove of Owned.t  (** not wanted, or of no task we know *)

let pp_action ppf = function
  | Create t -> Format.fprintf ppf "create %a" pp_slot t
  | Recreate (t, o, Stopped) -> let r = Owned.record o in Format.fprintf ppf "recreate %a (%s: %s)" pp_slot t (State.to_string r.state) r.detail
  | Recreate (t, o, Resume_failed) -> Format.fprintf ppf "recreate %a (%s, its resumes failed)" pp_slot t (Owned.record o).id
  | Recreate (t, _, Problem k) -> Format.fprintf ppf "recreate %a (%s)" pp_slot t (Problem_kind.to_string (Problem_kind.of_recreatable k))
  | Recreate (t, o, Egress_not_accepted) ->
      Format.fprintf ppf "recreate %a (egress %s not accepted)" pp_slot t (Egress.to_string (Owned.record o).egress)
  | Refuse_egress (t, o, why) ->
      Format.fprintf ppf "delete %a (egress %s not accepted, %s)" pp_slot t (Egress.to_string (Owned.record o).egress)
        (match why with Again -> "again" | Nothing_created -> "nothing can be created")
  | Persists (t, _, Recreate_log.Problem k) -> Format.fprintf ppf "tell %a's sponsor: %s again after a recreate" pp_slot t (Problem_kind.to_string (Problem_kind.of_recreatable k))
  | Persists (t, _, Recreate_log.Crashed) -> Format.fprintf ppf "leave %a down: ended by itself, or not resumed, past its budget" pp_slot t
  | Persists (t, _, Recreate_log.Egress_not_accepted) -> Format.fprintf ppf "tell %a's sponsor: its egress again" pp_slot t
  | Suspend (t, o) -> Format.fprintf ppf "suspend %a (%s)" pp_slot t (Owned.record o).id
  | Resume (t, r) -> Format.fprintf ppf "resume %a (%s)" pp_slot t r.id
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
type problems = {
  allowed : Owned.t -> Recreate_log.cause -> bool;
  idle : slot -> bool;
  max_per_pass : int;
  egress_ok : record -> bool;
}

(* The record's problem the host recreates it for, urgent ones first. *)
let recreatable (r : record) =
  let ks =
    List.filter_map (fun p -> match Problem_kind.handling p.pkind with Recreate k -> Some k | Needs_person | Note_only -> None) r.problems
  in
  match List.find_opt Problem_kind.urgent ks with Some k -> Some k | None -> List.nth_opt ks 0

type starts = { waits : slot -> Start_hold.start -> bool; failures : slot -> Start_hold.start -> int }

let plan ?problems ?starts ~can_create ~(tasks : (slot * desired) list) records =
  let want t = Option.value (List.assoc_opt t tasks) ~default:Absent in
  (* A live sandbox's problem: within the period, Persists; otherwise a
     candidate for a recreate, if it can be one now (urgent, or idle),
     chosen after the walk against the pass's bound. *)
  let live_problem t o =
    match problems with
    | None -> None
    | Some p -> (
        match recreatable (Owned.record o) with
        | None -> None
        | Some k when not (p.allowed o (Recreate_log.Problem k)) -> Some (Persists (t, o, Recreate_log.Problem k))
        (* A candidate: kept below only if chosen. *)
        | Some k when (Problem_kind.urgent k || p.idle t) && can_create -> Some (Recreate (t, o, Problem k))
        | Some _ -> None)
  in
  (* A sandbox wanted running whose egress is not accepted (d1pma4vc):
     never used, live or suspended (a resume would attach to it and start
     a turn there), judged before its problems. *)
  let egress_refused t o =
    match problems with
    | Some p when not (p.egress_ok (Owned.record o)) ->
        if not can_create then Some (Refuse_egress (t, o, Nothing_created))
        else if p.allowed o Recreate_log.Egress_not_accepted then Some (Recreate (t, o, Egress_not_accepted))
        else Some (Refuse_egress (t, o, Again))
    | _ -> None
  in
  (* A suspended sandbox wanted again (6qbky6sc). [own]: what may be
     recreated. *)
  let resume ?own t (r : record) =
    let start = Start_hold.Resume { made = r.created } in
    let failures = match starts with Some s -> s.failures t start | None -> 0 in
    match (own, problems) with
    | Some o, Some p when failures >= Start_hold.max_resumes && r.state = Exited && can_create ->
        Some (if p.allowed o Recreate_log.Crashed then Recreate (t, o, Resume_failed) else Persists (t, o, Recreate_log.Crashed))
    | _ -> if match starts with Some s -> s.waits t start | None -> false then None else Some (Resume (t, r))
  in
  let for_records =
    List.filter_map
      (function
        | `Not_ours _ -> None
        | `Adoptable a -> (
            (* Ours by its key, made before the label: brought back when
               wanted, never stopped or removed. *)
            let r = Owned.Adoptable.record a in
            match (slot_of r, r.suspended, r.state) with
            | Some t, Some _, (Creating | Running | Paused | Exited | Gone) when want t = Running -> resume t r
            (* Being deleted, or a state not known: left alone. *)
            | _, _, (Creating | Running | Paused | Exited | Gone | Deleting | Unknown _) -> None)
        | `Ours o -> (
            let r = Owned.record o in
            match condition r with
            | `Deleting -> None
            | (`Live | `Stopped | `Left_alone) as c -> (
              match slot_of r with
              | None -> Some (Remove o)
              | Some t -> (
                  match (want t, r.suspended, c) with
                  | Absent, _, _ -> Some (Remove o)
                  (* Left alone, whatever is wanted (but its removal). *)
                  | (Running | Suspended), _, `Left_alone -> (
                      (* Suspended by control and paused: its own; resumed
                         when wanted, as any suspended one. *)
                      match (r.state, r.suspended, want t) with
                      | Paused, Some _, Running -> (
                          match egress_refused t o with Some a -> Some a | None -> resume ~own:o t r)
                      | _ -> None)
                  (* Set aside on purpose: brought back when wanted again,
                     if its egress is accepted. *)
                  | Running, Some _, (`Live | `Stopped) -> (
                      match egress_refused t o with Some a -> Some a | None -> resume ~own:o t r)
                  | Suspended, Some _, (`Live | `Stopped) -> None
                  | Running, None, `Live -> (
                      (* Its egress, not accepted: before any problem, at
                         once. *)
                      match egress_refused t o with Some a -> Some a | None -> live_problem t o)
                  (* Stopped by itself: a crash. *)
                  (* Ended by itself (x8bmhnqy): within its budget,
                     recreated; past it, left down until its window ends.
                     Without the rules (no recreate log), as before. *)
                  | Running, None, `Stopped -> (
                      match problems with
                      | Some p when not (p.allowed o Recreate_log.Crashed) -> Some (Persists (t, o, Recreate_log.Crashed))
                      | _ -> if can_create then Some (Recreate (t, o, Stopped)) else None)
                  | Suspended, None, (`Live | `Stopped) -> Some (Suspend (t, o))))))
      records
  in
  (* The pass's recreates for problems: the urgent ones first across the
     whole pass (not only within a record), at most [max_per_pass], each
     kept in its record's place; the rest wait for a later pass. *)
  let for_records =
    match problems with
    | None -> for_records
    | Some p ->
        let id o = (Owned.record o).id in
        let candidates = List.filter_map (function Recreate (_, o, Problem k) -> Some (id o, k) | _ -> None) for_records in
        let urgent_first = List.stable_sort (fun (_, a) (_, b) -> compare (not (Problem_kind.urgent a)) (not (Problem_kind.urgent b))) candidates in
        let chosen = List.filteri (fun i _ -> i < p.max_per_pass) urgent_first |> List.map fst in
        List.filter (function Recreate (_, o, Problem _) -> List.mem (id o) chosen | _ -> true) for_records
  in
  (* Ours and adoptable: there already (no second one created). *)
  let present = List.filter_map (function `Ours o -> Some (Owned.record o) | `Adoptable a -> Some (Owned.Adoptable.record a) | `Not_ours _ -> None) records in
  let has t = List.exists (fun r -> slot_of r = Some t) present in
  let creates =
    if not can_create then []
    else List.filter_map (fun (t, d) -> if d = Running && (not (has t)) && not (match starts with Some s -> s.waits t Create | None -> false) then Some (Create t) else None) tasks
  in
  for_records @ creates

