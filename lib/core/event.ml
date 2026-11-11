(** Events (SPEC §6), computed by diffing the derived state of two
    consecutive revisions, never inside operation handlers. *)

type kind =
  | Prereq_done of { prereq : Id.t; dependent : Id.t }
  | Prereq_cancelled of { prereq : Id.t; dependent : Id.t }
  | Prereq_reopened of { prereq : Id.t; dependent : Id.t }
  | Task_ready of Id.t
  | Owner_changed of { task : Id.t; previous : Handle.t option; owner : Handle.t }
  | Message_posted of { target : Entry.target; author : Handle.t }
  | Mentioned of { target : Entry.target; author : Handle.t }

type t = { kind : kind; recipients : Handle.Set.t }

let kind_name = function
  | Prereq_done _ -> "prereq_done"
  | Prereq_cancelled _ -> "prereq_cancelled"
  | Prereq_reopened _ -> "prereq_reopened"
  | Task_ready _ -> "task_ready"
  | Owner_changed _ -> "owner_changed"
  | Message_posted _ -> "message_posted"
  | Mentioned _ -> "mentioned"

let pp_target ppf = function
  | Entry.Task id -> Id.pp ppf id
  | Entry.Project -> Format.pp_print_string ppf "project"

let pp_kind ppf k =
  let f fmt = Format.fprintf ppf fmt in
  match k with
  | Prereq_done { prereq; dependent } -> f "%a: prerequisite %a is done" Id.pp dependent Id.pp prereq
  | Prereq_cancelled { prereq; dependent } ->
      f "%a: prerequisite %a was cancelled" Id.pp dependent Id.pp prereq
  | Prereq_reopened { prereq; dependent } ->
      f "%a: prerequisite %a was reopened" Id.pp dependent Id.pp prereq
  | Task_ready id -> f "%a is ready" Id.pp id
  | Owner_changed { task; previous = None; owner } -> f "%a is owned by %a" Id.pp task Handle.pp owner
  | Owner_changed { task; previous = Some p; owner } ->
      f "%a: owner changed from %a to %a" Id.pp task Handle.pp p Handle.pp owner
  | Message_posted { target; author } -> f "%a: message from %a" pp_target target Handle.pp author
  | Mentioned { target; author } -> f "%a: %a mentioned you" pp_target target Handle.pp author

let pp ppf e =
  Format.fprintf ppf "%a -> %a" pp_kind e.kind
    (Format.pp_print_list ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ",") Handle.pp)
    (Handle.Set.elements e.recipients)

let interested st id =
  match State.find st id with
  | None -> Handle.Set.empty
  | Some (t : Task.t) -> Handle.Set.add t.owner t.watchers

(* The principal who caused an event does not receive it, except for
   task_ready (SPEC §6.2). Events without recipients are dropped. *)
let finalize ~actor events =
  List.filter_map
    (fun e ->
      let recipients =
        match (e.kind, actor) with
        | Task_ready _, _ | _, None -> e.recipients
        | _, Some a -> Handle.Set.remove a e.recipients
      in
      if Handle.Set.is_empty recipients then None else Some { e with recipients })
    events

(** Events for the transition from [before] to [after]. [actor] is the
    principal who made the change (the commit author), if known. *)
let diff ~actor before after =
  let events = ref [] in
  let emit kind recipients = events := { kind; recipients } :: !events in
  let readiness st id = if State.mem st id then State.readiness st id else None in
  Id.Map.iter
    (fun id (t : Task.t) ->
      let old_task = State.find before id in
      (* Prerequisite transitions. *)
      (match old_task with
      | None -> ()
      | Some _ ->
          let o = State.eff before id and n = State.eff after id in
          let to_dependents ~skip_terminal mk =
            Id.Set.iter
              (fun d ->
                if not (skip_terminal && Eff.is_terminal (State.eff after d)) then
                  emit (mk d) (interested after d))
              (State.dependents after id)
          in
          if n = Eff.Done && o <> Eff.Done then
            to_dependents ~skip_terminal:true (fun d -> Prereq_done { prereq = id; dependent = d })
          else if n = Eff.Cancelled && o <> Eff.Cancelled then
            to_dependents ~skip_terminal:true (fun d ->
                Prereq_cancelled { prereq = id; dependent = d })
          else if o = Eff.Done && n <> Eff.Done then
            to_dependents ~skip_terminal:false (fun d ->
                Prereq_reopened { prereq = id; dependent = d }));
      (* Readiness. A newly created task does not trigger task_ready. *)
      (match (old_task, readiness after id) with
      | Some _, Some State.Readiness.Ready
        when readiness before id <> Some State.Readiness.Ready ->
          emit (Task_ready id) (interested after id)
      | _ -> ());
      (* Ownership. *)
      match old_task with
      | Some o when not (Handle.equal o.owner t.owner) ->
          emit
            (Owner_changed { task = id; previous = Some o.owner; owner = t.owner })
            (Handle.Set.of_list [ o.owner; t.owner ])
      | None ->
          emit (Owner_changed { task = id; previous = None; owner = t.owner })
            (Handle.Set.singleton t.owner)
      | Some _ -> ())
    (State.tasks after);
  finalize ~actor (List.rev !events)

(** Events caused by posting an entry. Only messages notify. *)
let of_entry st target (e : Entry.t) =
  match e.kind with
  | Note | Decision | Handoff -> []
  | Message ->
      let mentioned = Entry.mentions e.body in
      let posted =
        match target with
        | Entry.Task id ->
            [
              {
                kind = Message_posted { target; author = e.author };
                recipients = Handle.Set.diff (interested st id) mentioned;
              };
            ]
        | Entry.Project -> []
      in
      let mentions =
        List.map
          (fun h ->
            { kind = Mentioned { target; author = e.author }; recipients = Handle.Set.singleton h })
          (Handle.Set.elements mentioned)
      in
      finalize ~actor:(Some e.author) (posted @ mentions)
