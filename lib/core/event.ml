(** Events (SPEC §6), computed by diffing the derived state of two
    consecutive revisions, never inside operation handlers. *)

type kind =
  | Prereq_done of { prereq : Id.t; dependent : Id.t }
  | Prereq_cancelled of { prereq : Id.t; dependent : Id.t }
  | Prereq_reopened of { prereq : Id.t; dependent : Id.t }
  | Task_ready of Id.t
  | Task_done of { task : Id.t; owner : Handle.t }
  | Task_cancelled of { task : Id.t; via : Id.t option }
  | Task_edited of { task : Id.t; fields : string list }
  | Replied of { task : Id.t; by : Handle.t option; entry : Entry.Key.t option }
      (** [by] replied to the open question on [task]: the turn is back with its asker, the question
          is still open. [entry]: the last one [by] added on [task] in that revision; [None] if it
          added none *)
  | Closed of { task : Id.t; by : Handle.t option; choice : string option; entry : Entry.Key.t option }
      (** [by] closed the question on [task], picking [choice] if it was one of its choices. [entry]:
          of those [by] added on [task] in that revision, the last that closes the question, else
          (closed by the task's end) the last; [None] if it added none *)
  | Owner_changed of { task : Id.t; previous : Handle.t option; owner : Handle.t }
  | Message_posted of { target : Entry.target; author : Handle.t; entry : Entry.Key.t }
  | Mentioned of { target : Entry.target; author : Handle.t; entry : Entry.Key.t }
  | Asked of { task : Id.t; author : Handle.t; entry : Entry.Key.t }
      (** a question on [task] waits on the recipient, who neither follows
          the task nor was mentioned (e.g. routed to the project's admins) *)
  | Review_task_changed of { task : Id.t; fields : string list }
      (** what [task]'s reviewers review against changed: its description
          or acceptance (qcx8sb59) *)
  | Review_requested of { task : Id.t; round : int }
      (** [task] was submitted for review, round [round]. Verdicts come with a
          message (the review route posts it), which tells the owner. *)

type t = { kind : kind; recipients : Handle.Set.t }

(* The kinds by name, without their payload (rgt4g15b): what a
   notification carries, matched as a type, not a string. *)
module Name = struct
  type t =
    | Prereq_done
    | Prereq_cancelled
    | Prereq_reopened
    | Task_ready
    | Task_done
    | Task_cancelled
    | Task_edited
    | Replied
    | Closed
    | Owner_changed
    | Message_posted
    | Mentioned
    | Asked
    | Review_task_changed
    | Review_requested

  let all = [ Prereq_done; Prereq_cancelled; Prereq_reopened; Task_ready; Task_done; Task_cancelled; Task_edited; Replied; Closed; Owner_changed; Message_posted; Mentioned; Asked; Review_task_changed; Review_requested ]

  let to_string = function
    | Prereq_done -> "prereq_done"
    | Prereq_cancelled -> "prereq_cancelled"
    | Prereq_reopened -> "prereq_reopened"
    | Task_ready -> "task_ready"
    | Task_done -> "task_done"
    | Task_cancelled -> "task_cancelled"
    | Task_edited -> "task_edited"
    | Replied -> "replied"
    | Closed -> "closed"
    | Owner_changed -> "owner_changed"
    | Message_posted -> "message_posted"
    | Mentioned -> "mentioned"
    | Asked -> "asked"
    | Review_task_changed -> "review_task_changed"
    | Review_requested -> "review_requested"

  let of_string s = List.find_opt (fun n -> to_string n = s) all
end

let name_of_kind : kind -> Name.t = function
  | Prereq_done _ -> Prereq_done
  | Prereq_cancelled _ -> Prereq_cancelled
  | Prereq_reopened _ -> Prereq_reopened
  | Task_ready _ -> Task_ready
  | Task_done _ -> Task_done
  | Task_cancelled _ -> Task_cancelled
  | Task_edited _ -> Task_edited
  | Replied _ -> Replied
  | Closed _ -> Closed
  | Owner_changed _ -> Owner_changed
  | Message_posted _ -> Message_posted
  | Mentioned _ -> Mentioned
  | Asked _ -> Asked
  | Review_task_changed _ -> Review_task_changed
  | Review_requested _ -> Review_requested

let kind_name k = Name.to_string (name_of_kind k)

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
  | Task_done { task; _ } -> f "%a is done" Id.pp task
  | Task_cancelled { task; via = None } -> f "%a was cancelled" Id.pp task
  | Task_cancelled { task; via = Some a } -> f "%a was cancelled (via %a)" Id.pp task Id.pp a
  | Task_edited { task; fields } -> f "%a: %s changed" Id.pp task (String.concat ", " fields)
  | Replied { task; by = Some h; _ } -> f "%a: %a replied to your question (still open)" Id.pp task Handle.pp h
  | Replied { task; by = None; _ } -> f "%a: your question has a reply (still open)" Id.pp task
  | Closed { task; by; choice; _ } ->
      f "%a: %s your question%s" Id.pp task
        (match by with Some h -> Handle.to_string h ^ " closed" | None -> "closed")
        (match choice with Some c -> Printf.sprintf ", choosing \"%s\"" c | None -> "")
  | Owner_changed { task; previous = None; owner } -> f "%a is owned by %a" Id.pp task Handle.pp owner
  | Owner_changed { task; previous = Some p; owner } ->
      f "%a: owner changed from %a to %a" Id.pp task Handle.pp p Handle.pp owner
  | Message_posted { target; author; _ } -> f "%a: message from %a" pp_target target Handle.pp author
  | Mentioned { target; author; _ } -> f "%a: %a mentioned you" pp_target target Handle.pp author
  | Asked { task; author; _ } -> f "%a: %a asked you a question" Id.pp task Handle.pp author
  | Review_requested { task; round } -> f "%a: your review is requested (round %d)" Id.pp task round
  | Review_task_changed { task; fields } ->
      f "%a: what you review it against changed (%s)" Id.pp task (String.concat ", " fields)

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

(* The user-editable fields whose change notifies (task_edited), by name. *)
let edited_fields (a : Task.t) (b : Task.t) =
  List.filter_map
    (fun (name, same) -> if same then None else Some name)
    [
      ("title", String.equal a.title b.title);
      ("description", String.equal a.description b.description);
      ("acceptance", Option.equal String.equal a.acceptance b.acceptance);
      ("priority", a.priority = b.priority);
      ("due", Option.equal Date.equal a.due b.due);
      ("labels", Task.String_set.equal a.labels b.labels);
    ]

(** Events for the transition from [before] to [after]. [actor] is the
    principal who made the change (the commit author), if known.
    [sponsor h] is the sponsor of [h] when [h] is an agent: it also receives
    [task_done] for the agent's tasks (SPEC §6.2). Core knows no
    principals; the server provides it. *)
let diff ?(sponsor = fun _ -> None) ?(entries = []) ~actor before after =
  let events = ref [] in
  let emit kind recipients = events := { kind; recipients } :: !events in
  let readiness st id = if State.mem st id then State.readiness st id else None in
  (* Tasks whose effective status becomes cancelled. Each principal hears
     about the topmost of them it is interested in, not every descendant. *)
  let newly_cancelled =
    Id.Map.fold
      (fun id _ acc ->
        if State.mem before id && State.eff after id = Eff.Cancelled && State.eff before id <> Eff.Cancelled then
          Id.Set.add id acc
        else acc)
      (State.tasks after) Id.Set.empty
  in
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
      (* Completion and cancellation, of leaves and internal tasks. *)
      (match old_task with
      | None -> ()
      | Some _ ->
          let o = State.eff before id and n = State.eff after id in
          if n = Eff.Done && o <> Eff.Done then
            emit
              (Task_done { task = id; owner = t.owner })
              (Handle.Set.union (interested after id) (Handle.Set.of_list (Option.to_list (sponsor t.owner))))
          else if Id.Set.mem id newly_cancelled then
            let covered =
              List.fold_left
                (fun acc a -> if Id.Set.mem a newly_cancelled then Handle.Set.union acc (interested after a) else acc)
                Handle.Set.empty (State.ancestors after id)
            in
            emit (Task_cancelled { task = id; via = Task.cancelled_via t }) (Handle.Set.diff (interested after id) covered));
      (* Edits of the fields that describe the work. *)
      (match old_task with
      | Some o -> (
          match edited_fields o t with [] -> () | fields -> emit (Task_edited { task = id; fields }) (interested after id))
      | None -> ());
      (* What its reviewers review against (qcx8sb59, Ilias's yes): its
         description or acceptance changed while in review, or once a
         round has been submitted. The actor rule drops the editor. *)
      (match old_task with
      | Some o when (Task.status t) = Task.In_review || t.round > 0 -> (
          match List.filter (fun f -> f = "description" || f = "acceptance") (edited_fields o t) with
          | [] -> ()
          | fields -> emit (Review_task_changed { task = id; fields }) (Task.effective_reviewers t))
      | _ -> ());
      (* The entries the actor added on this task, of any kind: the one a
         [replied] or [closed] is about is one of them (shmahnv3). *)
      let added () =
        List.filter_map
          (fun (target, (l : Entry.logged)) ->
            match target with
            | Entry.Task tid when Id.equal tid id && Option.equal Handle.equal (Some l.entry.author) actor -> Some l
            | _ -> None)
          entries
      in
      let last l = match List.rev l with [] -> None | (x : Entry.logged) :: _ -> Some x in
      let key = Option.map (fun (l : Entry.logged) -> l.key) in
      (* The open question (SPEC §5.1): its asker hears when the turn comes
         back (replied) and when someone else closes it (closed, with the
         choice picked, read from the entry that closed it). What the asker
         does itself, the actor rule drops. *)
      (match (old_task, t.waiting) with
      | Some { waiting = Some w; _ }, Some w' when w.turn = Task.On && w'.turn = Task.By && Handle.equal w'.by w.by ->
          emit (Replied { task = id; by = actor; entry = key (last (added ())) }) (Handle.Set.singleton w.by)
      | Some { waiting = Some w; _ }, None ->
          let added = added () in
          let choice (l : Entry.logged) = if l.entry.kind = Entry.Message then Question.choice w l.entry.body else None in
          (* The last that closes it; else (closed by the task's end) the last. *)
          let closing = last (List.filter (fun (l : Entry.logged) -> l.entry.resolves || choice l <> None) added) in
          let entry = if closing <> None then closing else last added in
          emit (Closed { task = id; by = actor; choice = Option.bind closing choice; entry = key entry }) (Handle.Set.singleton w.by)
      | _ -> ());
      (* Review (SPEC §3.2): a submission asks its reviewers. *)
      (match old_task with
      | Some o when (Task.status t) = Task.In_review && ((Task.status o) <> Task.In_review || o.round <> t.round) ->
          emit (Review_requested { task = id; round = t.round }) (Task.effective_reviewers t)
      (* Reviewers added while it is in review (an admin's edit, a move under
         a reviewed task): asked too, the others already were. *)
      | Some o when (Task.status t) = Task.In_review ->
          let added = Handle.Set.diff (Task.effective_reviewers t) (Task.effective_reviewers o) in
          if not (Handle.Set.is_empty added) then emit (Review_requested { task = id; round = t.round }) added
      | _ -> ());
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

(** Events caused by posting an entry. Only messages notify. A message by an
    agent also notifies its sponsor ([sponsor], as for [diff]), on a task or
    on the project log, unless the sponsor is mentioned (SPEC §6.2). *)
let of_entry ?(sponsor = fun _ -> None) st target ({ key = entry; entry = e } : Entry.logged) =
  match e.kind with
  | Note | Decision | Handoff -> []
  | Message | Question ->
      let mentioned = Entry.mentions e.body in
      let followers =
        (* Watchers of an ancestor follow the conversation of its whole
           subtree (SPEC §6.2). *)
        let base =
          match target with
          | Entry.Task id ->
              List.fold_left
                (fun acc a ->
                  match State.find st a with Some (at : Task.t) -> Handle.Set.union acc at.watchers | None -> acc)
                (interested st id) (State.ancestors st id)
          | Entry.Project -> Handle.Set.empty
        in
        Handle.Set.union base (Handle.Set.of_list (Option.to_list (sponsor e.author)))
      in
      let posted =
        [ { kind = Message_posted { target; author = e.author; entry }; recipients = Handle.Set.diff followers mentioned } ]
      in
      let mentions =
        List.map
          (fun h ->
            { kind = Mentioned { target; author = e.author; entry }; recipients = Handle.Set.singleton h })
          (Handle.Set.elements mentioned)
      in
      (* Those a question now waits on, told even if they neither follow
         the task nor were mentioned (84jyqfmf §1.6). *)
      let asked =
        match (e.kind, target) with
        | Question, Entry.Task id -> (
            match State.find st id with
            | Some { Task.waiting = Some w; _ } when w.turn = Task.On && Handle.equal w.by e.author ->
                let rest = Handle.Set.diff (Handle.Set.diff w.on mentioned) followers in
                if Handle.Set.is_empty rest then [] else [ { kind = Asked { task = id; author = e.author; entry }; recipients = rest } ]
            | _ -> [])
        | _ -> []
      in
      finalize ~actor:(Some e.author) (posted @ mentions @ asked)

