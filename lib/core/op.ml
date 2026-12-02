(** Task operations (SPEC §4, O1–O10, O5b). Each operation is a pure function from
    a state to a new state plus the set of tasks it changed. The result is
    always checked against the invariants; an operation that would break one
    is rejected. *)

(** Who acts: a person, or an agent, through its agent host's marked
    client or not ([via_host]). A person marked as a host cannot be said
    (the server refuses such a request, 400). *)
type actor_kind = Human | Agent of { via_host : bool }

type ctx = {
  actor : Handle.t;
  now : Timestamp.t;
  is_member : Handle.t -> bool;  (** member or admin of the project *)
  kind : actor_kind;
}

(* This write may set the host's fields (vsvf20m2): a person's (a person
   has no host), or an agent's through its host's marked client. *)
let host_fields ctx = match ctx.kind with Human -> true | Agent { via_host } -> via_host

type create = {
  title : string;
  description : string;
  owner : Handle.t option;  (** defaults to the actor *)
  parent : Id.t option;
  depends_on : Id.Set.t;
  priority : Task.priority option;
  labels : Task.String_set.t;
  due : Date.t option;
  links : Task.link list;
  acceptance : string option;
  watchers : Handle.Set.t;
  fields : string Task.String_map.t;
  reviewers : Handle.Set.t option;
      (** [None]: the server's default, its parent's, or the project's at the
          top level (a7fbb3f9) *)
}

let create ~title ~description ?owner ?parent ?(depends_on = Id.Set.empty) ?priority
    ?(labels = Task.String_set.empty) ?due ?(links = []) ?acceptance
    ?(watchers = Handle.Set.empty) ?(fields = Task.String_map.empty) ?reviewers () =
  {
    title; description; owner; parent; depends_on; priority; labels; due; links;
    acceptance; watchers; fields; reviewers;
  }

type patch = {
  title : string option;
  description : string option;
  priority : Task.priority option;
  labels : Task.String_set.t option;
  due : Date.t option option;
  links : Task.link list option;
  acceptance : string option option;
  watchers : Handle.Set.t option;
  set_fields : (string * string) list;
  unset_fields : string list;
  reviewers : Handle.Set.t option;
}

let empty_patch =
  {
    title = None; description = None; priority = None; labels = None; due = None;
    links = None; acceptance = None; watchers = None; set_fields = []; unset_fields = [];
    reviewers = None;
  }

type t =
  | Create of { id : Id.t; task : create }
  | Edit of { task : Id.t; patch : patch }
  | Move of { task : Id.t; parent : Id.t option }
  | Dep_add of { dependent : Id.t; prereq : Id.t }
  | Dep_rm of { dependent : Id.t; prereq : Id.t }
  | Start of Id.t
  | Release of Id.t  (** O5c: give back a started task, in_progress -> todo. *)
  | Assign of { task : Id.t; owner : Handle.t; steal : bool }
  | Claim of { task : Id.t; steal : bool }
      (** O5b: assign to the actor and start, atomically. *)
  | Complete of { task : Id.t; force : bool; reason : string option }
      (** With reviewers, submits it for review (In_review), or, once they
          all approved, completes it. *)
  | Review of { task : Id.t; approve : bool }
      (** O13: a reviewer's verdict on a task in review. *)
  | Reopen of { task : Id.t; reason : string }
  | Cancel of { task : Id.t; reason : string }
  | Delete of Id.t
  | Give_up of { task : Id.t; reason : string }
  | Lift of Id.t
  | Host of { task : Id.t; updates : Hosted.update list }

let name = function
  | Create _ -> "create"
  | Edit _ -> "edit"
  | Move _ -> "move"
  | Dep_add _ -> "dep_add"
  | Dep_rm _ -> "dep_rm"
  | Start _ -> "start"
  | Release _ -> "release"
  | Assign _ -> "assign"
  | Claim _ -> "claim"
  | Complete _ -> "complete"
  | Review _ -> "review"
  | Reopen _ -> "reopen"
  | Cancel _ -> "cancel"
  | Delete _ -> "delete"
  | Give_up _ -> "give_up"
  | Lift _ -> "lift"
  | Host _ -> "host"

(** The task the operation is about. *)
let subject = function
  | Create { id; _ } -> id
  | Edit { task; _ }
  | Move { task; _ }
  | Assign { task; _ }
  | Claim { task; _ }
  | Complete { task; _ }
  | Review { task; _ }
  | Reopen { task; _ }
  | Cancel { task; _ }
  | Give_up { task; _ }
  | Host { task; _ } ->
      task
  | Dep_add { dependent; _ } | Dep_rm { dependent; _ } -> dependent
  | Start id | Release id | Delete id | Lift id -> id

type error =
  | Not_found of Id.t
  | Already_exists of Id.t
  | Not_member of Handle.t
  | Not_owner of { task : Id.t; owner : Handle.t }
  | Host_fields_by_host of Id.t
  | Hosted_right of { task : Id.t; reason : string }
  | Hosted_stale of { task : Id.t; reason : string }
  | Not_yours of { task : Id.t; op : string }
      (** an agent's operation on a task outside the subtrees it owns
          (qcx8sb59) *)
      (** an agent's write of the host's fields, without its host's mark *)
  | Steal_required of { task : Id.t; owner : Handle.t }
  | Not_ready of { task : Id.t; unsatisfied : (Id.t * State.Prereq.t) list }
  | Precondition of { task : Id.t; reason : string; field : string option }
  | Invariant of Validate.violation list

let pp_error ppf e =
  let f fmt = Format.fprintf ppf fmt in
  match e with
  | Not_found id -> f "task %a not found" Id.pp id
  | Already_exists id -> f "task %a already exists" Id.pp id
  | Not_member h -> f "%a is not a member of the project" Handle.pp h
  | Not_owner { task; owner } ->
      f "only the owner of %a (%a) can do this; take the task first" Id.pp task Handle.pp owner
  | Host_fields_by_host task ->
      f "%a: an agent's host. fields are written by its agent host only (its marked client)" Id.pp task
  | Not_yours { task; op } ->
      f "%a is not yours: an agent may %s only a task in a subtree it owns (ask its owner, or have it assigned to you)"
        Id.pp task op
  | Steal_required { task; owner } ->
      f "%a is in progress and owned by %a; use steal to take it over" Id.pp task Handle.pp owner
  | Not_ready { task; unsatisfied } ->
      f "%a is not ready: %a" Id.pp task
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
           (fun ppf (id, s) -> Format.fprintf ppf "%a (%s)" Id.pp id (State.Prereq.to_string s)))
        unsatisfied
  | Precondition { task; reason; _ } -> f "%a: %s" Id.pp task reason
  | Hosted_right { task; reason } -> f "%a: the host's value: %s" Id.pp task reason
  | Hosted_stale { task; reason } -> f "%a: the host's value changed: %s" Id.pp task reason
  | Invariant vs ->
      f "rejected, invariants would break: %a"
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf "; ")
           Validate.pp_violation)
        vs

type change = { upserted : Id.Set.t; deleted : Id.Set.t }

let no_change = { upserted = Id.Set.empty; deleted = Id.Set.empty }
let is_noop c = Id.Set.is_empty c.upserted && Id.Set.is_empty c.deleted

(* A small transaction over a state, recording what changed. *)
type tx = { st : State.t; change : change }

let put tx (t : Task.t) =
  { st = State.add tx.st t; change = { tx.change with upserted = Id.Set.add t.id tx.change.upserted } }

let put_opt tx = function None -> tx | Some t -> put tx t

let del tx id =
  {
    st = State.remove tx.st id;
    change =
      {
        upserted = Id.Set.remove id tx.change.upserted;
        deleted = Id.Set.add id tx.change.deleted;
      };
  }

let ( let* ) = Result.bind
let precondition ?field task reason = Error (Precondition { task; reason; field })

let get st id = match State.find st id with Some t -> Ok t | None -> Error (Not_found id)

let check_member ctx h = if ctx.is_member h then Ok () else Error (Not_member h)

let check_members ctx hs =
  Handle.Set.fold (fun h acc -> let* () = acc in check_member ctx h) hs (Ok ())

let check_reason task what = function
  | r when Text.is_blank r -> precondition ~field:"reason" task (what ^ " requires a reason")
  | _ -> Ok ()

let check_owner ctx (t : Task.t) =
  if Handle.equal t.owner ctx.actor then Ok ()
  else Error (Not_owner { task = t.id; owner = t.owner })

let check_leaf st (t : Task.t) =
  if State.is_leaf st t.id then Ok () else precondition t.id "only leaf tasks can do this"

let check_not_terminal st id what =
  if Eff.is_terminal (State.eff st id) then
    precondition id (Printf.sprintf "cannot %s a task that is %s" what (Eff.to_string (State.eff st id)))
  else Ok ()

(* SPEC §3.2: a task about to gain a child. Returns the converted parent if
   its stored status must change. *)
let prepare_new_parent st pid =
  let* p = get st pid in
  if State.is_leaf st pid then
    match (Task.status p) with
    | Todo | In_progress -> Ok (Some { p with state = Open })
    | In_review -> precondition pid "cannot add a child to a task in review"
    | Open -> Ok None
    | Done -> precondition pid "cannot add a child to a done leaf; reopen it first"
    | Cancelled -> precondition pid "cannot add a child to a cancelled task"
  else if State.eff st pid = Eff.Cancelled then
    precondition pid "cannot add a child to a cancelled task"
  else Ok None

(* SPEC §3.2: a task that may just have lost its last child. *)
let after_detach tx = function
  | None -> tx
  | Some pid -> (
      match State.find tx.st pid with
      | Some p when State.is_leaf tx.st pid && (Task.status p) = Open -> put tx { p with state = Todo }
      | _ -> tx)

let closure ctx = { Task.at = ctx.now; by = ctx.actor }

(* A completion's or a submission's reason (Task.Stored): forced over the
   prerequisites still unsatisfied, with the reason given; with nothing to
   force past, the reason given kept as the close reason (7qc1qcd7, Ilias's
   choice: it was dropped, the caller believing it recorded), else plain.
   The forced constructor holds both (Task.Stored.forced); without a
   reason, the error check_force gives. *)
let completion_reason task (over, reason) : (Task.Stored.reason, error) result =
  if Id.Set.is_empty over then Ok (match reason with Some r when not (Text.is_blank r) -> Note r | _ -> Plain)
  else
    match Task.Stored.forced ~over ~reason:(Option.value reason ~default:"") with
    | Some f -> Ok (Forced f)
    | None -> check_reason task "forced completion" "" |> Result.map (fun () -> Task.Stored.Plain)

(* Its reason in review: carried to done by the last approval. *)
let review_reason (t : Task.t) : Task.Stored.reason =
  match t.state with In_review { reason } -> reason | _ -> Plain

(** A task in review whose reviewers changed (SPEC §3.2): verdicts of
    former reviewers dropped; with no reviewer left, back to its owner;
    every one left approving (and no pull request to merge), done. *)
let review_settled ctx (t : Task.t) =
  if (Task.status t) <> In_review then t
  else if Handle.Set.is_empty (Task.effective_reviewers t) then
    { t with state = In_progress; verdicts = [] }
  else
    let t =
      { t with verdicts = List.filter (fun (v : Task.verdict) -> Handle.Set.mem v.reviewer t.reviewers) t.verdicts }
    in
    (* Its close reason, if any, is the forced submission's. *)
    if Task.approved t && not (Task.awaits_merge t) then
      { t with state = Done { closure = closure ctx; reason = review_reason t } }
    else t

(* A task's owner changes (assign, a steal, a reassignment when its owner
   leaves): its host fields were the previous owner's host's state, dropped;
   a submission was its owner's, withdrawn (SPEC §3.2, 84jyqfmf §3.1). *)
let change_owner ctx (t : Task.t) owner =
  if Handle.equal t.owner owner then t
  else
    let t =
      { t with owner; fields = Task.Host.dropped_by Owner_change t.fields; hosted = Hosted.owner_changed t.hosted }
    in
    if (Task.status t) = In_review then
      { t with state = In_progress; verdicts = [] }
    else review_settled ctx t

let apply_patch (t : Task.t) (p : patch) : Task.t =
  let fields = List.fold_left (fun m (k, v) -> Task.String_map.add k v m) t.fields p.set_fields in
  let fields = List.fold_left (fun m k -> Task.String_map.remove k m) fields p.unset_fields in
  {
    t with
    title = Option.fold p.title ~none:t.title ~some:Text.normalize_line;
    description = Option.fold p.description ~none:t.description ~some:Text.normalize_body;
    priority = Option.value p.priority ~default:t.priority;
    labels = Option.value p.labels ~default:t.labels;
    due = Option.value p.due ~default:t.due;
    links = Option.value p.links ~default:t.links;
    acceptance =
      Option.fold p.acceptance ~none:t.acceptance ~some:(Option.map Text.normalize_body);
    watchers = Option.value p.watchers ~default:t.watchers;
    fields;
    reviewers = Option.value p.reviewers ~default:t.reviewers;
  }

(* An agent's rights (SPEC §4, Rights; qcx8sb59, rule set 2): it changes
   only the tasks of a subtree it owns. A person's are as before. *)
let owns_subtree st actor id =
  let rec go id =
    match State.find st id with
    | Some (t : Task.t) -> Handle.equal t.owner actor || (match t.parent with Some p -> go p | None -> false)
    | None -> false
  in
  go id

let may_change_as kind actor st id = match kind with Human -> true | Agent _ -> owns_subtree st actor id
let may_change ctx st id = may_change_as ctx.kind ctx.actor st id

(* An edit that only adds or removes its actor as a watcher: an agent may
   make it on any task (how it follows a prerequisite); it destroys
   nothing. "Only": the patch without its watchers is the empty one, which
   a field added to [patch] later cannot escape. *)
let self_watch ctx (t : Task.t) (p : patch) =
  { p with watchers = None } = empty_patch
  &&
  match p.watchers with
  | Some w ->
      let changed = Handle.Set.union (Handle.Set.diff w t.watchers) (Handle.Set.diff t.watchers w) in
      Handle.Set.subset changed (Handle.Set.singleton ctx.actor)
  | None -> false

(* The rule, per operation, on the task it names (and a move's or a
   creation's destination); what it changes on others indirectly (a
   parent's derived status, the export state leaving_done drops,
   notifications, a dependent's readiness) is allowed. *)
let rights ctx st op =
  match ctx.kind with
  | Human -> Ok ()
  | Agent _ -> (
      (* A task that does not exist is the operation's own error to say. *)
      let need id = if (not (State.mem st id)) || may_change ctx st id then Ok () else Error (Not_yours { task = id; op = name op }) in
      match op with
      | Create { task = { parent = None; _ }; _ } -> Ok ()
      | Create { task = { parent = Some p; _ }; _ } -> need p
      | Edit { task; patch } -> (
          match State.find st task with Some t when self_watch ctx t patch -> Ok () | _ -> need task)
      | Move { task; parent } -> (
          let* () = need task in
          match parent with Some p -> need p | None -> Ok ())
      | Dep_add { dependent; _ } | Dep_rm { dependent; _ } -> need dependent
      | Assign { task; _ } | Reopen { task; _ } | Cancel { task; _ } | Delete task -> need task
      (* Another's task nobody has started (todo, ready, no steal): an
         agent may make it its own (the dispatcher's claim); then it has
         an owner's rights over it. *)
      | Claim { task; steal } -> (
          if may_change ctx st task then Ok ()
          else
            match State.find st task with
            | Some t when (Task.status t) = Todo && (not steal) && State.readiness st task = Some State.Readiness.Ready -> Ok ()
            (* Started by another, without steal: the claim's own answer,
               steal_required (409), as for anyone: of concurrent claims the
               losers get it, which a dispatcher reads as "taken" (§8.2).
               Only the steal itself is refused as not yours. *)
            | Some t when (Task.status t) = In_progress && not steal -> Ok ()
            | _ -> need task)
      (* Owner-only already (start, release, complete), or a reviewer's
         (review). *)
      | Start _ | Release _ | Complete _ | Review _ -> Ok ()
      (* Its own rights, per update (run). *)
      | Host _ -> Ok ()
      (* A person's decision about the host's work (S6): never an agent's,
         its own task's included. *)
      | Give_up { task; _ } | Lift task -> Error (Not_yours { task; op = name op }))

(* O14 (g028244k's model 1.7): the host's typed writes. Who may write
   what, then what an operation could break and so is checked here, not
   by I11 (the pin's target, the mark on a root), then each update in
   order: a stale compare-and-set is [Hosted_stale], a step that is not an
   edge a precondition. *)
(* A slot's hosts (model 1.7): who may write the mark of root [r],
   wherever it goes (where it may go is a precondition of [host]). By the
   tree's top, on purpose wider than today's rule (another's task under a
   root gives its host that root's mark): a host may need to compare a
   slot its rule does not give it. And an occupant recorded on the stored
   mark: its owner's host, once an entitled host recorded it. *)
let rec tree_top st id = match State.find st id with Some (x : Task.t) -> (match x.parent with Some p -> tree_top st p | None -> id) | None -> id

let owns st me id = match State.find st id with Some (x : Task.t) -> Handle.equal x.owner me | None -> false

let recorded (r : Task.t) id = match r.hosted.slot with Some { occupants = Some { tasks; _ }; _ } -> Id.Set.mem id tasks | _ -> false

let slot_host st me (r : Task.t) =
  Handle.equal r.owner me
  || (match r.hosted.slot with Some { occupants = Some { tasks; _ }; _ } -> Id.Set.exists (owns st me) tasks | _ -> false)
  || Id.Map.exists
       (fun id (x : Task.t) -> Handle.equal x.owner me && (Id.equal (tree_top st id) r.id || x.hosted.pin = Some r.id))
       (State.tasks st)

(* A member of a marked slot [r]'s, for the slot's hosts' narrow right on
   [Unsettled_member] (coalesce-61's N1): under [r]'s tree top, pinned to
   [r], or recorded on its stored mark. *)
(* The marked roots [t] is a member of, without a scan of every root for
   each: its slot by today's rule (a pin reached through the climb, as
   Workstreams), its own pin, the marks recording it, and any marked root
   in its tree. *)
let member_of st (t : Task.t) =
  let find id =
    Option.map
      (fun (x : Task.t) -> { Climb.owner = x.owner; open_ = Climb.open_ (State.eff st x.id); parent = x.parent; pin = x.hosted.pin })
      (State.find st id)
  in
  let top = tree_top st t.id in
  let direct = List.filter_map (State.find st) (Climb.root ~find t.id :: Option.to_list t.hosted.pin) in
  let others =
    Id.Map.fold
      (fun _ (r : Task.t) acc -> if r.hosted.slot <> None && (recorded r t.id || Id.equal (tree_top st r.id) top) then r :: acc else acc)
      (State.tasks st) []
  in
  List.filter (fun (r : Task.t) -> r.hosted.slot <> None) (direct @ others)

let host ctx st tx task updates =
  let* t = get st task in
  let* () =
    match ctx.kind with
    | Human -> Error (Hosted_right { task; reason = "a person has no host (give up and lift are operations of their own)" })
    | Agent { via_host = false } -> Error (Host_fields_by_host task)
    | Agent { via_host = true } -> Ok ()
  in
  let me = ctx.actor in
  let owner = Handle.equal t.owner me in
  let visitor =
    Handle.Set.mem me t.reviewers || match t.waiting with Some w -> Handle.Set.mem me w.on | None -> false
  in
  (* A slot's root: a tree root, or a task some task is pinned to (a
     root its members keep after it was moved under another: its
     sandbox's key is still its own). *)
  let pinned_to = Id.Map.exists (fun _ (x : Task.t) -> x.hosted.pin = Some task) (State.tasks st) in
  (* Where today's rule stops a climb (Climb, as Workstreams): the
     parent another's, or the task open and its parent closed (R2 of the
     review of 7586056). *)
  let climb_stops =
    match Option.bind t.parent (State.find st) with
    | None -> true
    | Some (p : Task.t) ->
        let start_open = Climb.open_ (State.eff st task) in
        not (Climb.continues ~owner:t.owner ~start_open ~parent_owner:p.owner ~parent_open:(Climb.open_ (State.eff st p.id)))
  in
  (* Only a turn needs a slot root (it makes a sandbox). A volume that
     exists is compared wherever its key's task now sits (moved, its pin
     dropped at the switch: no rule gives it, but its owner's host lists
     it): [Occupants] makes its mark, and a task with a mark (or this
     batch's [Occupants]) takes every update but a turn, so it can still be
     compared and collected. *)
  let marked = t.hosted.slot <> None || List.exists (function Hosted.Occupants _ -> true | _ -> false) updates in
  let slot_root = pinned_to || climb_stops (* a tree root included: no parent *) in
  (* The sandbox's mark: its updates, one list for the right and the
     precondition, with no wildcard (the review of 9b19ad7: [Resetting]
     slipped through one), so that the next update is placed by hand. *)
  let mark_update : Hosted.update -> bool = function
    | Turn _ | Occupants _ | Compared _ | Collecting _ | Resetting _ | Collected _ | Not_collected _ -> true
    | Set_work _ | Add_told _ | Remove_told _ | Set_session _ | Set_pin _ | Set_verdict _ -> false
  in
  let slot_root_for (u : Hosted.update) =
    slot_root
    ||
    match u with
    | Turn _ -> false
    | Occupants _ -> true
    | Compared _ | Collecting _ | Resetting _ | Collected _ | Not_collected _ -> marked
    | Set_work _ | Add_told _ | Remove_told _ | Set_session _ | Set_pin _ | Set_verdict _ -> true
  in
  let sandbox_host = slot_host st me t in
  (* "Another's member, unsettled in this sandbox": said by a host of a
     marked slot it is a member of (the same [slot_host] as the mark's). *)
  let member_host = lazy (List.exists (slot_host st me) (member_of st t)) in
  let allowed : Hosted.update -> bool = function
    | Add_told k when Hosted.Told.visitor_key k -> owner || visitor
    | Add_told (Unsettled_member _) | Remove_told (Unsettled_member _) -> owner || Lazy.force member_host
    | Turn _ | Occupants _ | Compared _ | Collecting _ | Resetting _ | Collected _ | Not_collected _ -> owner || sandbox_host
    | Set_work _ | Add_told _ | Remove_told _ | Set_session _ | Set_pin _ | Set_verdict _ -> owner
  in
  let* () =
    match List.find_opt (fun u -> not (allowed u)) updates with
    | Some u -> Error (Hosted_right { task; reason = Hosted.update_name u ^ ": not this host's to write" })
    | None -> Ok ()
  in
  let* () =
    if List.exists (fun u -> mark_update u && not (slot_root_for u)) updates then
      precondition task "a turn goes on a slot's root (a tree root, a task others are pinned to, or one where today's rule stops a climb); the rest of a mark on a task with one"
    else Ok ()
  in
  let* () =
    match List.find_map (function Hosted.Set_pin (Some p) when not (State.mem st p) -> Some p | _ -> None) updates with
    | Some p -> precondition task (Printf.sprintf "pinned to %s, which does not exist" (Id.to_string p))
    | None -> Ok ()
  in
  let* hosted =
    List.fold_left
      (fun acc u ->
        let* h = acc in
        match Hosted.update ~round:t.round ~export_work:(Hosted.export_work (State.eff st task)) h u with
        | Ok h -> Ok h
        | Error (`Stale reason) -> Error (Hosted_stale { task; reason })
        | Error (`Refused reason) -> precondition task reason)
      (Ok t.hosted) updates
  in
  Ok (if Hosted.equal hosted t.hosted then tx else put tx { t with hosted })

let run ctx st op =
  let* () = rights ctx st op in
  let tx = { st; change = no_change } in
  match op with
  | Create { id; task = c } ->
      let* () = if State.mem st id then Error (Already_exists id) else Ok () in
      let owner = Option.value c.owner ~default:ctx.actor in
      let* () = check_member ctx owner in
      (* Host fields: its owner's (its host), set by no one else; an
         agent's, only through its host's marked client (vsvf20m2). *)
      let* () =
        if Task.String_map.exists (fun k _ -> Task.Host.is_key k) c.fields && not (Handle.equal owner ctx.actor) then
          Error (Not_owner { task = id; owner })
        else if Task.String_map.exists (fun k _ -> Task.Host.reserved k) c.fields && not (host_fields ctx) then
          Error (Host_fields_by_host id)
        else Ok ()
      in
      let* () = check_members ctx c.watchers in
      let* () = check_members ctx (Option.value c.reviewers ~default:Handle.Set.empty) in
      let* parent_update =
        match c.parent with None -> Ok None | Some p -> prepare_new_parent st p
      in
      let task =
        Task.make ~id:id ~title:(Text.normalize_line c.title)
          ~description:(Text.normalize_body c.description) ~owner
          ~created_at:ctx.now ~created_by:ctx.actor ?parent:c.parent ~depends_on:c.depends_on
          ?priority:c.priority ~labels:c.labels ?due:c.due ~links:c.links
          ?acceptance:(Option.map Text.normalize_body c.acceptance) ~watchers:c.watchers ~fields:c.fields
          ?reviewers:c.reviewers ()
      in
      Ok (put (put_opt tx parent_update) task)
  | Edit { task; patch } ->
      let* t = get st task in
      let touches p = List.exists (fun (k, _) -> p k) patch.set_fields || List.exists p patch.unset_fields in
      let* () = if touches Task.Host.is_key then check_owner ctx t else Ok () in
      (* An agent's, only through its host's marked client (vsvf20m2): the
         owner at the time of the write decides, whoever owned it before. *)
      let* () = if touches Task.Host.reserved && not (host_fields ctx) then Error (Host_fields_by_host task) else Ok () in
      let* () =
        match patch.watchers with
        | None -> Ok ()
        | Some ws -> check_members ctx (Handle.Set.diff ws t.watchers)
      in
      let* () =
        match patch.reviewers with
        | None -> Ok ()
        | Some rs -> check_members ctx (Handle.Set.diff rs t.reviewers)
      in
      let t' = apply_patch t patch in
      let t' = if patch.reviewers <> None then review_settled ctx t' else t' in
      Ok (if Task.equal t' t then tx else put tx t')
  | Move { task; parent } ->
      let* t = get st task in
      if Option.equal Id.equal t.parent parent then Ok tx
      else
        let* () =
          match parent with
          | Some p when Id.equal p task -> precondition task "a task cannot be its own parent"
          | _ -> Ok ()
        in
        let* parent_update =
          match parent with None -> Ok None | Some p -> prepare_new_parent st p
        in
        (* Under its new ancestors' review (a7fbb3f9): the open leaves moved
           take the reviewers of the new parent and its ancestors that they
           lack, as a subtask created there would. Adding is always safe (no
           admin needed); a leaf in review then waits for them too. *)
        let inherited =
          match parent with
          | None -> Handle.Set.empty
          | Some p ->
              List.fold_left
                (fun acc a -> match State.find st a with Some x -> Handle.Set.union acc x.reviewers | None -> acc)
                Handle.Set.empty (p :: State.ancestors st p)
              (* Not those who can no longer review (as at creation). *)
              |> Handle.Set.filter ctx.is_member
        in
        let open_leaf id = State.is_leaf st id && not (Eff.is_terminal (State.eff st id)) in
        let add (x : Task.t) =
          if Handle.Set.subset inherited x.reviewers then x else { x with reviewers = Handle.Set.union x.reviewers inherited }
        in
        let moved = { t with parent } in
        let moved = if open_leaf task then add moved else moved in
        let tx = put (put_opt tx parent_update) moved in
        let tx =
          List.fold_left
            (fun tx d -> if open_leaf d then put tx (add (State.get st d)) else tx)
            tx (State.descendants st task)
        in
        Ok (after_detach tx t.parent)
  | Dep_add { dependent; prereq } ->
      let* t = get st dependent in
      let* _ = get st prereq in
      let* () =
        if Id.equal dependent prereq then precondition dependent "a task cannot depend on itself"
        else Ok ()
      in
      let* () = check_not_terminal st dependent "add a prerequisite to" in
      if Id.Set.mem prereq t.depends_on then Ok tx
      else Ok (put tx { t with depends_on = Id.Set.add prereq t.depends_on })
  | Dep_rm { dependent; prereq } ->
      let* t = get st dependent in
      if Id.Set.mem prereq t.depends_on then
        Ok (put tx { t with depends_on = Id.Set.remove prereq t.depends_on })
      else
        precondition dependent (Printf.sprintf "does not depend on %s" (Id.to_string prereq))
  | Start id ->
      let* t = get st id in
      let* () = check_leaf st t in
      (* From todo; or, its owner withdrawing it from review (the round
         ends: its verdicts, and its forced submission, with it). *)
      let* () =
        if (Task.status t) = Todo || (Task.status t) = In_review then Ok ()
        else precondition id ("cannot start a task that is " ^ Task.status_to_string (Task.status t))
      in
      let* () = check_owner ctx t in
      if (Task.status t) = In_review then
        Ok (put tx { t with state = In_progress; verdicts = [] })
      else Ok (put tx { t with state = In_progress })
  | Release id ->
      let* t = get st id in
      let* () = check_leaf st t in
      let* () =
        if (Task.status t) = In_progress then Ok ()
        else precondition id ("cannot give back a task that is " ^ Task.status_to_string (Task.status t))
      in
      let* () = check_owner ctx t in
      Ok (put tx { t with state = Todo })
  | Assign { task; owner; steal } ->
      let* t = get st task in
      let* () = check_not_terminal st task "assign" in
      let* () = check_member ctx owner in
      if Handle.equal t.owner owner then Ok tx
      else
        let* () =
          if
            State.is_leaf st task && (Task.status t) = In_progress
            && (not (Handle.equal t.owner ctx.actor))
            && not steal
          then Error (Steal_required { task; owner = t.owner })
          else Ok ()
        in
        Ok (put tx (change_owner ctx t owner))
  | Claim { task; steal } ->
      (* SPEC §4 O5b: [take] then [start] as one operation, so that of two
         concurrent claims of a todo task exactly one wins (the loser's
         re-application, §8.2, finds the task in progress). *)
      let* t = get st task in
      let* () = check_leaf st t in
      let* () = check_member ctx ctx.actor in
      (match (Task.status t) with
      | Todo -> Ok (put tx { (change_owner ctx t ctx.actor) with state = In_progress })
      | In_progress when Handle.equal t.owner ctx.actor -> Ok tx
      | In_progress when steal -> Ok (put tx (change_owner ctx t ctx.actor))
      | In_progress -> Error (Steal_required { task; owner = t.owner })
      | In_review when Handle.equal t.owner ctx.actor -> Ok tx
      | In_review | Open | Done | Cancelled ->
          precondition task ("cannot claim a task that is " ^ Task.status_to_string (Task.status t)))
  | Complete { task; force; reason } ->
      let* t = get st task in
      let* () = check_leaf st t in
      let* () = check_not_terminal st task "complete" in
      let* () = check_owner ctx t in
      let unsatisfied =
        List.filter (fun (_, s) -> s <> State.Prereq.Satisfied) (State.prereqs st task)
      in
      let check_force () =
        match (unsatisfied, force) with
        | [], _ -> Ok ()
        | _ :: _, false -> Error (Not_ready { task; unsatisfied })
        | _ :: _, true -> check_reason task "forced completion" (Option.value reason ~default:"")
      in
      (* The unsatisfied prerequisites (forced past), and the reason given. *)
      let forced () = (Id.Set.of_list (List.map fst unsatisfied), Option.map Text.normalize_body reason) in
      if (Task.status t) = In_review then
        if not (Task.approved t) then
          precondition task "already in review: withdraw it (start) to change it and submit it again"
        else
          match review_reason t with
          | Forced f ->
              (* Forced when submitted: its reason stands, over what is
                 still unsatisfied now; if nothing is any more, it is kept
                 as the close reason all the same (a reason given is never
                 dropped, 7qc1qcd7), [forced_over] empty. *)
              let over = Id.Set.of_list (List.map fst unsatisfied) in
              let* reason = completion_reason task (over, Some f.reason) in
              Ok (put tx { t with state = Done { closure = closure ctx; reason } })
          | (Plain | Note _) as submitted ->
              let* () = check_force () in
              let* reason = completion_reason task (forced ()) in
              (* A reason given at the submission stands, unless this
                 completion gives one. *)
              let reason = match (reason, submitted) with Task.Stored.Plain, Note _ -> submitted | r, _ -> r in
              Ok (put tx { t with state = Done { closure = closure ctx; reason } })
      else
        let* () = check_force () in
        let* reason = completion_reason task (forced ()) in
        if Handle.Set.is_empty (Task.effective_reviewers t) then
          Ok (put tx { t with state = Done { closure = closure ctx; reason } })
        else
          (* Submitted for review: a new round, earlier verdicts cleared; a
             forced submission keeps its force and reason to the end. *)
          Ok (put tx { t with state = In_review { reason }; verdicts = []; round = t.round + 1 })
  | Review { task; approve } ->
      let* t = get st task in
      let* () = check_leaf st t in
      let* () =
        if (Task.status t) = In_review then Ok ()
        else precondition task ("cannot review a task that is " ^ Task.status_to_string (Task.status t))
      in
      let* () =
        if Handle.Set.mem ctx.actor t.reviewers then Ok ()
        else precondition task (Handle.to_string ctx.actor ^ " is not a reviewer of it")
      in
      let* () =
        if Handle.equal ctx.actor t.owner then precondition task "its owner does not review its own work" else Ok ()
      in
      let verdicts =
        List.filter (fun (v : Task.verdict) -> not (Handle.equal v.reviewer ctx.actor)) t.verdicts
        @ [ { Task.reviewer = ctx.actor; approve; at = ctx.now } ]
      in
      let t = { t with verdicts } in
      (* Changes requested: back to its owner, the round's force with it
         (the verdicts kept, for the record). *)
      if not approve then Ok (put tx { t with state = In_progress })
      else if Task.approved t && not (Task.awaits_merge t) then
        (* The last approval completes it, unless a pull request is still to
           be merged (its host completes it then); its close reason, if any,
           is its forced submission's. *)
        Ok (put tx { t with state = Done { closure = closure ctx; reason = review_reason t } })
      else Ok (put tx t)
  | Reopen { task; reason } ->
      let* t = get st task in
      let* () = check_leaf st t in
      let* () =
        if (Task.status t) = Done then Ok () else precondition task "only done tasks can be reopened"
      in
      let* () = check_reason task "reopen" reason in
      (* A question asked before it was closed, kept by a store from
         before 1berpftx (ending now closes it): stale, cleared. One asked
         since, on the done task, is still open. The same second (a
         question asked and the task completed within it, by a script) is
         taken as before the close, and cleared: the safe side, as a
         question on a done task is rare and can be asked again. *)
      let waiting =
        match (t.waiting, Task.closed t) with
        | Some w, Some c when Timestamp.compare w.since c.at <= 0 -> None
        | w, _ -> w
      in
      Ok
        (put tx
           { t with state = Todo; waiting })
  | Cancel { task; reason } ->
      let* t = get st task in
      let* () = check_not_terminal st task "cancel" in
      let* () = check_reason task "cancel" reason in
      let cancel (t : Task.t) via =
        {
          t with
          state =
            Cancelled
              {
                closure = closure ctx;
                reason = Text.normalize_body reason;
                via;
                (* A forced submission's prerequisites, kept as a record;
                   its reason is the cancellation's now. *)
                over = Task.forced_over t;
              };
        }
      in
      let tx = put tx (cancel t None) in
      Ok
        (List.fold_left
           (fun tx d ->
             if Eff.is_terminal (State.eff st d) then tx
             else put tx (cancel (State.get st d) (Some task)))
           tx (State.descendants st task))
  | Host { task; updates } -> host ctx st tx task updates
  | Give_up { task; reason } ->
      let* () = check_reason task "giving the work up" reason in
      let* t = get st task in
      let hosted = Hosted.given_up ~by:ctx.actor t.hosted in
      Ok (if Hosted.equal hosted t.hosted then tx else put tx { t with hosted })
  | Lift task -> (
      let* t = get st task in
      match Hosted.lifted t.hosted with
      | Some hosted -> Ok (put tx { t with hosted })
      | None -> precondition task "its work is not refused: nothing to lift")
  | Delete id ->
      let* t = get st id in
      let* () = check_leaf st t in
      let deps = State.dependents st id in
      let* () =
        if Id.Set.is_empty deps then Ok ()
        else
          precondition id
            (Printf.sprintf "other tasks depend on it: %s"
               (String.concat ", " (List.map Id.to_string (Id.Set.elements deps))))
      in
      Ok (after_detach (del tx id) t.parent)

(** Apply an operation. On success, returns the new state and what changed.
    A no-op (e.g. assigning a task to its current owner) returns the input
    state and an empty change. *)
(* Operations that can change the constraint graph's edges (parent or
   dependency edges, or which tasks are leaves) and thus create a cycle.
   Status changes, edits and edge removals cannot. *)
let may_create_cycle = function
  | Create { task = { parent = None; depends_on; _ }; _ } -> not (Id.Set.is_empty depends_on)
  | Create _ | Move _ | Dep_add _ | Delete _ -> true
  | Edit _ | Dep_rm _ | Start _ | Release _ | Assign _ | Claim _ | Complete _ | Review _ | Reopen _ | Cancel _ | Host _
  | Give_up _ | Lift _ -> false

(* The properties every operation's result keeps, whatever the operation:
   each a sentence, applied in one place ([keep]) to every task carrying
   the state it concerns (few), comparing the effective status before and
   after, so that there is no set of candidates to get wrong and a new
   operation cannot forget one. *)

(* No exit from done keeps the export (22he4gt9): a task whose effective
   status was done and is not loses its export state
   (Task.Host.No_longer_done): a reopen, a reopen below it, a new child, a
   move in or out, a deletion. *)
let leaving_done before tx =
  Id.Map.fold
    (fun id (t : Task.t) tx ->
      if
        Task.Host.has_export_state t.fields
        && State.mem before id
        && State.eff before id = Eff.Done
        && State.eff tx.st id <> Eff.Done
      then put tx { t with fields = Task.Host.dropped_by No_longer_done t.fields }
      else tx)
    (State.tasks tx.st) tx

(* Ending closes the question (1berpftx): a task whose effective status
   becomes terminal (done, or cancelled, itself or by an ancestor) has its
   open question closed. Its asker is told (closed); those it waited on no
   longer find it in their waiting lists. A question asked on a task
   already done is not touched: it is asked of what is done. *)
let ending_closes_its_question before tx =
  Id.Map.fold
    (fun id (t : Task.t) tx ->
      if
        t.waiting <> None
        && State.mem before id
        && (not (Eff.is_terminal (State.eff before id)))
        && Eff.is_terminal (State.eff tx.st id)
      then put tx { t with waiting = None }
      else tx)
    (State.tasks tx.st) tx

let keep before tx = List.fold_left (fun tx property -> property before tx) tx [ leaving_done; ending_closes_its_question ]

(* The one exit of every state the core hands back (jarb2423): the
   post-rules ([keep]: no task leaves done with its export state, no task
   ends with an open question), then the check. [apply] and [leave] go
   through it; nothing else here returns a state. *)
let finish before tx ~check =
  let tx = if is_noop tx.change then tx else keep before tx in
  if is_noop tx.change then Ok { st = before; change = no_change }
  else match check tx.st with [] -> Ok tx | vs -> Error vs

let apply ctx st op =
  let* tx = run ctx st op in
  (* [cycles:false] skips the constraint-graph check (I4), only needed when
     parent or dependency edges, or the set of leaves, changed. *)
  match finish st tx ~check:(Invariants.violations ~cycles:(may_create_cycle op)) with
  | Ok tx -> Ok (tx.st, tx.change)
  | Error vs -> Error (Invariant vs)

(* C1's wipe (g028244k's model §6; 80f2dfbq, 7b1b): every task's typed
   value emptied but for the people's decisions in it (Hosted.wiped), for
   a switch after going back. A person's, never an
   agent's (as O15, O16); the server asks for a project admin and every
   agent host of the project stopped. *)
let wipe_hosted ctx st =
  match ctx.kind with
  | Agent _ -> Error `Not_a_person
  | Human -> (
      let tx =
        Id.Map.fold
          (fun _ (x : Task.t) tx ->
            let hosted = Hosted.wiped x.hosted in
            if Hosted.equal hosted x.hosted then tx else put tx { x with hosted })
          (State.tasks st) { st; change = no_change }
      in
      match finish st tx ~check:Validate.violations with
      | Error vs -> Error (`Invalid vs)
      | Ok tx -> Ok (tx.st, List.map (State.get tx.st) (Id.Set.elements tx.change.upserted)))

(** [h] leaves the project, or may no longer work on it (SPEC §1.3: removed,
    made a viewer, disabled): the tasks that change, each with what changed
    (for a note), and the new state, checked.
    - its open tasks go to [reassign_to] (as by assign: {!change_owner});
      without it, [`Holds_tasks] when it has any, unless [keep_tasks]
      (disabling before anyone was named: they stay its own, said so);
    - it is no longer a watcher, nor a reviewer (tasks in review settle);
    - questions waiting only on it turn back to their asker; others stop
      waiting on it. *)
let leave ctx st ?reassign_to ~keep_tasks h =
    let open_owned =
      List.filter_map
        (fun (x : Task.t) ->
          if Handle.equal x.owner h && not (Eff.is_terminal (State.eff st x.id)) then Some x.id else None)
        (List.map snd (Id.Map.bindings (State.tasks st)))
    in
    match (open_owned, reassign_to) with
    | _ :: _, None when not keep_tasks -> Error (`Holds_tasks open_owned)
    | _ ->
        let changed =
          List.filter_map
            (fun (x : Task.t) ->
              let said = ref [] in
              let say s = said := s :: !said in
              let x' = x in
              let x' =
                match reassign_to with
                | None when keep_tasks && List.exists (Id.equal x.id) open_owned ->
                    (* Disabled before anyone was named (SPEC §1.3): it
                       stays its own, said so. *)
                    say "its owner can no longer work on it: assign it to someone";
                    x'
                | Some k when List.exists (Id.equal x.id) open_owned ->
                    say (Printf.sprintf "it is now %s's" (Handle.to_string k));
                    let x'' = change_owner ctx x' k in
                    if (Task.status x'') <> (Task.status x') then say ("the task is now " ^ Task.status_to_string (Task.status x''));
                    x''
                | _ -> x'
              in
              let x' =
                if Handle.Set.mem h x'.watchers then (
                  say "no longer a watcher";
                  { x' with watchers = Handle.Set.remove h x'.watchers })
                else x'
              in
              let x' =
                if Handle.Set.mem h x'.reviewers then (
                  say "no longer a reviewer";
                  let x'' = review_settled ctx { x' with reviewers = Handle.Set.remove h x'.reviewers } in
                  if (Task.status x'') <> (Task.status x') then
                    say ("the task is now " ^ Task.status_to_string (Task.status x''));
                  x'')
                else x'
              in
              let x' =
                match x'.waiting with
                | Some w when Handle.Set.mem h w.on ->
                    let on = Handle.Set.remove h w.on in
                    if Handle.Set.is_empty on then (
                      say (Printf.sprintf "the question waiting on it is %s's again: ask someone else, or close it" (Handle.to_string w.by));
                      { x' with waiting = Some { w with turn = Task.By } })
                    else (
                      say "the question no longer waits on it";
                      { x' with waiting = Some { w with on } })
                | _ -> x'
              in
              if Task.equal x x' && !said = [] then None else Some (x', List.rev !said))
            (List.map snd (Id.Map.bindings (State.tasks st)))
        in
        (* Through the one exit (jarb2423): [keep]'s rules may change more
           tasks (an ended task's question closed; the export state of one
           no longer done dropped, which a leave never does today: it only
           settles tasks into done); each of those said too. *)
        let tx = List.fold_left (fun tx (x, _) -> put tx x) { st; change = no_change } changed in
        match finish st tx ~check:Validate.violations with
        | Error vs -> Error (`Invalid vs)
        | Ok tx ->
        let said_of id = match List.find_opt (fun ((x : Task.t), _) -> Id.equal x.id id) changed with Some (_, s) -> s | None -> [] in
        (* What keep changed, against leave's own version of the task (or
           the task as it was, if leave did not change it): an owner change's
           dropped fields are leave's, said by it. *)
        let by_keep id =
          let base =
            match List.find_opt (fun ((x : Task.t), _) -> Id.equal x.id id) changed with
            | Some (x, _) -> Some x
            | None -> State.find st id
          in
          let after = State.get tx.st id in
          match base with
          | None -> []
          | Some b ->
              (if b.waiting <> None && after.waiting = None then [ "its question closed: the task ended" ] else [])
              @
              if Task.Host.has_export_state b.fields && not (Task.Host.has_export_state after.fields) then
                [ "its export state dropped: no longer done" ]
              else []
        in
        Ok (tx.st, List.map (fun id -> (State.get tx.st id, said_of id @ by_keep id)) (Id.Set.elements tx.change.upserted))
