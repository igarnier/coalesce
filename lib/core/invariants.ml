(** Store invariants I1–I11 and warnings W1–W5 (SPEC §3.6). *)

type violation =
  | Malformed of { task : Id.t; field : string; reason : string }  (** I1 *)
  | Dangling_parent of { task : Id.t; parent : Id.t }  (** I2 *)
  | Dangling_dep of { task : Id.t; prereq : Id.t }  (** I2 *)
  | Self_dep of Id.t  (** I2 *)
  | Parent_cycle of Id.t list  (** I3 *)
  | Dep_ancestry of { dependent : Id.t; prereq : Id.t }  (** I4 *)
  | Dep_cycle of Constraint.node list  (** I4 *)
  | Status_kind of { task : Id.t; status : Task.status; leaf : bool }  (** I5 *)
  | Live_under_cancelled of { task : Id.t; cancelled : Id.t }  (** I6 *)
  | Closure_mismatch of Id.t  (** I7 *)
  | Missing_close_reason of Id.t  (** I8 *)
  | Review_state of { task : Id.t; reason : string }  (** I9 *)
  | Bad_cancelled_via of { task : Id.t; via : Id.t }  (** I10 *)
  | Hosted_state of { task : Id.t; reason : string }  (** I11 *)

type warning =
  | Unknown_principal of { task : Id.t; field : string; handle : Handle.t }  (** W1 *)
  | Done_with_unsatisfied of { task : Id.t; prereqs : Id.t list }  (** W2 *)
  | Not_member of { task : Id.t; field : string; handle : Handle.t }  (** W3 *)
  | Reviewer_missing of { task : Id.t; ancestor : Id.t; reviewers : Handle.t list }  (** W4 *)
  | Stale_pr of Id.t  (** W5 *)

let invariant = function
  | Malformed _ -> "I1"
  | Dangling_parent _ | Dangling_dep _ | Self_dep _ -> "I2"
  | Parent_cycle _ -> "I3"
  | Dep_ancestry _ | Dep_cycle _ -> "I4"
  | Status_kind _ -> "I5"
  | Live_under_cancelled _ -> "I6"
  | Closure_mismatch _ -> "I7"
  | Missing_close_reason _ -> "I8"
  | Review_state _ -> "I9"
  | Bad_cancelled_via _ -> "I10"
  | Hosted_state _ -> "I11"

let code = function
  | Malformed _ -> "malformed"
  | Dangling_parent _ -> "dangling_parent"
  | Dangling_dep _ -> "dangling_dep"
  | Self_dep _ -> "self_dep"
  | Parent_cycle _ -> "parent_cycle"
  | Dep_ancestry _ -> "dep_ancestry"
  | Dep_cycle _ -> "dep_cycle"
  | Status_kind _ -> "status_kind"
  | Live_under_cancelled _ -> "live_under_cancelled"
  | Closure_mismatch _ -> "closure_mismatch"
  | Missing_close_reason _ -> "missing_close_reason"
  | Review_state _ -> "review_state"
  | Bad_cancelled_via _ -> "bad_cancelled_via"
  | Hosted_state _ -> "hosted_state"

let pp_ids = Format.pp_print_list ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ") Id.pp

let pp_violation ppf v =
  let f fmt = Format.fprintf ppf fmt in
  match v with
  | Malformed { task; field; reason } -> f "%a: field %s: %s" Id.pp task field reason
  | Dangling_parent { task; parent } -> f "%a: parent %a does not exist" Id.pp task Id.pp parent
  | Dangling_dep { task; prereq } -> f "%a: prerequisite %a does not exist" Id.pp task Id.pp prereq
  | Self_dep t -> f "%a depends on itself" Id.pp t
  | Parent_cycle ids -> f "parent cycle: %a" pp_ids ids
  | Dep_ancestry { dependent; prereq } ->
      f "%a depends on %a, its ancestor or descendant" Id.pp dependent Id.pp prereq
  | Dep_cycle nodes -> f "dependency cycle: %a" Constraint.pp_cycle nodes
  | Status_kind { task; status; leaf } ->
      f "%a: status %s is not valid for %s task" Id.pp task (Task.status_to_string status)
        (if leaf then "a leaf" else "an internal")
  | Live_under_cancelled { task; cancelled } ->
      f "%a is not terminal but its ancestor %a is cancelled" Id.pp task Id.pp cancelled
  | Closure_mismatch t -> f "%a: closed_at/closed_by must be set exactly when closed" Id.pp t
  | Missing_close_reason t -> f "%a: close_reason is required" Id.pp t
  | Review_state { task; reason } -> f "%a: review: %s" Id.pp task reason
  | Bad_cancelled_via { task; via } -> f "%a: cancelled via %a, but not cancelled" Id.pp task Id.pp via
  | Hosted_state { task; reason } -> f "%a: hosted: %s" Id.pp task reason

let pp_warning ppf = function
  | Unknown_principal { task; field; handle } ->
      Format.fprintf ppf "%a: %s %a is not a known principal" Id.pp task field Handle.pp handle
  | Done_with_unsatisfied { task; prereqs } ->
      Format.fprintf ppf "%a is done but prerequisites are not: %a" Id.pp task pp_ids prereqs
  | Not_member { task; field; handle } ->
      Format.fprintf ppf "%a: %s %a is not a member of the project" Id.pp task field Handle.pp handle
  | Reviewer_missing { task; ancestor; reviewers } ->
      Format.fprintf ppf "%a lacks reviewers of its ancestor %a: %a (its completion escapes their review)" Id.pp task
        Id.pp ancestor
        (Format.pp_print_list ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ") Handle.pp)
        reviewers
  | Stale_pr task ->
      Format.fprintf ppf
        "%a is not done but carries host.pr, the merge gate of work done: stale, so that pull request's merge would \
         close it (22he4gt9). Remove it with the agent's token: coalesce task edit %a --unset host.pr --as-host"
        Id.pp task Id.pp task

(* I1 *)
let check_fields (t : Task.t) =
  let bad field reason = Some (Malformed { task = t.id; field; reason }) in
  List.filter_map Fun.id
    [
      (if Text.is_blank t.title then bad "title" "must not be empty"
       else if not (Text.is_single_line t.title) then bad "title" "must be a single line"
       else
         match Text.utf8_length t.title with
         | None -> bad "title" "invalid UTF-8"
         | Some n when n > Task.max_title_length ->
             bad "title" (Printf.sprintf "longer than %d characters" Task.max_title_length)
         | Some _ -> None);
      (if Text.is_blank t.description then bad "description" "must not be empty"
       else if not (Text.is_valid_utf8 t.description) then bad "description" "invalid UTF-8"
       else None);
      (match Task.String_set.find_first_opt (fun l -> not (Task.is_valid_label l)) t.labels with
      | Some l -> bad "labels" (Printf.sprintf "invalid label %S" l)
      | None -> None);
      (match
         Task.String_map.fold
           (fun k _ acc -> if Task.is_valid_field_key k then acc else Some k)
           t.fields None
       with
      | Some k -> bad "fields" (Printf.sprintf "invalid key %S" k)
      | None -> None);
      (if
         List.exists
           (fun (l : Task.link) -> Text.is_blank l.target || not (Text.is_single_line l.target))
           t.links
       then bad "links" "targets must be non-empty single lines"
       else None);
      (match Task.close_reason t with
      | Some r when Text.is_blank r -> bad "close_reason" "must not be empty when present"
      | Some r when not (Text.is_valid_utf8 r) -> bad "close_reason" "invalid UTF-8"
      | _ -> None);
      (match t.acceptance with
      | Some a when not (Text.is_valid_utf8 a) -> bad "acceptance" "invalid UTF-8"
      | _ -> None);
      (match Task.String_map.fold (fun k v acc -> if Text.is_valid_utf8 v then acc else Some k) t.fields None with
      | Some k -> bad "fields" (Printf.sprintf "value of %S: invalid UTF-8" k)
      | None -> None);
      (if List.exists (fun (l : Task.link) -> not (Text.is_valid_utf8 l.target)) t.links then bad "links" "invalid UTF-8"
       else None);
      (match t.waiting with
      | Some w -> (
          if Handle.Set.is_empty w.on then bad "waiting" "on no one"
          else if Handle.Set.mem w.by w.on then bad "waiting" "on the one who asked"
          else
            match Entry.check_choices Entry.Question w.choices with
            | Error e -> bad "waiting" ("choices: " ^ e)
            | Ok () -> None)
      | None -> None);
      (* A forced submission's or a closure's state only on a task in
         review, done or cancelled: the state's type (Task.Stored), and
         Task.state_of_flat for a record read (fn442ta6). *)
    ]

(* I9: a task in review has reviewers other than its owner and has been
   submitted (round >= 1); its verdicts are by its reviewers, one each;
   the round count is never negative. *)
let check_review (t : Task.t) =
  let bad reason = Some (Review_state { task = t.id; reason }) in
  let by = List.map (fun (v : Task.verdict) -> v.reviewer) t.verdicts in
  List.filter_map Fun.id
    [
      (if t.round < 0 then bad "negative round" else None);
      (if (Task.status t) = In_review && Handle.Set.is_empty (Task.effective_reviewers t) then
         bad "in review without reviewers other than its owner"
       else None);
      (if (Task.status t) = In_review && t.round < 1 then bad "in review, never submitted (round 0)" else None);
      (if (Task.status t) = In_review && List.exists (fun h -> not (Handle.Set.mem h t.reviewers)) by then
         bad "a verdict by someone not among its reviewers"
       else None);
      (if List.length (List.sort_uniq Handle.compare by) <> List.length by then bad "two verdicts by one reviewer" else None);
    ]

(* I3: parent cycles, linear time. *)
let parent_cycles st =
  let color = Hashtbl.create 64 (* absent: unvisited, false: on path, true: done *) in
  let cycles = ref [] in
  Id.Map.iter
    (fun id _ ->
      if not (Hashtbl.mem color id) then begin
        let rec walk path id =
          match Hashtbl.find_opt color id with
          | Some true -> path
          | Some false ->
              (* [id] is on the current path: extract the cycle. *)
              let rec take acc = function
                | [] -> acc
                | x :: rest -> if Id.equal x id then x :: acc else take (x :: acc) rest
              in
              cycles := take [] path :: !cycles;
              path
          | None -> (
              Hashtbl.replace color id false;
              let path = id :: path in
              match State.find st id with
              | Some { parent = Some p; _ } when State.mem st p -> walk path p
              | _ -> path)
        in
        List.iter (fun x -> Hashtbl.replace color x true) (walk [] id)
      end)
    (State.tasks st);
  List.rev !cycles

(* Nearest stored-cancelled strict ancestor of every task, in one memoized
   pass. Assumes no parent cycles. *)
let cancelled_ancestors st =
  let memo = Hashtbl.create (max 16 (State.size st)) in
  let rec go id =
    match Hashtbl.find_opt memo id with
    | Some r -> r
    | None ->
        let r =
          match State.parent st id with
          | None -> None
          | Some p -> if (Task.status (State.get st p)) = Cancelled then Some p else go p
        in
        Hashtbl.replace memo id r;
        r
  in
  go

let is_ancestor st ~ancestor id = List.exists (Id.equal ancestor) (State.ancestors st id)

(** Invariant violations (SPEC §3.6, I1–I11). [cycles:false] skips the
    constraint-graph check (I4), which is only needed when parent or
    dependency edges, or the set of leaves, changed. *)
let violations ?(cycles = true) st =
  let violations = ref [] in
  let v x = violations := x :: !violations in
  let tasks = State.tasks st in
  Id.Map.iter
    (fun id (t : Task.t) ->
      List.iter v (check_fields t);
      List.iter v (check_review t);
      (* I11: what the host's value names against the task (its round). *)
      (match Hosted.check ~round:t.round t.hosted with
      | Ok () -> ()
      | Error reason -> v (Hosted_state { task = id; reason }));
      (* I10: [cancelled_via] only on a cancelled task: the state's type
         (fn442ta6). (It names the ancestor whose cancellation cascaded, as
         it was then: the task may have moved since, or that ancestor been
         deleted.) *)
      (match t.parent with
      | Some p when not (State.mem st p) -> v (Dangling_parent { task = id; parent = p })
      | _ -> ());
      Id.Set.iter
        (fun p ->
          if Id.equal p id then v (Self_dep id)
          else if not (State.mem st p) then v (Dangling_dep { task = id; prereq = p }))
        t.depends_on;
      let leaf = State.is_leaf st id in
      (match (leaf, (Task.status t)) with
      | true, (Todo | In_progress | In_review | Done | Cancelled) | false, (Open | Cancelled) -> ()
      | _ -> v (Status_kind { task = id; status = (Task.status t); leaf }));
      (* I7 and I8: the state's type (fn442ta6). *)
      ())
    tasks;
  let pcycles = parent_cycles st in
  List.iter (fun c -> v (Parent_cycle c)) pcycles;
  if pcycles = [] then begin
    (* I6, on effective statuses. *)
    let cancelled_anc = cancelled_ancestors st in
    Id.Map.iter
      (fun id (_ : Task.t) ->
        if not (Eff.is_terminal (State.eff st id)) then
          match cancelled_anc id with
          | Some a -> v (Live_under_cancelled { task = id; cancelled = a })
          | None -> ())
      tasks;
    (* I4. A dependency between a task and its ancestor or descendant is
       always a cycle; on failure, report those first (clearer message). *)
    if cycles then
      match Constraint.find_cycle st with
      | None -> ()
      | Some c ->
          let ancestry = ref false in
          Id.Map.iter
            (fun id (t : Task.t) ->
              Id.Set.iter
                (fun p ->
                  if
                    (not (Id.equal p id))
                    && State.mem st p
                    && (is_ancestor st ~ancestor:p id || is_ancestor st ~ancestor:id p)
                  then begin
                    ancestry := true;
                    v (Dep_ancestry { dependent = id; prereq = p })
                  end)
                t.depends_on)
            tasks;
          if not !ancestry then v (Dep_cycle c)
  end;
  List.rev !violations

(** Warnings W1–W5. [is_member]: membership of the project (W3), for
    those who act on a task: owner, watchers, reviewers, those a question
    waits on. *)
let warnings ?(known_principal = fun _ -> true) ?(is_member = fun _ -> true) st =
  let warnings = ref [] in
  let w x = warnings := x :: !warnings in
  Id.Map.iter
    (fun id (t : Task.t) ->
      let check_principal field h =
        if not (known_principal h) then w (Unknown_principal { task = id; field; handle = h })
      in
      check_principal "owner" t.owner;
      check_principal "created_by" t.created_by;
      Handle.Set.iter (check_principal "watchers") t.watchers;
      Option.iter (fun (w : Task.waiting) -> Handle.Set.iter (check_principal "waiting_on") w.on) t.waiting;
      let check_member field h = if known_principal h && not (is_member h) then w (Not_member { task = id; field; handle = h }) in
      (* A question is open whatever the task's status (Question). *)
      Option.iter (fun (w : Task.waiting) -> Handle.Set.iter (check_member "waiting_on") w.on) t.waiting;
      if not (Eff.is_terminal (State.eff st id)) then begin
        check_member "owner" t.owner;
        Handle.Set.iter (check_member "watchers") t.watchers;
        Handle.Set.iter (check_member "reviewers") t.reviewers
      end)
    (State.tasks st);
  (* W2: done leaves with an unsatisfied, non-forced prerequisite. Driven by
     the (few) unsatisfied edges rather than by the (many) done leaves. *)
  let w2 = Hashtbl.create 16 in
  Id.Map.iter
    (fun x (t : Task.t) ->
      Id.Set.iter
        (fun y ->
          if (not (State.mem st y)) || State.eff st y <> Eff.Done then
            List.iter
              (fun l ->
                let lt = State.get st l in
                if (Task.status lt) = Done && State.is_leaf st l && not (Id.Set.mem y (Task.forced_over lt))
                then
                  Hashtbl.replace w2 l
                    (Id.Set.add y (Option.value ~default:Id.Set.empty (Hashtbl.find_opt w2 l))))
              (x :: State.descendants st x))
        t.depends_on)
    (State.tasks st);
  Hashtbl.fold (fun task ps acc -> (task, ps) :: acc) w2 []
  |> List.sort (fun (a, _) (b, _) -> Id.compare a b)
  |> List.iter (fun (task, ps) -> w (Done_with_unsatisfied { task; prereqs = Id.Set.elements ps }));
  (* W4: an open leaf without some reviewer of one of its ancestors (other
     than its own owner): its completion, and so its ancestor's, escapes
     them (a task moved under another, or from before subtasks took their
     parent's reviewers: a7fbb3f9). *)
  Id.Map.iter
    (fun id (t : Task.t) ->
      if State.is_leaf st id && not (Eff.is_terminal (State.eff st id)) then
        List.iter
          (fun a ->
            let at = State.get st a in
            let missing = Handle.Set.diff (Handle.Set.remove t.owner at.reviewers) t.reviewers in
            if not (Handle.Set.is_empty missing) then
              w (Reviewer_missing { task = id; ancestor = a; reviewers = Handle.Set.elements missing }))
          (State.ancestors st id))
    (State.tasks st);
  (* W5: a task not effectively done with the merge gate of one done,
     host.pr (22he4gt9; since 80f2dfbq's B6a the one export key a host
     writes): every operation that leaves done drops it, so this comes
     from a road nobody listed. Never in review: a task without reviewers
     and no round (a review round's push records it, and stays through
     changes requested). *)
  Id.Map.iter
    (fun id (t : Task.t) ->
      if
        Task.String_map.mem Task.Host.pr t.fields
        && State.eff st id <> Eff.Done
        && Handle.Set.is_empty (Task.effective_reviewers t)
        && t.round = 0
      then w (Stale_pr id))
    (State.tasks st);
  List.rev !warnings

let check ?known_principal ?is_member st = (violations st, warnings ?known_principal ?is_member st)

(* A record read whose flat fields make no state (Task.state_of_flat): the
   violations Validate gave it before the type, with their codes and
   texts (fn442ta6). *)
let of_flat_error id : Task.flat_error -> violation = function
  | Misplaced { field; reason } -> Malformed { task = id; field; reason }
  | Closure_mismatch -> Closure_mismatch id
  | Missing_close_reason -> Missing_close_reason id
  | Cancelled_via_not_cancelled via -> Bad_cancelled_via { task = id; via }
