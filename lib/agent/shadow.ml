(* Step 3.0's shadow. See shadow.mli. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client
module N = Host_needs
open Control_plane

type t = {
  file : string option;
  mutable unknown : string list;
  mutable mark_first : bool;
  log : string -> unit;
  said : (string, unit) Hashtbl.t;
  released : (Id.t, int) Hashtbl.t;
      (** the roots whose last comparison found them releasable, at that
          mark's turn (7a, SH-1); absent: not releasable (no comparison of
          this run yet, among others) *)
  mutable sweep : Id.t option;  (** the slot the sweep wants made (SH-2), one at a time *)
  unsettled : (Id.t, unit) Hashtbl.t;
      (** the roots whose last comparison found another owner's member
          unsettled there: not swept (its read would change nothing) *)
  wake : unit Eio.Stream.t;  (** a pass asked for (a turn's end, an export's outcome) *)
}

let save t =
  match t.file with
  | None -> ()
  | Some f -> (
      try Out_channel.with_open_bin f (fun oc -> List.iter (fun k -> output_string oc (k ^ "\n")) t.unknown)
      with Sys_error e -> t.log ("shadow: the unknown turns' file: " ^ e))

let create ~file ~state_read ~log =
  let unknown =
    match file with
    | Some f when Sys.file_exists f -> (
        try In_channel.with_open_bin f In_channel.input_lines |> List.filter (( <> ) "") with Sys_error _ -> [])
    | _ -> []
  in
  (* The running sandboxes are only known at the first pass: [state_read]
     false marks them there. *)
  { file; unknown; mark_first = not state_read; log; said = Hashtbl.create 16; released = Hashtbl.create 8; sweep = None; unsettled = Hashtbl.create 4; wake = Eio.Stream.create 1 }

(* SH-1's hold (7a): kept unless the last comparison found it releasable
   at the mark's turn now; a turn since makes it not releasable at once. *)
let keep t ~root ~turn = match (Hashtbl.find_opt t.released root, turn) with Some n, Some m -> n <> m | _ -> true
let sweep t = t.sweep
let poke t = ignore (Eio.Stream.take_nonblocking t.wake); Eio.Stream.add t.wake ()

let wait t ~clock ~interval =
  Eio.Fiber.first (fun () -> Eio.Time.sleep clock interval) (fun () -> Eio.Stream.take t.wake)

let unknown_turns t = t.unknown

(* Said once per text. *)
let once t text =
  if not (Hashtbl.mem t.said text) then begin
    Hashtbl.replace t.said text ();
    t.log ("shadow: " ^ text)
  end

let ( let* ) = Result.bind
let api what r = Result.map_error (fun e -> Format.asprintf "%s: %a" what C.pp_error e) r

(* Merged by a person, at the head today's fields say was pushed (a1:
   today's [host.pr_outcome] and [host.export] are the truth): what SH-4's
   [settled] reads as merged at that very head. *)
let merged_of (v : Task_view.t) =
  match Host_fields.Pr_outcome.get v with
  | Some Merged -> Option.bind (Host_fields.Export.head v) (fun h -> Result.to_option (Hosted.head_of_string h))
  | Some (Closed | Wrong_branch | Moved _ | Conflict _) | None -> None

(* What a pass, or the collector's gate, reads of the slots: from the
   views, the listing and its volumes, and the mirror's fetch (once, lazily,
   only if a forge branch is read). *)
type world = {
  views : Task_view.t Id.Map.t;
  records : record list;
  volumes : volume list;
  roots : Id.t list;  (** the slots in this host's scope *)
  record_of : Id.t -> record option;
  has_volume : Id.t -> bool;
  by_rule : Id.t -> Task_view.t Id.Map.t;
  observe : unswept:Id.Set.t -> status:N.status N.seen -> Id.t -> N.slot_observed option;
  unswept : Id.Set.t;
}

let world ~views ~records ~volumes ~me ~code ~fetch =
  (* Today's rule, per owner (the scope and the members by it). *)
  let index = Hashtbl.create 4 in
  let root_of (v : Task_view.t) =
    let o = v.task.owner in
    let idx =
      match Hashtbl.find_opt index o with
      | Some i -> i
      | None ->
          let i = Workstreams.index ~pin:Workstreams.Workspace_field ~me:o views in
          Hashtbl.add index o i;
          i
    in
    Workstreams.root_of idx v.task.id
  in
  let mine (v : Task_view.t) = Handle.equal v.task.owner me in
  (* The listing is the project's on this control plane, whatever the
     principal (the review of 5b3961c, R1): this host's own records and
     volumes are read as before; another principal's are known to be
     there, never read. *)
  let own labels = List.assoc_opt Control_plane.label_principal labels = Some (Handle.to_string me) in
  let record_of r = List.find_opt (fun (x : record) -> own x.labels && task_of x = Some r && not (is_visit x)) records in
  let volume_of ~mine r =
    List.exists
      (fun (v : volume) ->
        own v.vlabels = mine && (not (is_visit_volume v)) && match task_of (record_of_volume v) with Some x -> Id.equal x r | None -> false)
      volumes
  in
  let has_volume r = volume_of ~mine:true r in
  let others_there r =
    volume_of ~mine:false r || List.exists (fun (x : record) -> (not (own x.labels)) && task_of x = Some r && not (is_visit x)) records
  in
  let roots =
    Id.Map.fold
      (fun id (v : Task_view.t) acc ->
        let acc = if mine v then root_of v :: acc else acc in
        let acc =
          match v.task.hosted.slot with
          | Some { occupants = Some { tasks; _ }; _ } when Id.Set.exists (fun o -> match Id.Map.find_opt o views with Some ov -> mine ov | None -> false) tasks -> id :: acc
          | _ -> acc
        in
        if mine v && (has_volume id || record_of id <> None) then id :: acc else acc)
      views []
    |> List.sort_uniq Id.compare
  in
  (* Nothing on this control plane is absent only when no other
     principal's host may run the slot's sandbox: the root, every member
     by the rule (pinned ones included) and every occupant on its mark are
     this principal's. *)
  let others_may_run r =
    let not_mine id = match Id.Map.find_opt id views with Some (v : Task_view.t) -> not (mine v) | None -> true in
    not_mine r
    || Id.Map.exists (fun _ (v : Task_view.t) -> (not (mine v)) && Id.equal (root_of v) r) views
    ||
    match Option.bind (Id.Map.find_opt r views) (fun (v : Task_view.t) -> v.task.hosted.slot) with
    | Some { occupants = Some { tasks; _ }; _ } -> Id.Set.exists not_mine tasks
    | _ -> false
  in
  (* By its state, with no wildcard: what is not known is [Not_known]
     (SH-5 holds), never "seen absent". *)
  let sandbox_obs r : N.Sandbox_obs.t N.seen =
    match record_of r with
    | Some x -> (
        let rec_ = { N.Sandbox_obs.problems = List.map (fun (p : problem) -> Problem_kind.to_string p.pkind) x.problems } in
        match x.state with
        | State.Running -> N.Seen (Live rec_)
        | State.Paused -> N.Seen (Suspended rec_)
        | State.Exited -> N.Seen (Ended rec_)
        | State.Gone -> N.Seen (Absent { volume = has_volume r })
        | State.Creating -> N.Not_known "being made"
        | State.Deleting -> N.Not_known "being deleted: whether its volume stays is not said"
        | State.Unknown st -> N.Not_known ("a state not known: " ^ st))
    | None when others_there r -> N.Not_known "another principal's sandbox or volume"
    | None when others_may_run r -> N.Not_known "another principal's host may run it (on a control plane not seen here)"
    | None -> N.Seen (Absent { volume = has_volume r })
  in
  (* The mirror's fetch, once a pass and only if a forge branch is read;
     failed, every member's forge branch is not known (1.6). *)
  let fetched = lazy (fetch ()) in
  let forge id : N.member_forge =
    let merged = Option.bind (Id.Map.find_opt id views) merged_of in
    match (code, Lazy.force fetched) with
    | None, _ -> { branch = N.Not_known "no mirror"; merged }
    | Some _, Error e -> { branch = N.Not_known ("the mirror's fetch: " ^ e); merged }
    | Some c, Ok () -> (
        let b = Code.Task_branch.of_task id in
        match Code.has_branch c b with
        | Ok false -> { branch = N.Seen None; merged }
        | Error e -> { branch = N.Not_known e; merged }
        | Ok true -> (
            match Result.bind (Code.tip ~branch:b c) Hosted.head_of_string with
            | Ok h -> { branch = N.Seen (Some h); merged }
            | Error e -> { branch = N.Not_known e; merged }))
  in
  let by_rule r = Id.Map.filter (fun _ (v : Task_view.t) -> Id.equal (root_of v) r) views in
  let observe ~unswept ~status r =
    match Id.Map.find_opt r views with
    | None -> None
    | Some root ->
        Some (N.slot_of ~unswept ~root ~by_rule:(by_rule r) ~views ~sandbox:(sandbox_obs r) ~status ~forge ())
  in
  let unswept = N.unswept (List.filter_map (observe ~unswept:Id.Set.empty ~status:N.Not_asked) roots) in
  { views; records; volumes; roots; record_of; has_volume; by_rule; observe; unswept }

let read_world ~client ~control ~project ~me ~code ~fetch =
  let* l = api "tasks" (C.tasks client project C.no_filter) in
  let views = List.fold_left (fun m (v : Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty l in
  let* records = Control_plane.list control ~labels:[ (Control_plane.label_project, project) ] in
  let* volumes = Control_plane.volumes control ~labels:[ (Control_plane.label_project, project) ] in
  Ok (world ~views ~records ~volumes ~me ~code ~fetch)

let pass_exn ?(after_status = ignore) ?(changed = ignore) t ~client ~control ~project ~me ~code ~fetch ~busy ~earlier_turn =
  let* l = api "tasks" (C.tasks client project C.no_filter) in
  let views = List.fold_left (fun m (v : Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty l in
  let* records = Control_plane.list control ~labels:[ (Control_plane.label_project, project) ] in
  let* volumes = Control_plane.volumes control ~labels:[ (Control_plane.label_project, project) ] in
  (* A9's second case: at the first pass after a start without the state
     file, every sandbox running is not compared until seen stopped. *)
  if t.mark_first then begin
    t.mark_first <- false;
    (* This host's own (the listing is the project's): the turns it may
       not know of are its own sandboxes'. *)
    let own (r : record) = List.assoc_opt Control_plane.label_principal r.labels = Some (Handle.to_string me) in
    let running = List.filter_map (fun r -> if State.is_running r.state && own r then r.key else None) records in
    t.unknown <- List.sort_uniq compare (running @ t.unknown);
    if running <> [] then t.log (Printf.sprintf "shadow: state file not read at start: %d sandboxes not compared until stopped once" (List.length running));
    save t
  end;
  (* Lifted only when its processes are known gone: exited (abscind's
     stop, or died: agentd starts afresh after) or no sandbox. A pause
     freezes the processes and a resume thaws them, the turn going on
     (abscind's README, suspend): not lifted. *)
  let stopped k =
    match List.find_opt (fun r -> r.key = Some k) records with
    | None -> true
    | Some r -> (
        match r.state with
        | State.Exited | State.Gone -> true
        | State.Running | State.Paused | State.Creating | State.Deleting | State.Unknown _ -> false)
  in
  let released_before = Hashtbl.fold (fun r n acc -> (r, n) :: acc) t.released [] |> List.sort compare in
  let sweep_before = t.sweep in
  let before = t.unknown in
  t.unknown <- List.filter (fun k -> not (stopped k)) t.unknown;
  if t.unknown <> before then save t;
  let w = world ~views ~records ~volumes ~me ~code ~fetch in
  let { roots; record_of; by_rule; observe; unswept; _ } = w in
  (* (b), the pin from the occupants: computed and logged where it differs
     from today's, never written until the session start moves (3.5). *)
  List.iter
    (fun (id, u) ->
      match (u, Id.Map.find_opt id views) with
      | Hosted.Set_pin (Some p), Some v when Host_fields.Workspace.get v <> Some p ->
          once t (Printf.sprintf "%s: the volumes would pin it to %s (today's pin: %s)" (Id.to_string id) (Id.to_string p)
            (match Host_fields.Workspace.get v with Some w -> Id.to_string w | None -> "none"))
      | _ -> ())
    (N.pins ~me views);
  let write id updates =
    match C.As_host.update_hosted (C.As_host.of_client client) project id updates with
    | Ok _ -> true
    | Error e ->
        once t (Format.asprintf "%s: %s refused: %a" (Id.to_string id) (String.concat "," (List.map Hosted.update_name updates)) C.pp_error e);
        false
  in
  List.iter
    (fun r ->
      let key = Option.bind (record_of r) (fun x -> x.key) in
      let status =
        match (record_of r, code) with
        | Some x, Some c when State.is_running x.state ->
            if (match key with Some k -> List.mem k t.unknown | None -> false) then N.Not_known "turns not known since a start without the state file"
            else (
              match git_status control x.id with
              | Error e -> N.Not_known ("git status: " ^ e)
              | Ok None -> N.Not_known "no git repository"
              | Ok (Some g) -> (
                  (* A slot no task's rule gives any more (in the scope by its
                     volume): an earlier run's turn in it would be mapped to
                     its task's root as it is now, not to this sandbox, so
                     any earlier turn still awaited holds it. *)
                  let unmapped = Id.Map.is_empty (by_rule r) in
                  let turn_running = busy r || (unmapped && earlier_turn ()) in
                  match Status_read.of_git ~code:c ~turn_running g with Ok st -> N.Seen st | Error e -> N.Not_known e))
        | _ -> N.Not_asked
      in
      (match status with N.Seen _ -> after_status r | _ -> ());
      match observe ~unswept ~status r with
      | None -> ()
      | Some so ->
          (match status with
          | N.Seen { turn_running = true; _ } -> once t (Printf.sprintf "%s: a turn running: not compared" (Id.to_string r))
          | _ -> ());
          (* SH-0b: a collecting mark with neither volume nor sandbox, the
             destroy done and its record not (a stop between them): the
             one write of the collection the pass makes (the rest is the
             collector's). *)
          (match (match N.collecting_at so with Some n -> Some n | None -> N.resetting_at so) with
          | Some n when List.mem (N.Record (Hosted.Collected { turn = n })) (N.slot_needs so) ->
              if write r [ Hosted.Collected { turn = n } ] then t.log (Printf.sprintf "shadow: %s: collected (its volume found gone)" (Id.to_string r))
          | _ -> ());
          let mark_turn = match Option.bind (Id.Map.find_opt r views) (fun (v : Task_view.t) -> v.task.hosted.slot) with Some s -> s.turn | None -> 0 in
          let release ok = if ok then Hashtbl.replace t.released r mark_turn else Hashtbl.remove t.released r in
          (match status with
          | N.Seen { turn_running = false; _ } when not (N.dirty so) -> release true
          | N.Seen { turn_running = false; _ } -> ()
          | _ -> release false);
          if N.dirty so && (match status with N.Seen _ -> true | _ -> false) then begin
            let c = N.comparison ~me so in
            (* The world's order (c62bbe1b point 3): the occupants first;
               refused (stale, or not this host's right), the comparison's
               says are dropped and the slot left to the next pass or to
               its root's owner's host. A late answer is not taken
               (point 7): [write] counts only a known success. *)
            let fresh = match c.occupants with Some (turn, occupants) -> write r [ Hosted.Occupants { turn; occupants } ] | None -> true in
            let all = List.for_all (fun (id, u) -> write id [ u ]) c.updates in
            if fresh then List.iter (fun (id, _) -> once t (Printf.sprintf "%s: would say (on %s's slot)" (Id.to_string id) (Id.to_string r))) c.unsettled;
            let clean = match c.mark with `Compared n when all && fresh -> write r [ Hosted.Compared { turn = n } ] | _ -> false in
            (* Releasable (7a, H1): clean now, or nothing of this host's to
               write, export or mark, only another owner's unsettled member
               left. An export today's exporter gave up on (host.export
               failed, not pending: final until a person acts) is no export
               due: a disagreement, logged. *)
            let given_up id =
              match Id.Map.find_opt id views with
              | Some v -> Host_fields.Export.get v = Some Host_fields.Export.Failed && not (Task.String_map.mem Task.Host.export_pending v.task.fields)
              | None -> false
            in
            let due = List.filter (fun id -> not (given_up id)) c.exports in
            if fresh then (if c.unsettled <> [] then Hashtbl.replace t.unsettled r () else Hashtbl.remove t.unsettled r);
            List.iter
              (fun id -> if given_up id then once t (Printf.sprintf "%s: the typed rules would export it; today's exporter gave it up (failed)" (Id.to_string id)))
              c.exports;
            (* Host_needs' rule, on the exports due (the given-up ones
               dropped), and only with this comparison's writes taken. *)
            release
              (N.releasable ~me so { c with exports = due }
              && fresh
              && match c.mark with `Compared _ -> clean | `Stays_dirty -> true);
            if c.exports <> [] then once t (Printf.sprintf "%s: the typed rules would export %s" (Id.to_string r) (String.concat "," (List.map Id.to_string c.exports)))
          end;
          (* The disagreement on the volume (the log only, today decides). *)
          let today_holds = Sandbox_rules.holds (Workstreams.index ~pin:Workstreams.Workspace_field ~me views) r in
          let typed = N.collectable so in
          if typed && today_holds then once t (Printf.sprintf "%s: collectable by the typed rules, held by today's" (Id.to_string r));
          if (not typed) && (not today_holds) && not (N.dirty so) then once t (Printf.sprintf "%s: held by the typed rules, not by today's" (Id.to_string r)))
    roots;
  (* SH-2, the sweep (7a): this host's own slot with a kept volume of its
     own and no sandbox (seen absent: never another principal's or one not
     known), its mark dirty or none, and no other owner's member
     unsettled by its typed work: one at a time, the same while it is not
     released. *)
  let not_mine id = match Id.Map.find_opt id views with Some (v : Task_view.t) -> not (Handle.equal v.task.owner me) | None -> true in
  let others_unsettled r =
    let occupants =
      match Option.bind (Id.Map.find_opt r views) (fun (v : Task_view.t) -> v.task.hosted.slot) with
      | Some { occupants = Some { tasks; _ }; _ } -> Id.Set.elements tasks
      | _ -> []
    in
    List.exists
      (fun id ->
        not_mine id
        &&
        match Id.Map.find_opt id views with
        | Some v -> ( match v.task.hosted.work with Nothing_to_push _ | At_forge _ | Refused _ -> false | Unknown | Waiting _ -> true)
        | None -> true)
      (List.map fst (Id.Map.bindings (by_rule r)) @ occupants)
  in
  let candidate r =
    (not (not_mine r))
    && (match w.observe ~unswept:Id.Set.empty ~status:N.Not_asked r with
       | Some so -> ( match so.N.sandbox with N.Seen (Absent { volume = true }) -> true | _ -> false)
       | None -> false)
    && (match Option.bind (Id.Map.find_opt r views) (fun (v : Task_view.t) -> v.task.hosted.slot) with None -> true | Some s -> Hosted.dirty s)
    && (not (others_unsettled r))
    && not (Hashtbl.mem t.unsettled r)
  in
  let being_swept r = List.mem r roots && record_of r <> None && not (Hashtbl.mem t.released r) in
  let next =
    match t.sweep with
    | Some r when being_swept r || candidate r -> Some r
    | _ -> List.find_opt candidate roots
  in
  if next <> t.sweep then Option.iter (fun r -> t.log (Printf.sprintf "shadow: sweeping %s's volume (made to be read)" (Id.to_string r))) next;
  t.sweep <- next;
  (* The reconciler asked for a pass when what it reads of this changed:
     the host's own writes raise no event it would wake on. *)
  let released_after = Hashtbl.fold (fun r n acc -> (r, n) :: acc) t.released [] |> List.sort compare in
  if released_after <> released_before || t.sweep <> sweep_before then changed ();
  Ok ()

let pass ?after_status ?changed t ~client ~control ~project ~me ~code ~fetch ~busy ~earlier_turn =
  match pass_exn ?after_status ?changed t ~client ~control ~project ~me ~code ~fetch ~busy ~earlier_turn with
  | Ok () -> ()
  | Error e -> t.log ("shadow: pass not made: " ^ e)
  | exception e -> t.log ("shadow: pass failed: " ^ Printexc.to_string e)

(* ---------- The collection's protocol (model 2.3; 80f2dfbq, commit 5a) ---------- *)

type collected = [ `Destroyed | `Kept of string | `Unfinished of string ]

let collect ?(stop_after = 0) t ~client ~control ~project ~me ~code ~fetch ~root ~today ~destroy : collected =
  let write us =
    match C.As_host.update_hosted (C.As_host.of_client client) project root us with
    | Ok _ -> Ok ()
    | Error e -> Error (Format.asprintf "%s refused: %a" (String.concat "," (List.map Hosted.update_name us)) C.pp_error e)
  in
  let log m = t.log (Printf.sprintf "%s: the collection: %s" (Id.to_string root) m) in
  let observed w = w.observe ~unswept:w.unswept ~status:N.Not_asked root in
  let give_up n why =
    (match write [ Hosted.Not_collected { turn = n } ] with Ok () -> () | Error e -> log e);
    log ("given up: " ^ why);
    `Kept why
  in
  (* Steps 2 to 4, on a collecting mark at [n]. *)
  let finish n : collected =
    match read_world ~client ~control ~project ~me ~code ~fetch with
    | Error e -> `Unfinished ("the re-read: " ^ e)
    | Ok w -> (
        let sandbox_there = match w.record_of root with Some r -> r.state <> State.Gone | None -> false in
        if sandbox_there then give_up n "a sandbox was made on its volume"
        else
          match observed w with
          | None -> `Unfinished "the root is not in the views"
          | Some so ->
              let needs = N.slot_needs so in
              if List.mem (N.Record (Hosted.Collected { turn = n })) needs then (
                (* SH-0b: the destroy done, its record not. *)
                (match write [ Hosted.Collected { turn = n } ] with Ok () -> () | Error e -> log e);
                `Destroyed)
              else if List.mem (N.Record (Hosted.Not_collected { turn = n })) needs then give_up n "a member is unsettled"
              else if List.exists N.is_hold needs || not (N.collectable so) then `Unfinished "an input is not known: read again at the next pass"
              else
              match today () with
              | Ok false -> give_up n "today's verdict keeps it"
              | Error e -> give_up n ("today's verdict could not be read (" ^ e ^ ")")
              | Ok true ->
              if stop_after = 2 then `Unfinished "stopped (a test's)"
              else (
                log "destroying its volumes (with its sandbox, if one was made since the re-read)";
                match destroy () with
                | Error e -> `Unfinished ("the destroy: " ^ e)
                | Ok () -> (
                    if stop_after = 3 then `Unfinished "stopped (a test's)"
                    else
                      match write [ Hosted.Collected { turn = n } ] with
                      | Ok () -> `Destroyed
                      | Error e ->
                          log (e ^ " (the pass's SH-0b writes it)");
                          `Destroyed)))
  in
  (* Kept: said once per root and reason. *)
  let kept why =
    once t (Printf.sprintf "%s: the collection: kept: %s" (Id.to_string root) why);
    `Kept why
  in
  match read_world ~client ~control ~project ~me ~code ~fetch with
  | Error e -> kept e
  | Ok w -> (
      match Option.bind (Id.Map.find_opt root w.views) (fun (v : Task_view.t) -> v.task.hosted.slot) with
      | None -> kept "no mark: the typed rules know nothing of it (both records needed)"
      | Some sl when Hosted.collecting sl -> finish sl.turn
      | Some sl -> (
          match observed w with
          | Some so when N.collectable so -> (
              match write [ Hosted.Collecting { turn = sl.turn } ] with
              | Error e -> kept e
              | Ok () -> if stop_after = 1 then `Unfinished "stopped (a test's)" else finish sl.turn)
          | _ -> kept "held by the typed rules"))

let give_up_collection ~client ~project ~root ~turn =
  match C.As_host.update_hosted (C.As_host.of_client client) project root [ Hosted.Not_collected { turn } ] with
  | Ok _ -> Ok ()
  | Error e -> Error (Format.asprintf "%a" C.pp_error e)
