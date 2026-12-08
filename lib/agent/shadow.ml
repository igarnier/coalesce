(* Step 3.0's shadow. See shadow.mli. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client
module N = Host_needs
open Control_plane

(* A pass's read of a sandbox's status. Only [Unread] is a read that failed: a
   turn that lasts some passes, or a late mirror, uses up no try (qvrt4rt7). *)
type status_read =
  | Read of N.status
  | In_turn  (** the control plane says busy: a turn, or a process it left *)
  | Code_not_ready of string
  | Unread of string
  | Not_running

(* A running sandbox whose status is not read: the passes in a row, whatever
   the cause; and the reads that failed ([Unread]) at the mark's turn [at]. *)
type unread = { passes : int; at : int; reads : int }

type t = {
  file : string option;
  mutable unknown : string list;
  mutable mark_first : bool;
  log : string -> unit;
  said : (string, unit) Hashtbl.t;
  last : (Id.t, N.verdict) Hashtbl.t;
      (** each root's last verdict of this run (7a): read by the hold, the
          sweep and the log alike; absent: none yet (held). The releases that
          come from no read of a running sandbox (its turns not known, its
          status unread, a clean one down) are not [read], so that the sweep
          never takes a slot nobody read for read. *)
  unreadable : (Id.t, unread) Hashtbl.t;  (** until its status is read *)
  mutable sweep : Id.t option;  (** the slot the sweep wants made (SH-2), one at a time *)
  mutable sweep_tries : int;  (** passes the sweep has wanted it, not read *)
  skipped : (Id.t, int) Hashtbl.t;  (** swept without a read, given up for now: the pass it was *)
  mutable passes : int;
  collectable : (Id.t, unit) Hashtbl.t;
      (** the roots the last pass found collectable: the collector's
          candidates (Shadow.collect re-checks on its own fresh read) *)
  wake : unit Eio.Stream.t;  (** a pass asked for (a turn's end, an export's outcome) *)
  row_compared : (Id.t, int * (Id.t * Hosted.work) list) Hashtbl.t;
      (** a clean slot compared because its own members' rows asked
          (80f2dfbq, B2b-2a, P1): the mark's turn and those members' values
          then; not compared again for them until either changes *)
}

(* What the task rows act through (80f2dfbq, B2b-2a): the host's
   exporter and forge, given to the pass. *)
type rows = {
  forge : unit -> [ `Answering | `Waited_for ];  (** the repository's backoff (W-4) *)
  has_forge : bool;  (** a forge is configured (F-2) *)
  now : unit -> Timestamp.t;
  notice_after : float;  (** W-2's delay *)
  push : Task_view.t -> Hosted.head -> unit;  (** W-1: the mirror's pending ref pushed, if at that head *)
  pull_request : Task_view.t -> Hosted.head -> unit;  (** F-2: its pull request found or opened, at that head (B3b) *)
  say : Task_view.t -> pr:N.Pr_obs.t N.seen -> N.saying -> bool;
      (** every saying (B4a): posted, [true] once it is; the told mark is
          the pass's write after it *)
}

let no_rows = { forge = (fun () -> `Answering); has_forge = false; now = (fun () -> Timestamp.of_unix_seconds (Unix.gettimeofday ())); notice_after = N.push_notice_after; push = (fun _ _ -> ()); pull_request = (fun _ _ -> ()); say = (fun _ ~pr:_ _ -> false) }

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
  { file; unknown; mark_first = not state_read; log; said = Hashtbl.create 16; last = Hashtbl.create 8; unreadable = Hashtbl.create 4; sweep = None; sweep_tries = 0; skipped = Hashtbl.create 4; passes = 0; collectable = Hashtbl.create 8; wake = Eio.Stream.create 1; row_compared = Hashtbl.create 4 }

type hold = Hold | As_it_is | Free

(* The reads of a status that fail before a running sandbox is let go, and one
   that is down no longer started for them. *)
let reads_max = 3

(* SH-1's hold (7a): kept unless the last comparison found it releasable
   at the mark's turn now; a turn since makes it not releasable at once. A
   suspended one is started again only by a verdict that says so
   (Host_needs.wakes, qvrt4rt7): until the next pass gives one, it is left.
   None does while its status could not be read once it runs: the code not
   ready, or [reads_max] reads failed at this turn. Started for that, it
   would be released unread, suspended, and started again, without end. *)
let keep t ~root ~turn ~suspended =
  (* No mark: read as turn 0, the turn a verdict on it is kept at. *)
  match Hashtbl.find_opt t.last root with
  | Some { at; releasable = true; _ } when at = Option.value turn ~default:0 -> Free
  | Some { releasable = false; _ } -> Hold
  | Some { releasable = true; _ } | None -> if suspended then As_it_is else Hold

(* The collector's candidates: the roots the last pass found collectable. *)
let candidate t root = Hashtbl.mem t.collectable root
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

(* Where a pass reads the project's code (80f2dfbq, B1a). No_repository
   is a fact, read from the project's configuration alone
   ([source_of_project]); a mirror not there is not known. *)
type source = No_repository | Mirror of Code.t | Not_ready of string

let source_of_project (p : (V1.Project_info.t, string) result) ~mirror =
  match p with
  | Error e -> Not_ready ("the project's configuration: " ^ e)
  | Ok { repository = None; _ } -> No_repository
  | Ok { repository = Some r; _ } -> ( match mirror r with Ok c -> Mirror c | Error e -> Not_ready ("the project's mirror: " ^ e))

let of_mirror c = Mirror c
let not_ready why = Not_ready why
let mirror_of = function Mirror c -> Some c | No_repository | Not_ready _ -> None

(* A task's pull request, observed at the forge (80f2dfbq, B3: Pr_watch),
   at the head its typed value names; [no_pr]: not asked (no forge, a
   test's). Read only for a task waiting or at the forge, whose rows and
   holds read it. [gone]: its branch just read gone at the forge, or there
   (Pr_watch.observe: a read kept from before it went is read again). *)
type pr_source = ?gone:bool -> Task_view.t -> head:Hosted.head -> N.Pr_obs.t N.seen

let no_pr : pr_source = fun ?gone:_ _ ~head:_ -> N.Not_asked

let work_head (v : Task_view.t) = match v.task.hosted.work with At_forge { head; _ } | Waiting { head; _ } -> Some head | _ -> None

(* Merged by a person, at the head it was merged at, as observed: what
   SH-4's [settled] reads as merged. *)
let merged_head : N.Pr_obs.t N.seen -> Hosted.head option = function Seen (Merged { head; _ }) -> head | _ -> None
let merged_of ?gone ~(pr : pr_source) (v : Task_view.t) = match work_head v with Some head -> merged_head (pr ?gone v ~head) | None -> None

(* Its pull request once its branch is read. The branch seen gone: as read
   after that (F-4 and L1 must not take a merge for a deletion: 03c21c6,
   coalesce-e8's point 1, and the nit 2 on 76a6188); seen there: that ends
   (the gone serial cleared: the nit on fdab3a0). *)
let pr_after ~(pr : pr_source) (v : Task_view.t) (branch : Hosted.head option N.seen) =
  match (work_head v, branch) with
  | None, _ -> N.Not_asked
  | Some head, Seen None -> pr ~gone:true v ~head
  | Some head, Seen (Some _) -> pr ~gone:false v ~head
  | Some head, (Not_known _ | Not_asked) -> pr v ~head

(* Whether [head] was merged, by what the mirror has (no fetch): the pull
   request's merged head is it or contains it, or the base does. *)
let merge_of (code : source) ~(pr : N.Pr_obs.t N.seen) head : (N.at_forge, string) result =
  if merged_head pr = Some head then Ok Merged
  else
    match code with
    | No_repository -> Ok Not_there
    | Not_ready why -> Error why
    | Mirror c ->
        let within tip = Code.within c ~head:(Hosted.head_to_string head) ~tip in
        let* in_base = Result.bind (Code.tip c) within in
        Ok
          (if in_base then N.Merged
           else
             match pr with
             | Not_asked | Seen (Open _ | Closed _ | None_open) -> Not_there
             | Seen (Merged { head = Some m; _ }) -> (
                 match within (Hosted.head_to_string m) with Ok true -> Merged | Ok false -> Not_there | Error _ -> Merge_not_known)
             | Seen (Merged { head = None; _ }) | Not_known _ -> Merge_not_known)

(* A member's forge observation: its branch at the forge, its pull request
   ([pr], asked once the branch is read) with the head it was merged at,
   and, for work waiting or at the forge, where its head is (L1, SH-4, the
   watch's end), all from the same mirror read. Not known without a mirror
   or after a failed fetch. The pending ref is local and could be read
   after a failed fetch, but L1 also needs the forge's branch seen, which a
   failed fetch leaves not known: reading it then would change no
   verdict. *)
let member_forge ~(code : source) ~(fetched : (unit, string) result) ~(pr : Hosted.head option N.seen -> N.Pr_obs.t N.seen)
    ~(work : Hosted.work) id : N.member_forge * N.Pr_obs.t N.seen =
  let b = Code.Task_branch.of_task id in
  (* Read before the branch: a push that lands between the two reads is
     then seen in both, never in neither. *)
  let kept = match (work, code, fetched) with Waiting { head; _ }, Mirror c, Ok () -> Code.keeps c b ~head:(Hosted.head_to_string head) | _ -> Ok false in
  let branch : Hosted.head option N.seen =
    match (code, fetched) with
    (* No repository: no task has a branch, at a forge or pending. *)
    | No_repository, _ -> Seen None
    | Not_ready why, _ -> Not_known why
    | Mirror _, Error e -> Not_known ("the mirror's fetch: " ^ e)
    | Mirror c, Ok () -> (
        match Code.has_branch c b with
        | Ok false -> Seen None
        | Error e -> Not_known e
        | Ok true -> ( match Result.bind (Code.tip ~branch:b c) Hosted.head_of_string with Ok h -> Seen (Some h) | Error e -> Not_known e))
  in
  let pr = pr branch in
  let copies : N.copies N.seen =
    match (work, branch) with
    | (Unknown | Nothing_to_push _ | Refused _), _ | _, Not_asked -> Not_asked
    | _, Not_known e -> Not_known e
    | (Waiting { head; _ } | At_forge { head; _ }), Seen tip -> (
        let there =
          let* mirror = kept in
          let* merge = merge_of code ~pr head in
          let* in_branch =
            match (merge, tip, code) with
            | Merged, _, _ | _, None, _ | _, _, (No_repository | Not_ready _) -> Ok false
            | _, Some tip, Mirror c -> Code.within c ~head:(Hosted.head_to_string head) ~tip:(Hosted.head_to_string tip)
          in
          Ok { N.mirror; forge = (if in_branch then In_branch else merge) }
        in
        match there with Ok c -> Seen c | Error e -> Not_known e)
  in
  ({ branch; merged = merged_head pr; copies }, pr)

(* A task's observation for its needs (80f2dfbq, B2a; cc15e6d4, item 2):
   the one host function that fills [N.observed], as [member_forge] fills a
   member's forge. Its forge branch and where its head is are
   [member_forge]'s (one fetch, read as there); its pull request [pr_of]; the repository's
   wait ([forge]) and whether a forge is configured ([has_forge]) the
   caller's. Every field the world fills, this fills too. The fetch
   ([fetched], the pass's one, lazy) is forced only for a task whose rows
   read the forge: waiting (W) or at the forge (F); any other's forge
   fields are not asked, which its rows never read (80f2dfbq, B2b-2c). *)
let observed ?(notice_after = N.push_notice_after) ?(pr = no_pr) ~(code : source) ~fetched ~forge ~has_forge ~now ~(slot : N.slot_observed) (v : Task_view.t) : N.observed =
  let f, pr =
    match (v.task.hosted.work, work_head v) with
    | (Waiting _ | At_forge _), Some head ->
        let p = pr v ~head in
        let merged = match merge_of code ~pr:p head with Ok Merged -> true | Ok _ | Error _ -> false in
        (* The watch ended (B4a: merged, or F-4 said): its forge not read. *)
        if N.watch_ended v ~merged then
          ({ N.branch = N.Not_asked; merged = merged_head p; copies = (if merged then Seen { mirror = false; forge = Merged } else Not_asked) }, p)
        else member_forge ~code ~fetched:(Lazy.force fetched) ~pr:(pr_after ~pr v) ~work:v.task.hosted.work v.task.id
    | _ -> ({ N.branch = N.Not_asked; merged = None; copies = N.Not_asked }, N.Not_asked)
  in
  { task = v; slot; forge_branch = f.branch; copies_at = f.copies; pr; forge; has_forge; now; notice_after }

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
  observe : markless:N.markless -> status:N.status N.seen -> Id.t -> N.slot_observed option;
  markless : N.markless;
  fetched : (unit, string) result Lazy.t;  (** the mirror's fetch, once a pass, if anything needs it *)
}

(* Whether labels are [me]'s, by the principal's label: the one test of
   "this host's own" record or volume (its server is told apart where it
   matters, by [Owned.classify] or the hand-off's label check). *)
let own_by ~me labels = List.assoc_opt Control_plane.label_principal labels = Some (Handle.to_string me)

let world ?(pr = no_pr) ~server ~views ~records ~volumes ~me ~code ~fetch () =
  (* Today's rule, per owner (the scope and the members by it). *)
  let index = Hashtbl.create 4 in
  let root_of (v : Task_view.t) =
    let o = v.task.owner in
    let idx =
      match Hashtbl.find_opt index o with
      | Some i -> i
      | None ->
          let i = Workstreams.index ~me:o views in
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
  let own labels = own_by ~me labels in
  let record_of r = List.find_opt (fun (x : record) -> own x.labels && task_of x = Some r && not (is_visit x)) records in
  let volume_of ~mine r =
    List.exists
      (fun (v : volume) ->
        own v.vlabels = mine && (not (is_visit_volume v)) && match task_of (record_of_volume v) with Some x -> Id.equal x r | None -> false)
      volumes
  in
  let has_volume r = volume_of ~mine:true r in
  (* The hand-off (between B1 and B2): another principal's kept volume on
     [r]'s key, of this server's label (another server's or an unlabelled
     one stays not known), with no sandbox of anyone's on that key: seen,
     so that a host with a member there may make its own sandbox on it
     (U-2, SH-2) and compare it. Its collection stays its maker's (the
     collector destroys only its own label's). *)
  let others_kept r =
    (match server with
    | None -> false
    | Some sv ->
        List.exists
          (fun (v : volume) ->
            (not (own v.vlabels))
            && List.assoc_opt Control_plane.label_server v.vlabels = Some sv
            && (not (is_visit_volume v))
            && match task_of (record_of_volume v) with Some x -> Id.equal x r | None -> false)
          volumes)
    && not (List.exists (fun (x : record) -> task_of x = Some r && not (is_visit x)) records)
  in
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
    | None when others_kept r -> N.Seen (Absent { volume = true })
    | None when others_there r -> N.Not_known "another principal's sandbox or volume"
    (* Only with a mark (found by the world's runs, 80f2dfbq): what this
       guards (SH-0b, SH-3's "lost", the sweep) all needs one, and with
       none a slot not known reads as markless for ever, holding this
       host's K-3 and L1 (the markless guard). *)
    | None when others_may_run r && Option.bind (Id.Map.find_opt r views) (fun (v : Task_view.t) -> v.task.hosted.slot) <> None ->
        N.Not_known "another principal's host may run it (on a control plane not seen here)"
    | None -> N.Seen (Absent { volume = has_volume r })
  in
  (* The mirror's fetch, once a pass and only if a forge branch is read;
     failed, every member's forge branch is not known (1.6). *)
  let fetched = lazy (fetch ()) in
  let forge id =
    let view = Id.Map.find_opt id views in
    (* As for the rows ([observed]): the comparison's L1 and SH-4. *)
    let pr branch = match view with Some v -> pr_after ~pr v branch | None -> N.Not_asked in
    fst (member_forge ~code ~fetched:(Lazy.force fetched) ~pr ~work:(match view with Some v -> v.task.hosted.work | None -> Unknown) id)
  in
  let by_rule r = Id.Map.filter (fun _ (v : Task_view.t) -> Id.equal (root_of v) r) views in
  let observe ~markless ~status r =
    match Id.Map.find_opt r views with
    | None -> None
    | Some root ->
        Some (N.slot_of ~markless ~root ~by_rule:(by_rule r) ~views ~sandbox:(sandbox_obs r) ~status ~forge ())
  in
  let markless = N.markless (List.filter_map (observe ~markless:N.no_markless ~status:N.Not_asked) roots) in
  { views; records; volumes; roots; record_of; has_volume; by_rule; observe; markless; fetched }

let read_world ?pr ~client ~control ~project ~me ~code ~fetch () =
  let* l = api "tasks" (C.tasks client project C.no_filter) in
  let views = List.fold_left (fun m (v : Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty l in
  let* records = Control_plane.list control ~labels:[ (Control_plane.label_project, project) ] in
  let* volumes = Control_plane.volumes control ~labels:[ (Control_plane.label_project, project) ] in
  let server = match C.server_id client with Ok s -> s | Error _ -> None in
  Ok (world ?pr ~server ~views ~records ~volumes ~me ~code ~fetch ())

let markless ?pr ~client ~control ~project ~me ~code ~fetch () =
  let* w = read_world ?pr ~client ~control ~project ~me ~code ~fetch () in
  Ok w.markless

let pass_exn ?(after_status = ignore) ?(refuse = fun _ _ -> false) ?(changed = ignore) ?(export = fun ~root:_ _ -> ()) ?(rows = no_rows) ?(pr = no_pr) t ~client ~control ~project ~me ~code ~fetch ~busy ~earlier_turn =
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
    let own (r : record) = own_by ~me r.labels in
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
  t.passes <- t.passes + 1;
  let snapshot () = Hashtbl.fold (fun r (l : N.verdict) acc -> (r, l.at, l.releasable) :: acc) t.last [] |> List.sort compare in
  let released_before = snapshot () in
  let sweep_before = t.sweep in
  let before = t.unknown in
  t.unknown <- List.filter (fun k -> not (stopped k)) t.unknown;
  if t.unknown <> before then save t;
  (* This server's identity: its label on the volumes a host may take
     over (the hand-off); not read, none taken over. *)
  let server = match C.server_id client with Ok s -> s | Error _ -> None in
  let w = world ~pr ~server ~views ~records ~volumes ~me ~code ~fetch () in
  let { roots; record_of; by_rule; observe; markless; _ } = w in
  let write id updates =
    if refuse id updates then begin
      once t (Printf.sprintf "%s: %s refused by the test" (Id.to_string id) (String.concat "," (List.map Hosted.update_name updates)));
      false
    end
    else
    match C.As_host.update_hosted (C.As_host.of_client client) project id updates with
    | Ok _ -> true
    | Error e ->
        once t (Format.asprintf "%s: %s refused: %a" (Id.to_string id) (String.concat "," (List.map Hosted.update_name updates)) C.pp_error e);
        false
  in
  (* (b), the pin from the occupants (model 1.4; 80f2dfbq, B5a): an
     unpinned task of this host's recorded as an occupant on exactly one
     mark is pinned to that root, written here, before the comparisons. A
     compare-and-set from no pin: the runner's gate, the other writer,
     may have pinned it meanwhile; then this one is stale, and the pin
     written stands. *)
  List.iter (fun (id, u) -> ignore (write id [ u ])) (N.pins ~me views);
  (* B1b (P1): a turn this host does not know of (an attach's, A10; a
     lost channel's, A9) is seen by the control plane's busy read. The
     order is an invariant: the mark (read with the views, above), then
     busy, then the git status, and the status only on busy false. A turn
     running at the busy read: nothing compared. A turn that starts after
     it has written its Turn after the mark was read, so this pass's
     Occupants and Compared at that mark's turn are stale. Busy true, not
     known (null: paused, http mode, a failed or unsettled read) or a
     failed call: not compared ([Some] read). Its 404 on a sandbox a fresh
     listing still shows running: a control plane with no busy route,
     which stops the host ([No_busy_route]); not listed any more: gone
     since the listing, not compared. *)
  let busy_first (x : Control_plane.record) =
    match Control_plane.busy control x.id with
    | `Busy (Some false) -> None
    | `Busy (Some true) -> Some In_turn
    | `Busy None ->
        (* Said once: an http-mode sandbox (none made since B1b) is never
           compared while it runs. *)
        once t (Printf.sprintf "%s: busy not known (paused, http mode, or a read that did not settle): not compared" x.id);
        Some (Unread "busy: the control plane cannot tell (paused, http mode, or a read that did not settle)")
    | `Failed e -> Some (Unread ("busy: " ^ e))
    | `Not_found -> (
        match Control_plane.list control ~labels:[ (Control_plane.label_project, project) ] with
        | Ok rs when List.exists (fun (r : Control_plane.record) -> r.id = x.id && State.is_running r.state) rs ->
            raise (Control_plane.No_busy_route x.id)
        | Ok _ -> Some (Unread "gone since the listing")
        | Error e -> Some (Unread ("busy: a 404, then the listing: " ^ e)))
  in
  (* The collector's candidates: this pass's verdicts only. *)
  Hashtbl.reset t.collectable;
  (* The tasks whose rows were acted on this pass: each once, at its first
     slot (an occupant of two volumes is a member of both). *)
  let acted = Hashtbl.create 8 in
  (* What this pass said: the views were read before its told marks were
     written, so a saying is made once a pass (B4a). *)
  let said_now = Hashtbl.create 8 in
  List.iter
    (fun r ->
      let key = Option.bind (record_of r) (fun x -> x.key) in
      let status_read =
        match (record_of r, code) with
        | Some x, Mirror c when State.is_running x.state ->
            if (match key with Some k -> List.mem k t.unknown | None -> false) then Unread "turns not known since a start without the state file"
            else (
              match busy_first x with
              | Some not_read -> not_read
              | None -> (
                  match git_status control x.id with
                  | Error e -> Unread ("git status: " ^ e)
                  | Ok None -> Unread "no git repository"
                  | Ok (Some g) -> (
                      (* A slot no task's rule gives any more (in the scope by its
                         volume): an earlier run's turn in it would be mapped to
                         its task's root as it is now, not to this sandbox, so
                         any earlier turn still awaited holds it. *)
                      let unmapped = Id.Map.is_empty (by_rule r) in
                      let turn_running = busy r || (unmapped && earlier_turn ()) in
                      (* The status reads the sandbox's branches against the
                         mirror's base: a reader of the pass's one fetch
                         (B2b-2c), forced before it, its outcome shared. *)
                      let fetched = Result.is_ok (Lazy.force w.fetched) in
                      (* A copy of a task pinned elsewhere (kx0m7ttm, S1), by
                         the views this pass read. Its branch as fetched only
                         after a fetch that answered: else the mirror's ref
                         may be one the forge deleted, pruned at the next. *)
                      let copy_ref id =
                        match Option.bind (Id.Map.find_opt id views) (N.copy_ref ~root:r) with
                        | Some N.Pushed when not fetched -> None
                        | r -> r
                      in
                      match Status_read.of_git ~code:c ~turn_running ~copy_ref g with Ok st -> Read st | Error e -> Unread e)))
        (* A project with no repository: no task branch, nothing to
           export, nothing S1 keeps; a running sandbox reads as seen with
           no branches, its turn as known (80f2dfbq, B1a: unread, the slot
           was never compared and SH-1 kept it running for ever). *)
        | Some x, No_repository when State.is_running x.state ->
            if (match key with Some k -> List.mem k t.unknown | None -> false) then Unread "turns not known since a start without the state file"
            else (
              match busy_first x with
              | Some not_read -> not_read
              | None -> Read { tips = Id.Map.empty; turn_running = busy r || (Id.Map.is_empty (by_rule r) && earlier_turn ()) })
        | Some x, Not_ready why when State.is_running x.state -> Code_not_ready why
        | _ -> Not_running
      in
      let status =
        match status_read with
        | Read st -> N.Seen st
        | In_turn -> N.Not_known "busy: a turn or a process running"
        | Code_not_ready why | Unread why -> N.Not_known why
        | Not_running -> N.Not_asked
      in
      (match status with N.Seen _ -> after_status r | _ -> ());
      match observe ~markless ~status r with
      | None -> ()
      | Some so ->
          (* Only a slot with a volume is the collector's (and only its
             holds read the forge: B2b-2c), as the world asks it. *)
          if w.has_volume r && N.collectable so then Hashtbl.replace t.collectable r ();
          (match status with
          | N.Seen { turn_running = true; _ } -> once t (Printf.sprintf "%s: a turn running: not compared" (Id.to_string r))
          | _ -> ());
          (* SH-0b: a collecting mark with neither volume nor sandbox, the
             destroy done and its record not (a stop between them): the
             one write of the collection the pass makes (the rest is the
             collector's). *)
          let gone n = List.mem (N.Record (Hosted.Collected { turn = n })) (N.slot_needs so) in
          (match (N.collecting_at so, N.resetting_at so) with
          | Some n, _ when gone n ->
              if write r [ Hosted.Collected { turn = n } ] then t.log (Printf.sprintf "shadow: %s: collected (its volume found gone)" (Id.to_string r))
          (* A person's reset: ended as its command does (n2epk78x). *)
          | None, Some n when gone n ->
              let collected () = if write r [ Hosted.Collected { turn = n } ] then Ok () else Error "refused" in
              let left =
                Reset_end.record ~client ~project ~me ~root:r ~members:(List.map snd (Id.Map.bindings so.members)) ~collected:(Some collected)
                  ~lost:Reset_end.begun_earlier
              in
              t.log (Printf.sprintf "shadow: %s: a reset's volumes found gone: %s" (Id.to_string r) (if left = [] then "recorded" else String.concat "; " left))
          | _ -> ());
          let mark_turn = match Option.bind (Id.Map.find_opt r views) (fun (v : Task_view.t) -> v.task.hosted.slot) with Some s -> s.turn | None -> 0 in
          (* The task rows of this host's own members here (80f2dfbq,
             B2b-2a), as the world's pass: what they want of the slot
             (Compare, Make_sandbox, Export) and what they act on. *)
          let own_obs =
            Id.Map.fold
              (fun id (v : Task_view.t) acc ->
                if Handle.equal v.task.owner me then
                  let o = observed ~notice_after:rows.notice_after ~pr ~code ~fetched:w.fetched ~forge:(rows.forge ()) ~has_forge:rows.has_forge ~now:(rows.now ()) ~slot:so v in
                  (id, o) :: acc
                else acc)
              so.members []
            |> List.rev
          in
          let own_needs = List.map (fun (id, (o : N.observed)) -> (id, o.task, N.needs o)) own_obs in
          (* A saying posted, then its told mark (B4a): a stop between says
             it twice, never not at all. *)
          let say_on id (v : Task_view.t) ~pr sy =
            let k = N.told_key sy in
            if not (Hashtbl.mem said_now (id, k)) then begin
              Hashtbl.replace said_now (id, k) ();
              if rows.say v ~pr sy then ignore (write id [ Hosted.Add_told k ])
            end
          in
          (* SH-3 (B4a), on the root: a dirty slot's volume gone outside
             the host; taken back once the slot is no longer so. *)
          (match Id.Map.find_opt r views with
          | Some rv ->
              let lost_now = N.dirty so && so.sandbox = N.Seen (Absent { volume = false }) in
              (* The recorded strays not told yet (S2), whatever the slot. *)
              List.iter (function N.Say ((Stray _ | Strays_more) as sy) -> say_on r rv ~pr:N.Not_asked sy | _ -> ()) (N.slot_needs so);
              if lost_now then List.iter (function N.Say (Lost _ as sy) -> say_on r rv ~pr:N.Not_asked sy | _ -> ()) (N.slot_needs so)
              else
                List.iter
                  (function Hosted.Told.Lost _ as k -> ignore (write r [ Hosted.Remove_told k ]) | _ -> ())
                  (Hosted.Told.elements rv.task.hosted.told)
          | None -> ());
          let wants n = List.exists (fun (_, _, ns) -> List.mem n ns) own_needs in
          (* P1's bound (coalesce-e8 on 7d680576): a clean slot compared for
             its members' rows again only once the mark's turn or one of
             those members' values changed. A row the comparison cannot
             settle (a member it judges nothing of: its forge not asked,
             the markless guard, held) wants it again at every pass;
             compared once per change, not per pass. *)
          let row_key = (mark_turn, List.filter_map (fun (id, (v : Task_view.t), ns) -> if List.mem N.Compare ns then Some (id, v.task.hosted.work) else None) own_needs) in
          let row_compare = (not (N.dirty so)) && wants N.Compare && Hashtbl.find_opt t.row_compared r <> Some row_key in
          (* What the last read left unsettled outlives the sandbox (the
             sweep compares with it); a release does not (the review of
             e414b6a, R1). *)
          let release ?seen ?(read = true) ok =
            let seen = match seen with Some sn -> sn | None -> (match Hashtbl.find_opt t.last r with Some l -> l.seen | None -> None) in
            Hashtbl.replace t.last r { at = mark_turn; releasable = ok; read = read && ok; seen }
          in
          let unknown_turns = match key with Some k -> List.mem k t.unknown | None -> false in
          (match status with
          | N.Seen _ -> Hashtbl.remove t.unreadable r
          | _ -> ());
          let down = match so.sandbox with N.Seen (Suspended _ | Ended _) -> true | _ -> false in
          (match status with
          (* Down, and nothing to start it for, or no way to read it ([keep]):
             released if clean; a dirty one keeps the verdict it has, whole,
             the sweep's record in it. A suspended one not judged at this turn
             is left so until the code is ready. *)
          | N.Not_asked when down -> (
              let last = Hashtbl.find_opt t.last r in
              let rows = List.concat_map (fun (_, _, ns) -> ns) own_needs in
              let wakes = N.wakes so ~rows ~compared:(Hashtbl.find_opt t.row_compared r = Some row_key) last in
              let not_ready = match code with Not_ready _ -> true | No_repository | Mirror _ -> false in
              let given_up = match Hashtbl.find_opt t.unreadable r with Some u -> u.at = mark_turn && u.reads >= reads_max | None -> false in
              if wakes && not (not_ready || given_up) then release false
              else begin
                if wakes then
                  once t
                    (Printf.sprintf "%s: down, with something to read, and not started for it: %s" (Id.to_string r)
                       (if not_ready then "the project's code is not ready" else Printf.sprintf "its status not read %d times since its last turn" reads_max));
                (* By its record: one that is suspended is seen as exited. *)
                let suspended = match record_of r with Some x -> x.suspended <> None | None -> false in
                match last with
                | Some { at; releasable = true; _ } when at = mark_turn -> ()
                | None | Some { releasable = true; _ } when wakes && not_ready && suspended -> ()
                | _ -> release ~read:false true
              end)
          (* Clean: released, unless its own members' rows still want the
             sandbox (W-3's export, a make) or a comparison not made for
             them yet (the world's rule). *)
          | N.Seen { turn_running = false; _ } when not (N.dirty so) ->
              if wants N.Export || wants N.Make_sandbox then release false
              else if not row_compare then release true
          | N.Seen { turn_running = false; _ } -> ()
          (* Not held while its turns are not known (the review of
             fb209d8, R1): today's rule stops it when it would, and that
             stop is what makes them known again. *)
          | N.Not_known _ when unknown_turns ->
              once t (Printf.sprintf "%s: its turns not known: not held (today's rule stops it, which makes them known)" (Id.to_string r));
              release ~read:false true
          (* A status not read three passes in a row: not held, so that
             today's handling (its problems, a recreate) is not stood in
             the way of. *)
          | N.Not_known why when record_of r <> None ->
              let u = Option.value (Hashtbl.find_opt t.unreadable r) ~default:{ passes = 0; at = mark_turn; reads = 0 } in
              let failed = match status_read with Unread _ -> 1 | Read _ | In_turn | Code_not_ready _ | Not_running -> 0 in
              let n = u.passes + 1 in
              Hashtbl.replace t.unreadable r { passes = n; at = mark_turn; reads = ((if u.at = mark_turn then u.reads else 0) + failed) };
              if n >= reads_max then begin
                once t (Printf.sprintf "%s: its status not read %d passes (%s): not held" (Id.to_string r) n why);
                release ~read:false true
              end
              else release false
          | _ -> release false);
          if (N.dirty so || row_compare) && (match status with N.Seen { turn_running = false; _ } -> true | _ -> false) then begin
            Hashtbl.replace t.row_compared r row_key;
            let c = N.comparison ~me so in
            (* The world's order (c62bbe1b point 3): the occupants first;
               refused (stale, or not this host's right), the comparison's
               says are dropped and the slot left to the next pass or to
               its root's owner's host. A late answer is not taken
               (point 7): [write] counts only a known success. *)
            let fresh = match c.occupants with Some (turn, occupants) -> write r [ Hosted.Occupants { turn; occupants } ] | None -> true in
            let all = List.for_all (fun (id, u) -> write id [ u ]) c.updates in
            (* The comparison's sayings (B4a): another's member unsettled,
               a markless guard seen, the volume's strays on its root (S2,
               their take-backs among the updates above). *)
            let says = if fresh then N.to_say so c else [] in
            List.iter (fun (id, sy) -> match Id.Map.find_opt id views with Some v -> say_on id v ~pr:N.Not_asked sy | None -> ()) says;
            (* Take-backs (B4a, 1bfb8cfc): a member no longer unsettled
               here, or no longer guarded by a markless slot, has its mark
               taken back, so that it is said again if it returns. *)
            (* A take-back that fails (a 429, a 5xx) keeps the slot dirty,
               as a failed update does: the next pass compares again and
               takes it back, instead of a clean slot keeping a stale mark
               until its next turn (coalesce-e8 on 9b91fbd). *)
            let taken_back = ref true in
            let write id u = let ok = write id u in if not ok then taken_back := false; ok in
            if fresh then
              Id.Map.iter
                (fun id (v : Task_view.t) ->
                  let unsettled_now = List.exists (function x, N.Unsettled_member _ -> Id.equal x id | _ -> false) c.unsettled in
                  List.iter
                    (function
                      | Hosted.Told.Unsettled_member _ as k when not unsettled_now -> ignore (write id [ Hosted.Remove_told k ])
                      | Start_held k when (k :> string) = "markless" && Id.Set.is_empty so.markless.maybe ->
                          ignore (write id [ Hosted.Remove_told (Start_held k) ])
                      (* The rewrite under a waiting head (B4c-1;
                         coalesce-e8 on f3051c6d): its branch back at that
                         head, nothing new to export, the work still
                         waiting there: taken back, so that a later rewrite
                         under it is said again. New work on top of it is
                         exported (another head: pruned). *)
                      | Rewritten_under h as k
                        when Handle.equal v.task.owner me
                             && (match (v.task.hosted.work, status) with
                             | Waiting w, N.Seen st -> w.head = h && (N.tip_of st id).head = Some h
                             | _ -> false) ->
                          ignore (write id [ Hosted.Remove_told k ])
                      | _ -> ())
                    (Hosted.Told.elements v.task.hosted.told))
                so.members;
            let clean = match c.mark with `Compared n when all && fresh && !taken_back -> write r [ Hosted.Compared { turn = n } ] | _ -> false in
            (* Releasable (7a, H1): clean now, or nothing of this host's to
               write, export or mark, only another owner's unsettled member
               left. Every export the comparison decides is due: the typed
               rules decide them since B2b-1 (80f2dfbq). *)
            release ~seen:(if fresh then N.last_read so c else None)
              (N.releasable ~due:(fun _ -> true) so c
              && fresh
              && match c.mark with `Compared _ -> clean | `Stays_dirty -> true);
            (* The exports, once the comparison's writes are taken: each at
               the head its status read gave, fenced by the mark's turn
               (Exporter.export_tasks). *)
            match status with
            | N.Seen st when fresh && all && c.exports <> [] ->
                let items =
                  List.filter_map
                    (fun id ->
                      match (Id.Map.find_opt id views, (N.tip_of st id).head) with
                      | Some v, Some h -> Some (v, h, mark_turn)
                      | _ -> None)
                    c.exports
                in
                export ~root:r items
            | _ -> ()
          end;
          (* The task rows' actions (80f2dfbq, B2b-2a), each task once a
             pass, in the world's order. *)
          List.iter
            (fun (id, (v : Task_view.t), ns) ->
              if not (Hashtbl.mem acted id) then begin
                Hashtbl.replace acted id ();
                List.iter
                  (function
                    (* W-3 (P2 of the review of 7d680576): only at the head
                       waiting, read in the sandbox now. Past it, the
                       comparison's K-5 exported it; not containing it (a
                       rewrite after the mirror lost it), nothing to export
                       here: L1's, by the lost door. *)
                    | N.Export -> (
                        match (status, v.task.hosted.work) with
                        | N.Seen ({ turn_running = false; _ } as st), Waiting { head; _ } when (N.tip_of st id).head = Some head ->
                            export ~root:r [ (v, head, mark_turn) ]
                        | _ -> ())
                    | N.Push h -> rows.push v h
                    (* F-2 (B3b): at the head its value names. *)
                    | N.Pull_request -> ( match v.task.hosted.work with At_forge { head; _ } -> rows.pull_request v head | _ -> ())
                    | N.Record u -> ignore (write id [ u ])
                    (* The export's own sayings (cd446e07 §4): posted, then
                       the told mark, so a stop between says it twice,
                       never not at all. Every other saying is B4's. *)
                    (* F-4 where the follower already said the pull
                       request merged or closed at that head (B4b), whose
                       branch may then go: marked, not said twice. Moved
                       and conflict leave the branch where it is. F-3 is
                       said all the same: a push by another after it was
                       closed is news (71mfyedm); and F-4 where the merge
                       can't tell, the one note that says its volume is kept
                       and how to let it go (vysgc915). *)
                    | N.Say (Branch_gone _ as sy)
                      when (match List.assoc_opt id own_obs with
                           | Some { N.copies_at = Seen { forge = Merge_not_known; _ }; _ } -> false
                           | _ -> true)
                           && (match v.task.hosted.work with
                           | At_forge a ->
                               List.exists
                                 (function Hosted.Told.Pr_outcome (h, (Merged | Closed)) -> h = a.head | _ -> false)
                                 (Hosted.Told.elements v.task.hosted.told)
                           | _ -> false) ->
                        ignore (write id [ Hosted.Add_told (N.told_key sy) ])
                    (* Every other saying of the rows (B4a): F-1, F-3,
                       F-4, W-2, R-2, worded from its observation. *)
                    | N.Say sy ->
                        let pr = match List.assoc_opt id own_obs with Some (o : N.observed) -> o.pr | None -> N.Not_asked in
                        say_on id v ~pr sy
                    | Keep_volume | Work_in_sandbox | Session _ | Compare | Make_sandbox -> ())
                  ns
              end)
            own_needs)
    roots;
  (* SH-1 by this host's own records, not its scope (80f2dfbq, plan
     48e1b4f6). An own running sandbox whose slot left this host's scope
     (its task reassigned, a pin moved) is never compared here, so its
     root has no verdict and the hold kept it running for ever, silently,
     which also barred the hand-off (a running sandbox is not taken over).
     Busy first, as for any read (B1b): false, released at its mark's turn
     (no comparison, no mark written: the slot is not this host's to
     judge); today's rule then stops or removes it, the volume kept, its
     mark as it is (S1), another member's host takes it over and its
     maker's collector judges it later. True, null or a failed read: kept,
     said once. The same release path as an in-scope slot's, with its
     window: a Turn an attach writes after this read makes [keep] true
     again, unless today's stop read the turn before it; no committed work
     is at risk there (the volume is kept), at most an attach's running
     turn is cut short. One that is suspended runs nothing: released at
     once (qvrt4rt7). A paused or exited one is not released here: the hold
     makes it wanted running (Sandbox's shadow_hold), so it is recreated if
     it may be, then read and released at a later pass. *)
  let mine_label (x : Control_plane.record) = own_by ~me x.labels in
  List.iter
    (fun (x : Control_plane.record) ->
      match Control_plane.task_of x with
      | Some r when mine_label x && (not (Control_plane.is_visit x)) && (not (List.mem r roots)) && (State.is_running x.state || x.suspended <> None) -> (
          let mark_turn = match Option.bind (Id.Map.find_opt r views) (fun (v : Task_view.t) -> v.task.hosted.slot) with Some s -> s.turn | None -> 0 in
          let release () = Hashtbl.replace t.last r { N.at = mark_turn; releasable = true; read = false; seen = None } in
          if x.suspended <> None then release ()
          else
          match Control_plane.busy control x.id with
          | `Busy (Some false) -> release ()
          | `Busy (Some true) -> once t (Printf.sprintf "%s: out of this host's scope, busy: kept running for now" x.id)
          | `Busy None -> once t (Printf.sprintf "%s: out of this host's scope, busy not known: kept running for now" x.id)
          | `Not_found -> once t (Printf.sprintf "%s: out of this host's scope, its busy read a 404: kept running for now" x.id)
          | `Failed e -> once t (Printf.sprintf "%s: out of this host's scope, busy: %s: kept running for now" x.id e))
      | _ -> ())
    records;
  (* SH-2, the sweep (7a): this host's own slot with a kept volume and no
     sandbox (seen absent: its own volume, or since the hand-off another
     principal's of this server's label; never one not known), its mark
     dirty or none, and no other owner's member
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
  (* Not swept again while nothing the last read left unsettled has
     changed (Host_needs.sweep_again; the review of the world change, W1):
     a memory alone would bar it for good, no memory remake it for
     nothing. *)
  (* Since B2b-2a (80f2dfbq, point 1 of 6fefe46e) also the carrier of
     the task rows' Make_sandbox (U-2, W-3: a member's work to compare or
     export again from its kept volume), the mark clean or not. *)
  let rows_make (so : N.slot_observed) =
    Id.Map.exists
      (fun _ (v : Task_view.t) ->
        Handle.equal v.task.owner me
        && List.mem N.Make_sandbox
             (N.needs (observed ~notice_after:rows.notice_after ~pr ~code ~fetched:w.fetched ~forge:(rows.forge ()) ~has_forge:rows.has_forge ~now:(rows.now ()) ~slot:so v)))
      so.members
  in
  let candidate r =
    (not (not_mine r))
    &&
    match w.observe ~markless:N.no_markless ~status:N.Not_asked r with
    | Some so ->
        (match so.N.sandbox with N.Seen (Absent { volume = true }) -> true | _ -> false)
        && N.sweep_again so (match Hashtbl.find_opt t.last r with Some l -> l.seen | None -> None)
        && (((match Option.bind (Id.Map.find_opt r views) (fun (v : Task_view.t) -> v.task.hosted.slot) with None -> true | Some s -> Hosted.dirty s)
            && not (others_unsettled r))
           || rows_make so)
    | None -> false
  in
  let read r = match Hashtbl.find_opt t.last r with Some l -> l.read | None -> false in
  let being_swept r = List.mem r roots && record_of r <> None && not (read r) in
  (* A root swept and never read (its sandbox refused, its budget spent,
     a broken volume; the review of fb209d8, R3): given up after five
     passes, said once, and come back to twenty passes later, so that the
     sweep goes on past it. *)
  Hashtbl.filter_map_inplace (fun _ at -> if t.passes - at < 20 then Some at else None) t.skipped;
  let fresh_candidate r = candidate r && not (Hashtbl.mem t.skipped r) in
  let next =
    match t.sweep with
    | Some r when (being_swept r || candidate r) && t.sweep_tries < 5 -> Some r
    | Some r when being_swept r || candidate r ->
        once t (Printf.sprintf "%s: swept for %d passes, not read: the sweep goes on past it, back to it later" (Id.to_string r) t.sweep_tries);
        Hashtbl.replace t.skipped r t.passes;
        List.find_opt fresh_candidate roots
    | _ -> List.find_opt fresh_candidate roots
  in
  if next <> t.sweep then begin
    t.sweep_tries <- 0;
    Option.iter (fun r -> t.log (Printf.sprintf "shadow: sweeping %s's volume (made to be read)" (Id.to_string r))) next
  end
  else if next <> None && not (Option.fold ~none:false ~some:read next) then t.sweep_tries <- t.sweep_tries + 1;
  t.sweep <- next;
  (* The reconciler asked for a pass when what it reads of this changed:
     the host's own writes raise no event it would wake on. *)
  let released_after = snapshot () in
  if released_after <> released_before || t.sweep <> sweep_before then changed ();
  Ok ()

let pass ?after_status ?refuse ?changed ?export ?rows ?pr t ~client ~control ~project ~me ~code ~fetch ~busy ~earlier_turn =
  match pass_exn ?after_status ?refuse ?changed ?export ?rows ?pr t ~client ~control ~project ~me ~code ~fetch ~busy ~earlier_turn with
  | Ok () -> ()
  | Error e -> t.log ("shadow: pass not made: " ^ e)
  | exception (Control_plane.No_busy_route _ as e) -> raise e
  | exception e -> t.log ("shadow: pass failed: " ^ Printexc.to_string e)

(* ---------- The collection's protocol (model 2.3; 80f2dfbq, commit 5a) ---------- *)

type collected = [ `Destroyed | `Kept of string | `Unfinished of string ]

let collect ?(stop_after = 0) ?pr t ~client ~control ~project ~me ~code ~fetch ~root ~destroy : collected =
  let write us =
    match C.As_host.update_hosted (C.As_host.of_client client) project root us with
    | Ok _ -> Ok ()
    | Error e -> Error (Format.asprintf "%s refused: %a" (String.concat "," (List.map Hosted.update_name us)) C.pp_error e)
  in
  let log m = t.log (Printf.sprintf "%s: the collection: %s" (Id.to_string root) m) in
  let observed w = w.observe ~markless:w.markless ~status:N.Not_asked root in
  let give_up n why =
    (match write [ Hosted.Not_collected { turn = n } ] with Ok () -> () | Error e -> log e);
    log ("given up: " ^ why);
    `Kept why
  in
  (* Steps 2 to 4, on a collecting mark at [n]. *)
  let finish n : collected =
    match read_world ?pr ~client ~control ~project ~me ~code ~fetch () with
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
              else if stop_after = 2 then `Unfinished "stopped (a test's)"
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
  match read_world ?pr ~client ~control ~project ~me ~code ~fetch () with
  | Error e -> kept e
  | Ok w -> (
      match Option.bind (Id.Map.find_opt root w.views) (fun (v : Task_view.t) -> v.task.hosted.slot) with
      | None -> kept "no mark: a volume with no mark is not collected (A11's markless case: its first comparison marks it)"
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
