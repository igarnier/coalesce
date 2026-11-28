(* The world of g028244k's model, for its checks (sgqj9d7n; plan note
   3c7621c8). A functor over the code under test (Host_needs), so that the
   world's facts cannot read the host's value but through it.

   The facts, written only by world actions: commits (integers); each
   root's volume (a task's branch, newest first) and its ghost sets (every
   commit ever made there, per task, never removed); the sandbox and
   whether a turn runs; the forge's branches; the mirror's pending refs;
   the base (what a merge brought in). The tasks are core's State, every
   operation through Op.apply with its actor's rights, every write of the
   host's value through O14 (P-4): a refused write did nothing.

   A host is an interpreter of needs, the most eager the model allows: it
   collects as soon as [collectable] holds and deletes a sandbox as soon
   as nothing needs it (R6). A pass is a list of steps; a stop drops the
   rest, a world action may fall between two (R1, R3). *)

open Coalesce_core
module N = Coalesce_api.Host_needs
module V = Coalesce_api.V1

module type Under_test = sig
  val needs : N.observed -> N.need list
  val slot_needs : N.slot_observed -> N.need list
  val comparison : me:Handle.t -> N.slot_observed -> N.comparison
  val collectable : N.slot_observed -> bool
  val first_prompt :
    unswept:Id.Set.t -> views:V.Task_view.t Id.Map.t -> V.Task_view.t -> [ `Pinned | `Go | `Pin of Id.t | `Occupant | `Unswept of Id.t ]

  (** The collection through [Collecting] and [Collected] (model 2.3); a
      variant goes without them. *)
  val collect_guarded : bool

  (** A variant's: the mark dropped at [Collected] (as before T1), so the
      next turn on that root starts again at 1. *)
  val turn_restarts : bool
end

module Real : Under_test = struct
  let needs = N.needs
  let slot_needs = N.slot_needs
  let comparison = N.comparison
  let collectable = N.collectable
  let first_prompt = N.first_prompt
  let collect_guarded = true
  let turn_restarts = false
end

type commit = int

let head_of c : Hosted.head = Result.get_ok (Hosted.head_of_string (Printf.sprintf "%040x" (c + 1)))

(* The interpreter's one parameter (P-3): whether the slot's turn is read
   with the observation, before the status (right), or after it. *)
type order = Turn_before_status | Turn_after_status

type call = Value | Mirror | Push | Status | Create | Delete | Collect | Listing | Fetch
type outcome = Refused | Not_known_not_done | Not_known_done

type action =
  (* The agent's *)
  | Turn_start of int
      (** a task's index: its owner's host starts its session, in its slot
          by today's rule (a host prompts its own tasks only; a visit has a
          sandbox of its own, A6) *)
  | Commit of int * int  (** a task's index, naming the slot; the committing task's index *)
  | Turn_end of int
  | Complete of int
  | Stray_commit of int * int
      (** F4: during a turn in the slot a task's index names, a commit on
          another task's branch, member or not (fixed runs only) *)
  (* A person's *)
  | Delete_branch of int * int
      (** a person deletes a task's branch in the volume of the slot a
          task's index names, its commits with it (as a reset, F5: S1's
          stated exception; fixed runs only) *)
  | Reassign of int * int
  | Reopen of int
  | Ask_review of int  (** the person made its reviewer: its next Complete submits it *)
  | Send_back of int  (** the reviewer asks for changes: in review -> in progress, the round kept *)
  | Approve of int
  | Cancel of int
  | Move of int * int option
  | Give_up of int
  | Lift of int
  (* At the forge *)
  | Forge_push of int
  | Forge_delete of int
  | Forge_replace of int
  | Merge_and_delete of int
  (* The host's, and faults *)
  | Pass of int  (** principal index *)
  | Stop_after of int * int
  | Stop_in_export of int * int  (** principal, the j-th step inside an export (F1 in X3, X5) *)
  | During_pass of int * int * action list
  | During_collection of int * action list  (** principal; acts right after a collection's first read (R3) *)
  | Fail_next of int * call * outcome
  | Lose_mirror
  | Stall of int
      (** F2, an answer late: the principal's next comparison sends its
          mark's writes (Occupants, Compared) but they arrive only at its
          [Arrive], whatever happened meanwhile *)
  | Arrive of int
  | Wipe  (** the switch (C1): every value and mark emptied *)

let call_s = function
  | Value -> "Value" | Mirror -> "Mirror" | Push -> "Push" | Status -> "Status" | Create -> "Create" | Delete -> "Delete"
  | Collect -> "Collect" | Listing -> "Listing" | Fetch -> "Fetch"
let outcome_s = function Refused -> "Refused" | Not_known_not_done -> "Not_known_not_done" | Not_known_done -> "Not_known_done"

let rec show_action = function
  | Turn_start t -> Printf.sprintf "Turn_start %d" t
  | Commit (r, t) -> Printf.sprintf "Commit (%d, %d)" r t
  | Turn_end r -> Printf.sprintf "Turn_end %d" r
  | Complete t -> Printf.sprintf "Complete %d" t
  | Stray_commit (r, t) -> Printf.sprintf "Stray_commit (%d, %d)" r t
  | Delete_branch (r, t) -> Printf.sprintf "Delete_branch (%d, %d)" r t
  | Reassign (t, p) -> Printf.sprintf "Reassign (%d, %d)" t p
  | Reopen t -> Printf.sprintf "Reopen %d" t
  | Cancel t -> Printf.sprintf "Cancel %d" t
  | Move (t, None) -> Printf.sprintf "Move (%d, None)" t
  | Move (t, Some p) -> Printf.sprintf "Move (%d, Some %d)" t p
  | Ask_review t -> Printf.sprintf "Ask_review %d" t
  | Send_back t -> Printf.sprintf "Send_back %d" t
  | Approve t -> Printf.sprintf "Approve %d" t
  | Give_up t -> Printf.sprintf "Give_up %d" t
  | Lift t -> Printf.sprintf "Lift %d" t
  | Forge_push t -> Printf.sprintf "Forge_push %d" t
  | Forge_delete t -> Printf.sprintf "Forge_delete %d" t
  | Forge_replace t -> Printf.sprintf "Forge_replace %d" t
  | Merge_and_delete t -> Printf.sprintf "Merge_and_delete %d" t
  | Pass p -> Printf.sprintf "Pass %d" p
  | Stop_after (p, k) -> Printf.sprintf "Stop_after (%d, %d)" p k
  | Stop_in_export (p, j) -> Printf.sprintf "Stop_in_export (%d, %d)" p j
  | During_pass (p, k, l) -> Printf.sprintf "During_pass (%d, %d, [ %s ])" p k (String.concat "; " (List.map show_action l))
  | During_collection (p, l) -> Printf.sprintf "During_collection (%d, [ %s ])" p (String.concat "; " (List.map show_action l))
  | Fail_next (p, c, o) -> Printf.sprintf "Fail_next (%d, %s, %s)" p (call_s c) (outcome_s o)
  | Lose_mirror -> "Lose_mirror"
  | Stall p -> Printf.sprintf "Stall %d" p
  | Arrive p -> Printf.sprintf "Arrive %d" p
  | Wipe -> "Wipe"

let show_run run = "[ " ^ String.concat "; " (List.map show_action run) ^ " ]"

(* A violation of a property, with where. *)
exception Broken of string

module World (U : Under_test) = struct
  type volume = { branches : commit list Id.Map.t; ghost : commit list Id.Map.t }
  type sandbox = Absent | Live | Suspended | Ended

  type t = {
    mutable state : State.t;
    roots : Id.t array;  (** the shape's roots, by index *)
    tasks : Id.t array;  (** every task, by index *)
    principals : Handle.t array;
    person : Handle.t;
    mutable volumes : volume Id.Map.t;  (** by root *)
    mutable sandbox : sandbox Id.Map.t;
    mutable turn : Id.Set.t;  (** roots whose sandbox has a turn running *)
    mutable forge : commit list Id.Map.t;
    mutable mirror : commit list Id.Map.t;
    mutable base : commit list;
    mutable merged : Hosted.head Id.Map.t;  (** merged, at that head *)
    mutable next : commit;
    mutable clock : float;
    mutable stop : (int * int) list;  (** principal, steps *)
    mutable stop_export : (int * int) list;  (** principal, steps inside exports *)
    mutable during : (int * int * action list) list;
    mutable during_collection : (int * action list) list;  (** armed until a pass of its host reads a slot to collect *)
    mutable fails : (int * call * outcome) list;
    mutable stalled : int list;  (** principals whose next comparison's mark writes arrive late *)
    mutable late : (int * (Id.t * Hosted.update list)) list;  (** those writes, waiting *)
    order : order;
    (* Counts, for the generator's minimums. *)
    mutable collected : int;
    mutable stopped_in_export : int;
    mutable two_owner_comparisons : int;
    mutable held : Id.Set.t;  (** at P1: the tasks it excused, held occupants said (1.4) *)
    mutable pushes : (Id.t * Hosted.head) list;  (** every push done, newest first (C1's "nothing exported again") *)
    mutable gone : (Id.t * Hosted.head) list;  (** heads a person took off the forge: deleted, replaced, merged and deleted *)
    mutable rule : (State.t * Id.t Id.Map.t) option;  (** today's rule over one state, each task's root *)
  }

  let now w = Timestamp.of_unix_seconds w.clock
  let ctx w actor kind = { Op.actor; now = now w; is_member = (fun _ -> true); kind }

  let view w id = V.Task_view.of_state w.state ~etag:"" id

  (* A task's slot: today's rule (Workstreams, SPEC §10.4), by its owner's
     index, over the typed pin. Computed once per state. *)
  let root_of w id =
    let roots =
      match w.rule with
      | Some (st, m) when st == w.state -> m
      | _ ->
          let views = Id.Map.mapi (fun id _ -> view w id) (State.tasks w.state) in
          let idx = Array.map (fun p -> Coalesce_api.Workstreams.index ~pin:Hosted_pin ~me:p views) w.principals in
          let m =
            Id.Map.mapi
              (fun id (t : Task.t) ->
                match Array.find_index (Handle.equal t.owner) w.principals with
                | Some i -> Coalesce_api.Workstreams.root_of idx.(i) id
                | None -> id)
              (State.tasks w.state)
          in
          w.rule <- Some (w.state, m);
          m
    in
    match Id.Map.find_opt id roots with Some r -> r | None -> id

  let members w r =
    Id.Map.filter (fun id _ -> Id.equal (root_of w id) r) (State.tasks w.state)


  (* ---------- Calls, and their failures (R4) ---------- *)

  (* [true]: done; [`Stop]: the host must not go on with this need. *)
  let call w p c (f : unit -> unit) =
    match List.partition (fun (q, c', _) -> q = p && c' = c) w.fails with
    | (_, _, o) :: rest, others -> (
        w.fails <- rest @ others;
        match o with
        | Refused | Not_known_not_done -> false
        | Not_known_done ->
            f ();
            false)
    | [], _ ->
        f ();
        true

  (* A write of the host's value, through O14, as host [p]. *)
  let write w p task updates =
    call w p Value (fun () ->
        match Op.apply (ctx w w.principals.(p) (Agent { via_host = true })) w.state (Op.Host { task; updates }) with
        | Ok (st, _) ->
            w.state <- st;
            if U.turn_restarts && List.exists (function Hosted.Collected _ -> true | _ -> false) updates then
              w.state <- State.add w.state { (State.get w.state task) with hosted = Hosted.with_slot None (State.get w.state task).hosted }
        | Error _ -> ())


  (* A saying's mark: a refusal of its right fails the run (Q1 of the
     review of 34d2864), so that a say no one may write cannot hide;
     unless the state moved under the pass (a reassign, the switch): then
     [fresh ()], the same host's fresh read, would not make it, and the
     refusal is the stale read's (the review of d2a48e1, D1). *)
  let say w p task (s : N.saying) ~fresh =
    ignore
      (call w p Value (fun () ->
           match Op.apply (ctx w w.principals.(p) (Agent { via_host = true })) w.state (Op.Host { task; updates = [ Add_told (N.told_key s) ] }) with
           | Ok (st, _) -> w.state <- st
           | Error (Op.Hosted_right { reason; _ }) when fresh () ->
               raise (Broken (Printf.sprintf "a say refused: %s on %s by %s: %s" (Hosted.Told.key_to_string (N.told_key s)) (Id.to_string task) (Handle.to_string w.principals.(p)) reason))
           | Error _ -> ()))

  (* Whether core accepted it (the call done and the operation applied),
     a write that changes nothing included. *)
  let accepted w p task updates =
    let ok = ref false in
    let answered =
      call w p Value (fun () ->
          match Op.apply (ctx w w.principals.(p) (Agent { via_host = true })) w.state (Op.Host { task; updates }) with
          | Ok (st, _) ->
              w.state <- st;
              ok := true
          | Error _ -> ())
    in
    (* Not known (done or not): not known to the host to be accepted. *)
    answered && !ok

  let write_ok w p task updates =
    let before = (State.get w.state task).hosted in
    ignore (write w p task updates);
    not (Hosted.equal before (State.get w.state task).hosted) || updates = []

  (* ---------- S1 (R5, P-1, P-2) ---------- *)

  let s1_at_collection w r (v : volume) =
    Id.Map.iter
      (fun task ghost ->
        let at_forge = Option.value (Id.Map.find_opt task w.forge) ~default:[] in
        List.iter
          (fun c ->
            if not (List.mem c at_forge || List.mem c w.base) then
              raise
                (Broken
                   (Printf.sprintf "S1: the volume of %s collected with commit %d of %s at neither the forge nor the base"
                      (Id.to_string r) c (Id.to_string task))))
          ghost)
      v.ghost

  (* ---------- The observation ---------- *)

  let tip_of w v task : N.tip =
    let b = Option.value (Id.Map.find_opt task v.branches) ~default:[] in
    { head = (match b with c :: _ -> Some (head_of c) | [] -> None); ahead = List.length (List.filter (fun c -> not (List.mem c w.base)) b) }

  let forge_head w task = match Id.Map.find_opt task w.forge with Some (c :: _) -> Some (head_of c) | _ -> None

  (* [listed]: the control plane's listing answered; [fetched]: the
     mirror's fetch did (R5): else those inputs are not known. *)
  let slot_obs ?(listed = true) ?(fetched = true) ?root ~unswept w r ~status : N.slot_observed =
    let views = Id.Map.mapi (fun id _ -> view w id) (State.tasks w.state) in
    let sandbox : N.Sandbox_obs.t =
      match Id.Map.find_opt r w.sandbox with
      | Some Live -> Live { problems = [] }
      | Some Suspended -> Suspended { problems = [] }
      | Some Ended -> Ended { problems = [] }
      | Some Absent | None -> Absent { volume = Id.Map.mem r w.volumes }
    in
    (* The members by the rule, and the occupants: Host_needs adds them. *)
    N.slot_of ~unswept
      ~root:(match root with Some v -> v | None -> view w r)
      ~by_rule:(Id.Map.mapi (fun id _ -> view w id) (members w r))
      ~views
      ~sandbox:(if listed then Seen sandbox else Not_known "listing failed")
      ~status
      ~forge:(fun id -> { N.branch = (if fetched then Seen (forge_head w id) else Not_known "fetch failed"); merged = Id.Map.find_opt id w.merged })
      ()

  (* A host's scope (model 1.4): its tasks' roots by the rule (a pin
     included), the roots whose mark records one of its tasks as an
     occupant (R1: found through the mark), and its own tasks with a volume
     or a sandbox (the listing: a volume no rule gives any more, moved or
     its pin dropped at the switch, is still compared). *)
  let host_roots ?(listed = true) w me =
    let mine id = match State.find w.state id with Some (t : Task.t) -> Handle.equal t.owner me | None -> false in
    List.sort_uniq Id.compare
      (Id.Map.fold
         (fun id (t : Task.t) acc ->
           let acc = if Handle.equal t.owner me then root_of w id :: acc else acc in
           (* Known through the listing only. *)
           let acc = if listed && Handle.equal t.owner me && (Id.Map.mem id w.volumes || Id.Map.mem id w.sandbox) then id :: acc else acc in
           match t.hosted.slot with Some { occupants = Some { tasks = o; _ }; _ } when Id.Set.exists mine o -> id :: acc | _ -> acc)
         (State.tasks w.state) [])

  (* Its unswept slots: what is unswept does not depend on the hold, so
     read without it. *)
  let host_unswept ?(listed = true) ?(fetched = true) w me =
    N.unswept (List.map (fun r -> slot_obs ~listed ~fetched ~unswept:Id.Set.empty w r ~status:Not_asked) (host_roots ~listed w me))

  let status w r : N.status N.seen =
    match (Id.Map.find_opt r w.sandbox, Id.Map.find_opt r w.volumes) with
    (* Every branch in the volume, a member's or not. *)
    | Some Live, Some v -> Seen { tips = Id.Map.mapi (fun id _ -> tip_of w v id) v.branches; turn_running = Id.Set.mem r w.turn }
    | _ -> Not_known "no running sandbox"

  let obs ?(listed = true) ?(fetched = true) ~slot w id : N.observed =
    let fetched_or v = if fetched then N.Seen v else N.Not_known "fetch failed" in
    {
      task = view w id;
      slot;
      forge_branch = fetched_or (forge_head w id);
      pending_ref = fetched_or (match Id.Map.find_opt id w.mirror with Some (c :: _) -> Some (head_of c) | _ -> None);
      pr = Seen (match Id.Map.find_opt id w.merged with Some h -> Merged { url = ""; head = Some h } | None -> None_open);
      forge = `Answering;
      has_forge = false;
      now = now w;
    }

  (* ---------- A pass of host [p], as steps (R1, R3, R6) ---------- *)

  exception Stopped

  (* X5: push the pending ref, then record (model 4.3). *)
  let push w p id h step =
    match Id.Map.find_opt id w.mirror with
    | Some (c :: _ as branch) when head_of c = h ->
        step ();
        if call w p Push (fun () ->
               w.forge <- Id.Map.add id branch w.forge;
               w.pushes <- (id, h) :: w.pushes) then begin
          w.mirror <- Id.Map.remove id w.mirror;
          let t = State.get w.state id in
          let round = match t.hosted.work with Waiting { round; _ } -> round | _ -> None in
          step ();
          ignore (write w p id [ Set_work { expected = t.hosted.work; next = At_forge { head = h; round } } ])
        end
    | _ -> ()

  (* X3: the pending ref, Waiting, the push, At_forge. *)
  let export w p r id step in_export =
    match Id.Map.find_opt r w.volumes with
    | None -> ()
    | Some v -> (
        match Option.value (Id.Map.find_opt id v.branches) ~default:[] with
        | [] -> ()
        | c :: _ as branch ->
            in_export := true;
            step ();
            if call w p Mirror (fun () -> w.mirror <- Id.Map.add id branch w.mirror) then begin
              let t = State.get w.state id in
              let round = if State.eff w.state id = Eff.In_review then Result.to_option (Hosted.round_of_int t.round) else None in
              step ();
              ignore (write w p id [ Set_work { expected = t.hosted.work; next = Waiting { head = head_of c; round; since = now w } } ]);
              push w p id (head_of c) step
            end;
            in_export := false)

  (* [act]: a world action, for those that fall during the pass. *)
  let pass w p ~act =
    let me = w.principals.(p) in
    let steps = ref 0 in
    let budget = List.assoc_opt p w.stop in
    w.stop <- List.remove_assoc p w.stop;
    (* Armed until a pass of [p] enters an export, then spent. *)
    let export_budget = List.assoc_opt p w.stop_export in
    let export_steps = ref 0 in
    let during = List.filter (fun (q, _, _) -> q = p) w.during in
    w.during <- List.filter (fun (q, _, _) -> q <> p) w.during;
    let in_export = ref false in
    let step () =
      incr steps;
      (match budget with Some k when !steps > k -> raise Stopped | _ -> ());
      if !in_export then begin
        if !export_steps = 0 then w.stop_export <- List.remove_assoc p w.stop_export;
        incr export_steps;
        match export_budget with Some j when !export_steps > j -> raise Stopped | _ -> ()
      end;
      List.iter (fun (_, k, l) -> if k = !steps then List.iter act l) during
    in
    try
      step ();
      (* (b): its unpinned tasks recorded on one mark, pinned there, each
         a step, before the observation. *)
      List.iter
        (fun (id, u) ->
          step ();
          ignore (write w p id [ u ]))
        (N.pins ~me (Id.Map.mapi (fun id _ -> view w id) (State.tasks w.state)));
      (* The observation, once: stale for the rest of the pass (R1). *)
      (* The listing and the fetch, once a pass (R5); the scope's own
         volumes known through the listing. *)
      let listed = call w p Listing (fun () -> ()) in
      let fetched = call w p Fetch (fun () -> ()) in
      let roots = host_roots ~listed w me in
      (* The hold after a switch: its slots unswept, read once. *)
      let unswept = host_unswept ~listed ~fetched w me in
      (* The hold ended for a task of its own: its mark taken back. *)
      Id.Map.iter
        (fun id (t : Task.t) ->
          if Handle.equal t.owner me && N.unswept_ended ~unswept (view w id) then begin
            step ();
            ignore (write w p id [ Remove_told (Start_held N.unswept_kind) ])
          end)
        (State.tasks w.state);
      let seen =
        List.map
          (fun r ->
            let so = slot_obs ~listed ~fetched ~unswept w r ~status:Not_asked in
            (r, so, Id.Map.mapi (fun id _ -> obs ~listed ~fetched ~slot:so w id) so.members))
          roots
      in
      List.iter
        (fun (r, (so : N.slot_observed), task_obs) ->
          let mine = Id.Map.filter (fun _ (o : N.observed) -> Handle.equal o.task.task.owner me) task_obs in
          let task_needs = Id.Map.fold (fun id o acc -> acc @ List.map (fun n -> (id, n)) (U.needs o)) mine [] in
          let slot_n = U.slot_needs so in
          let wants n = List.exists (fun (_, x) -> x = n) task_needs || List.mem n slot_n in
          if wants N.Make_sandbox && Id.Map.find_opt r w.sandbox <> Some Live then begin
            step ();
            ignore
              (call w p Create (fun () ->
                   if not (Id.Map.mem r w.volumes) then w.volumes <- Id.Map.add r { branches = Id.Map.empty; ghost = Id.Map.empty } w.volumes;
                   w.sandbox <- Id.Map.add r Live w.sandbox))
          end;
          if wants N.Compare then begin
            step ();
            (* The status, read now; the mark's turn read with the
               observation (right), or after the status (variant 4). *)
            (* The pass's observation, with a fresh status (R4); the root
               re-read only by variant 4's order. *)
            let st = if call w p Status (fun () -> ()) then status w r else Not_known "status failed" in
            (* A step between the status and what follows: a real host
               has that gap, where variant 4 reads the mark. *)
            step ();
            let root = match w.order with Turn_before_status -> so.root | Turn_after_status -> view w r in
            let so_now = slot_obs ~listed ~fetched ~root ~unswept w r ~status:st in
            let owners =
              Id.Map.fold (fun _ (v : V.Task_view.t) acc -> if List.exists (Handle.equal v.task.owner) acc then acc else v.task.owner :: acc) so_now.members []
            in
            if List.length owners >= 2 then w.two_owner_comparisons <- w.two_owner_comparisons + 1;
            let c = U.comparison ~me so_now in
            (* The occupants first, whatever the judgement: they make the
               members the says below are about (the slot hosts' right
               reads them on the stored mark, N1). *)
            (* Stale (a turn, a collection, the switch since the read): the
               comparison was of a stale read, so its says are dropped
               (their right may rest on the mark it would have made); its
               updates are their own compare-and-sets. *)
            (* Stalled: the mark's writes sent, arriving late (F2); the
               rest of the comparison goes on as if they had not been
               answered. *)
            (* A stall waits for a comparison that would mark the slot clean
               (no update to write first): the one whose late answer
               matters. *)
            let late = List.mem p w.stalled && (match c.mark with `Compared _ -> c.updates = [] | `Stays_dirty -> false) in
            if late then begin
              w.stalled <- List.filter (fun q -> q <> p) w.stalled;
              let occ = match c.occupants with Some (turn, occupants) -> [ Hosted.Occupants { turn; occupants } ] | None -> [] in
              w.late <- (p, (r, occ)) :: w.late
            end;
            let fresh =
              match c.occupants with
              | Some _ when late -> false
              | Some (turn, occupants) ->
                  step ();
                  accepted w p r [ Hosted.Occupants { turn; occupants } ]
              | None -> true
            in
            (* The mark only after every update was written (S1). *)
            let all_written = List.for_all (fun (id, u) -> step (); write_ok w p id [ u ]) c.updates in
            (* A fresh read of the same slot by the same host, as the says'
               check: would it say this now? *)
            let again id () =
              List.mem r (host_roots w me)
              (* A fresh pass would write its Occupants first: with the mark
                 gone (the switch, a collection), the refusal is not its. *)
              && (State.get w.state r).hosted.slot <> None
              &&
              let so = slot_obs ~unswept:(host_unswept w me) w r ~status:(status w r) in
              List.mem_assoc id (U.comparison ~me so).unsettled
            in
            if fresh then List.iter (fun (id, s) -> step (); say w p id s ~fresh:(again id)) c.unsettled;
            (match c.mark with
            | `Compared n when all_written && late -> w.late <- (p, (r, [ Hosted.Compared { turn = n } ])) :: w.late
            | `Compared n when all_written ->
                step ();
                ignore (write w p r [ Hosted.Compared { turn = n } ])
            | `Compared _ | `Stays_dirty -> ());
            List.iter (fun id -> export w p r id step in_export) c.exports
          end;
          List.iter
            (fun (id, (n : N.need)) ->
              match n with
              | Export -> export w p r id step in_export
              | Push h -> push w p id h step
              | Say s ->
                  step ();
                  (* A task need's saying: its owner's own; fresh while it
                     still is. *)
                  say w p id s ~fresh:(fun () -> Handle.equal (State.get w.state id).owner me)
              | Record u ->
                  step ();
                  ignore (write w p id [ u ])
              | Keep_volume | Work_in_sandbox | Session _ | Compare | Make_sandbox | Pull_request -> ())
            task_needs;
          (* Collect as soon as it may (R6): a step of its own, re-reading
             the slot (a real host must make that read: the listing and
             the values again), then the destroy. No rule of the world's
             between [collectable] and the collection (R3). *)
          (* The collection (model 2.3): [Collecting], a compare-and-set
             on the clean mark at the turn read, so that a turn started
             since fails it and one after it is refused; then the re-read
             (a real host's listing and values again), the destroy, and
             [Collected]. A step between any two. A slot already collecting
             (begun by a stopped pass, or another host) is finished from
             its re-read; SH-0's records are written first. *)
          let read () =
            step ();
            let listed = call w p Listing (fun () -> ()) and fetched = call w p Fetch (fun () -> ()) in
            slot_obs ~listed ~fetched ~unswept w r ~status:Not_asked
          in
          let records so = List.filter_map (function N.Record u -> Some u | _ -> None) (U.slot_needs so) in
          let destroy turn =
            step ();
            let v = Id.Map.find r w.volumes in
            let destroyed =
              call w p Collect (fun () ->
                  s1_at_collection w r v;
                  w.volumes <- Id.Map.remove r w.volumes;
                  w.sandbox <- Id.Map.remove r w.sandbox;
                  w.collected <- w.collected + 1)
            in
            (* Only once the destroy is known done. *)
            if destroyed && U.collect_guarded then begin
              step ();
              ignore (write w p r [ Collected { turn } ])
            end
          in
          let so = read () in
          (* What falls between the judgement and the collection (R3). *)
          (if Id.Map.mem r w.volumes && U.collectable so then
             match List.assoc_opt p w.during_collection with
             | Some l ->
                 w.during_collection <- List.remove_assoc p w.during_collection;
                 List.iter act l
             | None -> ());
          let mark_turn = match so.root.task.hosted.slot with Some sl -> sl.turn | None -> 0 in
          let collected =
            match records so with
            | _ :: _ as us ->
                List.iter (fun u -> step (); ignore (write w p r [ u ])) us;
                true
            | [] when Id.Map.mem r w.volumes && U.collectable so ->
                if (not U.collect_guarded) || N.collecting_at so <> None then destroy mark_turn
                else begin
                  step ();
                  if write_ok w p r [ Collecting { turn = mark_turn } ] then begin
                    let so = read () in
                    match records so with
                    | _ :: _ as us -> List.iter (fun u -> step (); ignore (write w p r [ u ])) us
                    | [] -> if Id.Map.mem r w.volumes && U.collectable so then destroy mark_turn
                  end
                end;
                true
            | [] -> false
          in
          if collected then ()
          (* Delete the sandbox when nothing needs it, the volume kept. The
             turn's guard stands for the session's need, which the world
             does not model (a running session wants its sandbox). *)
          else if (not (Id.Set.mem r w.turn)) && Id.Map.find_opt r w.sandbox = Some Live && not (wants N.Compare || wants N.Export || wants N.Make_sandbox) then begin
            step ();
            ignore (call w p Delete (fun () -> w.sandbox <- Id.Map.add r Absent w.sandbox))
          end)
        seen
    with Stopped -> if !in_export then w.stopped_in_export <- w.stopped_in_export + 1

  (* ---------- The world's actions ---------- *)

  let task w i = w.tasks.(i mod Array.length w.tasks)
  let root w i = w.roots.(i mod Array.length w.roots)
  (* A turn's slot, named by a task: a session of that task, in its
     sandbox by today's rule (any task may be a slot's root). *)
  let slot w i = root_of w (task w i)
  let principal w i = i mod Array.length w.principals
  let person_op w op = match Op.apply (ctx w w.person Human) w.state op with Ok (st, _) -> w.state <- st | Error _ -> ()

  let new_commit w =
    let c = w.next in
    w.next <- w.next + 1;
    c

  let rec act w a =
    w.clock <- w.clock +. 60.;
    match a with
    | Turn_start ri ->
        let id = task w ri in
        let t = State.get w.state id in
        let p = Option.get (Array.find_index (Handle.equal t.owner) w.principals) in
        (* A first prompt of the host's own unpinned task (model 1.4):
           occupancy first, its pin where a mark records it; held in two
           volumes, or while a slot of its scope is unswept (said once);
           else its pin to its root by the rule (a). Then the turn, in the
           slot its pin now gives. *)
        let go =
          let views = Id.Map.mapi (fun id _ -> view w id) (State.tasks w.state) in
          (* Its scope needs the listing (its own tasks' volumes): not
             known, a first prompt is held for now (as SH-5 holds). *)
          let listed = t.hosted.pin <> None || call w p Listing (fun () -> ()) in
          if not listed then false
          else
          match U.first_prompt ~unswept:(host_unswept ~listed w w.principals.(p)) ~views (view w id) with
          | `Pinned -> true
          | `Unswept s ->
              if not (Hosted.Told.mem (Start_held N.unswept_kind) t.hosted.told) then say w p id (N.Unswept s) ~fresh:(fun () -> true);
              false
          | `Occupant -> false
          | `Pin r' -> write_ok w p id [ Set_pin (Some r') ]
          | `Go -> write_ok w p id [ Set_pin (Some (slot w ri)) ]
        in
        let r = slot w ri in
        if go && not (Id.Set.mem r w.turn) then begin
          (* The host starts a session: the write-ahead mark first (stale
             while the volume is being collected: no turn, nothing made on
             a volume about to go, model 2.3); then the sandbox, made if
             absent, on its kept volume. *)
          let expected = Option.map (fun (s : Hosted.slot) -> s.turn) (State.get w.state r).hosted.slot in
          if write_ok w p r [ Turn { expected } ] then begin
            if Id.Map.find_opt r w.sandbox <> Some Live then begin
              if not (Id.Map.mem r w.volumes) then w.volumes <- Id.Map.add r { branches = Id.Map.empty; ghost = Id.Map.empty } w.volumes;
              w.sandbox <- Id.Map.add r Live w.sandbox
            end;
            w.turn <- Id.Set.add r w.turn
          end
        end
    | Commit (ri, ti) -> (
        let r = slot w ri and id = task w ti in
        (* A4: only during a turn; any member of the slot. *)
        match Id.Map.find_opt r w.volumes with
        | Some v when Id.Set.mem r w.turn && Id.equal (root_of w id) r ->
            let c = new_commit w in
            let add m = Id.Map.update id (fun l -> Some (c :: Option.value l ~default:[])) m in
            w.volumes <- Id.Map.add r { branches = add v.branches; ghost = add v.ghost } w.volumes
        | _ -> ())
    | Turn_end ri -> w.turn <- Id.Set.remove (slot w ri) w.turn
    | Stray_commit (ri, ti) -> (
        let r = slot w ri and id = task w ti in
        match Id.Map.find_opt r w.volumes with
        | Some v when Id.Set.mem r w.turn ->
            let c = new_commit w in
            let add m = Id.Map.update id (fun l -> Some (c :: Option.value l ~default:[])) m in
            w.volumes <- Id.Map.add r { branches = add v.branches; ghost = add v.ghost } w.volumes
        | _ -> ())
    | Delete_branch (ri, ti) -> (
        let r = slot w ri and id = task w ti in
        match Id.Map.find_opt r w.volumes with
        | Some v -> w.volumes <- Id.Map.add r { branches = Id.Map.remove id v.branches; ghost = Id.Map.remove id v.ghost } w.volumes
        | None -> ())
    | Complete ti ->
        let id = task w ti in
        let t = State.get w.state id in
        if State.is_leaf w.state id then
          ignore
            (match Op.apply (ctx w t.owner (Agent { via_host = false })) w.state (Op.Complete { task = id; force = true; reason = Some "done" }) with
            | Ok (st, _) -> w.state <- st
            | Error _ -> ())
    | Reassign (ti, pi) -> person_op w (Op.Assign { task = task w ti; owner = w.principals.(principal w pi); steal = true })
    | Reopen ti -> person_op w (Op.Reopen { task = task w ti; reason = "again" })
    | Ask_review ti ->
        person_op w (Op.Edit { task = task w ti; patch = { Op.empty_patch with reviewers = Some (Handle.Set.singleton w.person) } })
    | Send_back ti -> person_op w (Op.Review { task = task w ti; approve = false })
    | Approve ti -> person_op w (Op.Review { task = task w ti; approve = true })
    | Cancel ti -> person_op w (Op.Cancel { task = task w ti; reason = "not needed" })
    | Move (ti, pi) -> person_op w (Op.Move { task = task w ti; parent = Option.map (task w) pi })
    | Give_up ti -> person_op w (Op.Give_up { task = task w ti; reason = "not worth it" })
    | Lift ti -> person_op w (Op.Lift (task w ti))
    | Forge_push ti ->
        let id = task w ti in
        let c = new_commit w in
        (* Another's push over the branch (F-3): its head moved off. *)
        Option.iter (fun h -> w.gone <- (id, h) :: w.gone) (forge_head w id);
        w.forge <- Id.Map.add id (c :: Option.value (Id.Map.find_opt id w.forge) ~default:[]) w.forge
    | Forge_delete ti ->
        let id = task w ti in
        Option.iter (fun h -> w.gone <- (id, h) :: w.gone) (forge_head w id);
        w.forge <- Id.Map.remove id w.forge
    | Forge_replace ti ->
        let id = task w ti in
        Option.iter (fun h -> w.gone <- (id, h) :: w.gone) (forge_head w id);
        w.forge <- Id.Map.add id [ new_commit w ] w.forge
    | Merge_and_delete ti ->
        let id = task w ti in
        Option.iter (fun h -> w.gone <- (id, h) :: w.gone) (forge_head w id);
        (match Id.Map.find_opt id w.forge with
        | Some (c :: _ as b) ->
            w.base <- b @ w.base;
            w.merged <- Id.Map.add id (head_of c) w.merged
        | _ -> ());
        w.forge <- Id.Map.remove id w.forge
    | Pass pi -> pass w (principal w pi) ~act:(act w)
    | Stop_after (pi, k) -> w.stop <- (principal w pi, k) :: List.remove_assoc (principal w pi) w.stop
    | Stop_in_export (pi, j) -> w.stop_export <- (principal w pi, j) :: List.remove_assoc (principal w pi) w.stop_export
    | During_pass (pi, k, l) ->
        let l = List.filter (function During_pass _ | During_collection _ | Pass _ -> false | _ -> true) l in
        w.during <- (principal w pi, k, l) :: w.during
    | During_collection (pi, l) ->
        let l = List.filter (function During_pass _ | During_collection _ | Pass _ -> false | _ -> true) l in
        w.during_collection <- (principal w pi, l) :: List.remove_assoc (principal w pi) w.during_collection
    | Fail_next (pi, c, o) -> w.fails <- (principal w pi, c, o) :: w.fails
    | Lose_mirror -> w.mirror <- Id.Map.empty
    | Stall pi -> if not (List.mem (principal w pi) w.stalled) then w.stalled <- principal w pi :: w.stalled
    | Arrive pi ->
        let p = principal w pi in
        let mine, others = List.partition (fun (q, _) -> q = p) w.late in
        w.late <- others;
        List.iter (fun (_, (r, us)) -> List.iter (fun u -> ignore (write w p r [ u ])) us) (List.rev mine)
    | Wipe ->
        (* The hosts stopped for the switch (§6 step 4): what they had in
           flight arrives first, nothing crosses it. *)
        w.stalled <- [];
        Array.iteri (fun p _ -> act w (Arrive p)) w.principals;
        w.state <- Id.Map.fold (fun _ (t : Task.t) st -> State.add st { t with hosted = Hosted.empty }) (State.tasks w.state) w.state

  (* ---------- Building a world ---------- *)

  (* [shape]: for each root, its owner's index and its members' owners'
     (by principal index); [pins]: (task index, root index) pins of a
     member to a root it is not under. *)
  let make ?(order = Turn_before_status) ?(pins = []) shape =
    let person = Handle.of_string_exn "ilias" in
    let principals = [| Handle.of_string_exn "agent-a"; Handle.of_string_exn "agent-b" |] in
    let n = ref 0 in
    let fresh () =
      incr n;
      Id.of_string_exn (Printf.sprintf "t%07d" !n)
    in
    let w =
      {
        state = State.empty; roots = [||]; tasks = [||]; principals; person; volumes = Id.Map.empty; sandbox = Id.Map.empty;
        turn = Id.Set.empty; forge = Id.Map.empty; mirror = Id.Map.empty; base = []; merged = Id.Map.empty; next = 0;
        clock = Timestamp.to_unix_seconds (Timestamp.of_string_exn "2026-11-27T12:00:00Z"); stop = []; stop_export = []; during = []; during_collection = []; fails = []; stalled = []; late = [];
        order; collected = 0; stopped_in_export = 0; two_owner_comparisons = 0; held = Id.Set.empty; pushes = []; gone = []; rule = None;
      }
    in
    let roots = ref [] and tasks = ref [] in
    let create ?parent owner =
      let id = fresh () in
      (match
         Op.apply (ctx w person Human) w.state
           (Op.Create { id; task = Op.create ~title:"t" ~description:"d" ~owner:principals.(owner) ?parent () })
       with
      | Ok (st, _) -> w.state <- st
      | Error e -> failwith (Format.asprintf "%a" Op.pp_error e));
      (match Op.apply (ctx w principals.(owner) (Agent { via_host = false })) w.state (Op.Start id) with
      | Ok (st, _) -> w.state <- st
      | Error _ -> ());
      id
    in
    List.iter
      (fun (owner, member_owners) ->
        let r = create owner in
        roots := r :: !roots;
        if member_owners = [] then tasks := r :: !tasks;
        List.iter (fun o -> tasks := create ~parent:r o :: !tasks) member_owners)
      shape;
    (* The roots with members last, so that a fixed run's indices keep
       their tasks: completed, moved or cancelled once their members
       allow it, as a person may. *)
    let tasks = List.rev !tasks @ List.filter (fun r -> not (List.mem r !tasks)) (List.rev !roots) in
    let w = { w with roots = Array.of_list (List.rev !roots); tasks = Array.of_list tasks } in
    List.iter
      (fun (ti, ri) ->
        let id = task w ti and r = root w ri in
        let t = State.get w.state id in
        ignore (write w (Array.find_index (Handle.equal t.owner) principals |> Option.get) id [ Set_pin (Some r) ]))
      pins;
    w

  let run w actions = List.iter (act w) actions

  (* The switch (C1): every value and mark emptied, the world kept. *)
  let wipe w =
    w.stalled <- [];
    Array.iteri (fun p _ -> act w (Arrive p)) w.principals;
    w.state <- Id.Map.fold (fun _ (t : Task.t) st -> State.add st { t with hosted = Hosted.empty }) (State.tasks w.state) w.state

  let work w i = (State.get w.state (task w i)).hosted.work
  let mark w i = (State.get w.state (root w i)).hosted.slot

  (* ---------- P1 after a fair suffix (R10) ---------- *)

  (* The turns end, then passes of every host, no faults (R10). *)
  (* An independent copy: every field holds immutable data (the arrays are
     never written after [make]). *)
  let copy w = { w with state = w.state }

  let fair_suffix w ~rounds =
    w.turn <- Id.Set.empty;
    w.stop <- [];
    w.stop_export <- [];
    w.during_collection <- [];
    w.during <- [];
    w.fails <- [];
    (* Late answers arrive, at the worst time: before anything else. *)
    w.stalled <- [];
    Array.iteri (fun p _ -> act w (Arrive p)) w.principals;
    for _ = 1 to rounds do
      Array.iteri (fun p _ -> act w (Pass p)) w.principals
    done

  (* The end condition per case (R10, P-5); [Error] names the task. *)
  let p1 w =
    Array.iter
      (fun id ->
        let v = view w id in
        if N.has_export_work v then
          (* A volume where the task is held (pinned elsewhere, or recorded
             on two marks without a pin: 1.4's fail-safe) and said so: its
             commits there wait on a person, kept (S1), not lost. Outside
             what P1 asks; the switch's precondition counts these. *)
          let held_said r =
            let recorded = Id.Map.fold (fun rid (x : Task.t) n -> match x.hosted.slot with Some { occupants = Some { tasks; _ }; _ } when Id.Set.mem id tasks -> ignore rid; n + 1 | _ -> n) (State.tasks w.state) 0 in
            (match v.task.hosted.pin with Some p -> not (Id.equal p r) | None -> recorded >= 2)
            &&
            (* Said at that volume's tip: an older say does not excuse it. *)
            let tip = match Id.Map.find_opt r w.volumes with Some vol -> (match Id.Map.find_opt id vol.branches with Some (c :: _) -> Some (head_of c) | _ -> None) | None -> None in
            Hosted.Told.mem (Unsettled_member tip) v.task.hosted.told
          in
          if Id.Map.exists (fun r _ -> held_said r) w.volumes then w.held <- Id.Set.add id w.held;
          let ghost = Id.Map.fold (fun r vol acc -> if held_said r then acc else match Id.Map.find_opt id vol.ghost with Some g -> g @ acc | None -> acc) w.volumes [] in
          let forge = Option.value (Id.Map.find_opt id w.forge) ~default:[] in
          let ok =
            match v.task.hosted.work with
            (* No work: its commits, if any, all in the base or at the
               forge (a merge by hand), outside a held volume. *)
            | Nothing_to_push _ -> List.for_all (fun c -> List.mem c w.base || List.mem c forge) ghost
            | At_forge { head; _ } -> (
                (forge_head w id = Some head && List.for_all (fun c -> List.mem c forge || List.mem c w.base) ghost)
                || (* the forge moved, deleted or merged by a person: said once *)
                match forge_head w id with
                | Some h when h <> head -> Hosted.Told.mem (Forge_outcome h) v.task.hosted.told
                | None -> Hosted.Told.mem (Forge_outcome head) v.task.hosted.told
                | Some _ -> false)
            (* A person's give-up; no refusal for good is generated (S2). *)
            | Refused { refusal = Given_up _; _ } -> true
            | Refused { refusal = Ours _ | Repositorys _; _ } -> false
            (* No evidence: its slot has neither a volume nor a sandbox (C2);
               with one, U-2 and K-3 should have settled it. *)
            (* Held, and said, in a volume: waiting on a person (1.4). *)
            | Unknown when Id.Map.exists (fun r _ -> held_said r) w.volumes -> true
            | Unknown ->
                let r = root_of w id in
                (not (Id.Map.mem r w.volumes)) && (match Id.Map.find_opt r w.sandbox with None | Some Absent -> true | Some _ -> false)
            | Waiting _ -> false
          in
          (* U6 (a reassigned member's work kept in its old owner's
             sandbox until a reset) is not reached here: the world's
             sandbox is its root's, run by any host of the slot, so the
             new owner's host compares it. A P1 failure on a reassigned
             member would be U6's to name. *)
          (* A task in review is recorded for its round, else its review
             is held for ever (S3); unless the forge lost or moved its
             head by a person's act and F-3 or F-4 said it: then the work
             is nowhere the host can reach (no volume has it, or another
             head is at the forge), and the review waits on a person
             (model 1.4's F-4). *)
          let outcome_said =
            match (v.task.hosted.work, forge_head w id) with
            | At_forge { head; _ }, None -> Hosted.Told.mem (Forge_outcome head) v.task.hosted.told
            | At_forge { head; _ }, Some h when h <> head -> Hosted.Told.mem (Forge_outcome h) v.task.hosted.told
            | _ -> false
          in
          let ok =
            ok
            &&
            match (v.effective_status, v.task.hosted.work) with
            | Eff.In_review, At_forge { round = Some r; _ } -> (r :> int) = v.task.round || outcome_said
            | Eff.In_review, At_forge { round = None; _ } -> outcome_said
            | _ -> true
          in
          if not ok then
            raise
              (Broken
                 (Printf.sprintf "P1: %s (%s) did not settle: %s" (Id.to_string id)
                    (Handle.to_string v.task.owner)
                    (Hosted.to_flat v.task.hosted).f_work)))
      w.tasks
end
