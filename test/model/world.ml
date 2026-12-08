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

   Each host reads the listing as a0eb41a's hosts do: its own sandbox and
   volume (by their maker's label), another principal's not known. The
   model's hand-off (2.3's owner change, U6: once a first owner's sandbox
   is gone, another member's host makes its own on the kept volume and
   compares it) is NOT modelled yet: a gap of the world, not a rule of the
   model, and a condition of 3.1 (coalesce-61 on note 97c4e3b1). The runs
   it would settle are excused by a class of their own ([handoff]),
   counted and printed under a ceiling, and C1's Handoff class. The gap is
   expected to go to zero with the hand-off (v2ee7njf's open point 10),
   and its ceilings with it. Its "unsaid" shapes (nothing said: the
   maker's host no longer looking) are counted apart, under a ceiling of
   their own, much lower: those are where a task waits and nobody was
   told.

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
  val first_prompt : views:V.Task_view.t Id.Map.t -> V.Task_view.t -> [ `Pinned | `Go | `Pin of Id.t ]

  (** The collection through [Collecting] and [Collected] (model 2.3); a
      variant goes without them. *)
  val collect_guarded : bool

  (** A variant's: the mark dropped at [Collected] (as before T1), so the
      next turn on that root starts again at 1. *)
  val turn_restarts : bool

  (** SH-1's release (7a): whether a host's sandbox may go after its
      comparison. *)
  val releasable : me:Handle.t -> N.slot_observed -> N.comparison -> bool

  (** Whether the sweep (SH-2) may make the slot's sandbox again, given
      what its last read left unsettled (Host_needs.sweep_again). *)
  val sweep_again : N.slot_observed -> N.last_read option -> bool

  (** Whether a sandbox that is down is started again to be read
      (Host_needs.wakes). *)
  val wakes : N.slot_observed -> rows:N.need list -> compared:bool -> N.verdict option -> bool

  (** A variant's: a person's reset written the first way (a clean mark
      with no occupants before the destroy), not [Resetting]. *)
  val reset_marks_clean : bool

  (** How a host reads another principal's sandbox or volume in its
      listing (a0eb41a): not known (right), or absent (a variant's: its
      own label's listing only). *)
  val others_absent : bool
end

module Real : Under_test = struct
  let needs = N.needs
  let slot_needs = N.slot_needs
  let comparison = N.comparison
  let collectable = N.collectable
  let first_prompt = N.first_prompt
  let collect_guarded = true
  let turn_restarts = false
  let releasable ~me:_ so c = N.releasable so c
  let sweep_again = N.sweep_again
  let wakes = N.wakes
  let reset_marks_clean = false
  let others_absent = false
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
  | Ask of int  (** a task's index, naming the slot: a question there waits on a person, until its next turn *)
  | Complete of int
  | Stray_commit of int * int
      (** F4: during a turn in the slot a task's index names, a commit on
          another task's branch, member or not (fixed runs only) *)
  | Checkout of int * int
      (** during a turn in the slot a task's index names, a task's branch
          checked out as the forge has it, where the volume has none of
          it, no commit of its own: a copy outside its pin (kx0m7ttm, S1) *)
  (* A person's *)
  | Delete_branch of int * int
      (** a person deletes a task's branch in the volume of the slot a
          task's index names, its commits with it (as a reset, F5: S1's
          stated exception; fixed runs only) *)
  | Delete_some of int
      (** a person deletes an existing branch, the [k]-th (modulo) of every
          volume's, a member's own included, as [Delete_branch] does *)
  | Delete_stray
      (** a person deletes a stray's branch (kx0m7ttm, S2), the first one
          of the first volume holding one, as [Delete_branch] does; none,
          nothing *)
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
  | Forge_away of int * int
      (** F2, the repository away for a while: the principal's next [k]
          fetches and pushes not known, not done (2a75eef's rule exercised:
          comparisons with the forge branch not known, exports into the
          mirror, waiting) *)
  | Lose_mirror
  | Stall of int
      (** F2, an answer late: the principal's next comparison sends its
          mark's writes (Occupants, Compared) but they arrive only at its
          [Arrive], whatever happened meanwhile *)
  | Arrive of int
  (* A person's reset (5b), as its task's owner's host *)
  | Reset of int  (** the whole command on the slot a task's index names *)
  | Reset_stopped of int  (** stopped after its [Resetting], before the destroy *)
  | Reset_refused of int  (** a reset refused that finds the mark resetting: given up (A1) *)

let call_s = function
  | Value -> "Value" | Mirror -> "Mirror" | Push -> "Push" | Status -> "Status" | Create -> "Create" | Delete -> "Delete"
  | Collect -> "Collect" | Listing -> "Listing" | Fetch -> "Fetch"
let outcome_s = function Refused -> "Refused" | Not_known_not_done -> "Not_known_not_done" | Not_known_done -> "Not_known_done"

let rec show_action = function
  | Turn_start t -> Printf.sprintf "Turn_start %d" t
  | Commit (r, t) -> Printf.sprintf "Commit (%d, %d)" r t
  | Turn_end r -> Printf.sprintf "Turn_end %d" r
  | Ask t -> Printf.sprintf "Ask %d" t
  | Complete t -> Printf.sprintf "Complete %d" t
  | Stray_commit (r, t) -> Printf.sprintf "Stray_commit (%d, %d)" r t
  | Checkout (r, t) -> Printf.sprintf "Checkout (%d, %d)" r t
  | Delete_branch (r, t) -> Printf.sprintf "Delete_branch (%d, %d)" r t
  | Delete_stray -> "Delete_stray"
  | Delete_some k -> Printf.sprintf "Delete_some %d" k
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
  | Forge_away (p, k) -> Printf.sprintf "Forge_away (%d, %d)" p k
  | Lose_mirror -> "Lose_mirror"
  | Stall p -> Printf.sprintf "Stall %d" p
  | Arrive p -> Printf.sprintf "Arrive %d" p
  | Reset t -> Printf.sprintf "Reset %d" t
  | Reset_stopped t -> Printf.sprintf "Reset_stopped %d" t
  | Reset_refused t -> Printf.sprintf "Reset_refused %d" t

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
    mutable strays : Id.Set.t;  (** at P1: the tasks it excused, a stray of theirs said on its volume's root (S2) *)
    mutable strays_said : int;  (** [Stray] marks written (S2) *)
    mutable strays_taken_back : int;  (** [Stray] marks taken back *)
    mutable copies_collected : int;  (** volumes destroyed holding a copy (S1) *)
    mutable unpinned_commits : (Id.t * Id.t) list;
        (** (task, root): a commit of a task with no pin, in that root's
            volume (its root by the rule then): the one way to a stray with
            no stray drawn, that root not its pin later (kx0m7ttm, S2) *)
    mutable handoff_unsaid : Id.Set.t;  (** of [handoff], those nothing said (the maker's host no longer looking) *)
    mutable handoff : Id.Set.t;
        (** at P1: the tasks excused by the world's gap, the hand-off not
            modelled yet (a member's work in a slot another principal's
            host made, said there): a gap of the world, not a rule of the
            model (2.3's owner change, U6; a condition of 3.1) *)
    mutable pushes : (Id.t * Hosted.head) list;  (** every push done, newest first (C1's "nothing exported again") *)
    mutable gone : (Id.t * Hosted.head) list;  (** heads a person took off the forge: deleted, replaced, merged and deleted *)
    mutable rule : (State.t * Id.t Id.Map.t) option;  (** today's rule over one state, each task's root *)
    mutable made_by : int Id.Map.t;  (** a root's sandbox: the principal whose host made it (its label) *)
    mutable vol_made_by : int Id.Map.t;  (** a root's volume: its first maker (abscind labels a volume once) *)
    mutable resetting : (Id.t * Hosted.slot) list;  (** marks a reset said itself on, as they were (R-1) *)
    mutable last : ((int * Id.t) * N.verdict) list;  (** a host's last verdict on a root (7a; W1) *)
    mutable rows_compared : ((int * Id.t) * (int * (Id.t * Hosted.work) list)) list;
        (** the mark's turn and the values of its tasks that wanted one, at a
            host's last comparison of a root (the shadow's row_compared) *)
    mutable asking : Id.Set.t;  (** the slots where a question waits on a person: suspended, not deleted *)
    mutable resumed : int Id.Map.t;  (** the resumes of a suspended sandbox by the hosts, by root *)
    mutable remakes : int;  (** the sweep's remakes of a slot read before *)
    mutable forces_unread : int;
        (** members' forges read with no reader for them at that moment
            (B2b-2c: each force sits in the rule that reads it), every
            pass's; a pass with any must have a reader at its start or end *)
    mutable forge_unknown : int;
        (** comparisons judged with the fetch failed, a member with export
            work among them: the forge branch not known (2a75eef) *)
    mutable pins_stale : int;
        (** pin writes refused stale: another writer pinned the task first
            (80f2dfbq, B5a's compare-and-set; coalesce-e8 on 1eb60fe) *)
    mutable pins_stale_elsewhere : int;
        (** of them, to another root than the pin written: what an
            overwrite would have moved *)
    mutable turn_slot : Id.t Id.Map.t;
        (** the slot each task's turns run in: one, for good (no operation
            moves a pin once set) *)
    mutable ever_volume : Id.Set.t;  (** the roots that had a volume in the run *)
    mutable p5 : (string * int) list;  (** P5's count: the slots it judged, and those it left out, by why *)
    mutable r3 : (string * int) list;  (** R-3's count, as P5's *)
    mutable r4 : int;  (** R-4's: judged with a sandbox suspended *)
    (* Counts *)
    mutable resets : int;
    mutable resets_stopped : int;
    mutable resets_refused : int;
    mutable others_listed : int;  (** a slot read as not known for another principal's *)
    mutable released_dirty : int;  (** a sandbox let go while its slot was dirty (7a's release) *)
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
          let idx = Array.map (fun p -> Coalesce_api.Workstreams.index ~me:p views) w.principals in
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

  (* A [Collected] says the volume was destroyed: written while it still
     exists (another principal's, read as absent), it is a failure (the
     review of 5b3961c, R1). *)
  (* A head of a task's found nowhere, by the world's truth (L1): in no
     volume's branch of it, not in the mirror, not at the forge nor merged
     there, not in the base. *)
  let nowhere w id h =
    let has l = List.exists (fun c -> head_of c = h) l in
    (not (Id.Map.exists (fun _ v -> has (Option.value (Id.Map.find_opt id v.branches) ~default:[])) w.volumes))
    && (not (has (Option.value (Id.Map.find_opt id w.mirror) ~default:[])))
    && (not (has (Option.value (Id.Map.find_opt id w.forge) ~default:[])))
    && Id.Map.find_opt id w.merged <> Some h
    && not (has w.base)

  let collected_check w task updates =
    if List.exists (function Hosted.Collected _ -> true | _ -> false) updates && Id.Map.mem task w.volumes then
      raise (Broken (Printf.sprintf "Collected written on %s while its volume exists" (Id.to_string task)));
    (* L1: work exported at a head that is now nowhere is lost, and said
       so (Refused Lost); never recorded as nothing to push. *)
    List.iter
      (function
        | Hosted.Set_work { expected = Waiting { head; _ }; next = Nothing_to_push _ } when nowhere w task head ->
            raise (Broken (Printf.sprintf "P1: %s's lost work (waiting at a head found nowhere) recorded as nothing to push" (Id.to_string task)))
        | _ -> ())
      updates

  (* A write of the host's value, through O14, as host [p]. *)
  let write w p task updates =
    call w p Value (fun () ->
        let pin_before = (State.get w.state task).hosted.pin in
        match Op.apply (ctx w w.principals.(p) (Agent { via_host = true })) w.state (Op.Host { task; updates }) with
        | Ok (st, _) ->
            (* A pin, once set, never moves (80f2dfbq, B5a; coalesce-e8 on
               1eb60fe): no operation moves one, and its two writers in a
               host pin by a compare-and-set from none. Before it, the
               second writer overwrote the first: the turn's slot and the
               work's could part (P3's hold). *)
            (match (pin_before, (State.get st task).hosted.pin) with
            | Some a, Some b when not (Id.equal a b) ->
                raise (Broken (Printf.sprintf "the pin of %s moved from %s to %s" (Id.to_string task) (Id.to_string a) (Id.to_string b)))
            | _ -> ());
            w.state <- st;
            w.strays_taken_back <- w.strays_taken_back + List.length (List.filter (function Hosted.Remove_told (Stray _) -> true | _ -> false) updates);
            collected_check w task updates;
            if U.turn_restarts && List.exists (function Hosted.Collected _ -> true | _ -> false) updates then
              w.state <- State.add w.state { (State.get w.state task) with hosted = Hosted.with_slot None (State.get w.state task).hosted }
        | Error (Op.Hosted_stale _) when List.exists (function Hosted.Set_pin _ -> true | _ -> false) updates ->
            w.pins_stale <- w.pins_stale + 1;
            let held = (State.get w.state task).hosted.pin in
            if List.exists (function Hosted.Set_pin { next; _ } -> next <> held | _ -> false) updates then
              w.pins_stale_elsewhere <- w.pins_stale_elsewhere + 1
        | Error _ -> ())


  (* A saying's mark: a refusal of its right fails the run (Q1 of the
     review of 34d2864), so that a say no one may write cannot hide;
     unless the state moved under the pass (a reassign): then
     [fresh ()], the same host's fresh read, would not make it, and the
     refusal is the stale read's (the review of d2a48e1, D1). *)
  let say w p task (s : N.saying) ~fresh =
    (* SH-3's "lost" says the volume went outside the host: said while it
       exists (another principal's, read as absent), it is a failure (the
       review of 5b3961c, R1). *)
    (match s with
    | Lost _ when Id.Map.mem task w.volumes -> raise (Broken (Printf.sprintf "Lost said of %s while its volume exists" (Id.to_string task)))
    (* Nor of a slot that never had one (a Turn written, its sandbox's
       create then failing: 7b2a, coalesce-e8's finding on dd29b9c). *)
    | Lost _ when not (Id.Set.mem task w.ever_volume) -> raise (Broken (Printf.sprintf "Lost said of %s, whose volume was never made" (Id.to_string task)))
    | _ -> ());

    ignore
      (call w p Value (fun () ->
           match Op.apply (ctx w w.principals.(p) (Agent { via_host = true })) w.state (Op.Host { task; updates = [ Add_told (N.told_key s) ] }) with
           | Ok (st, _) ->
               (match s with Stray _ -> w.strays_said <- w.strays_said + 1 | _ -> ());
               w.state <- st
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
              collected_check w task updates;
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

  (* S1's copy (kx0m7ttm), as the host's mirror reads it: the tip in the
     history of the ref [N.copy_ref] names, the pending ref (the world's
     mirror map) or the forge's branch (which the mirror fetches, pruned
     with it), at whatever head; that ref gone, no copy. *)
  let copy_in ?(fetched = true) w r task b =
    let at m = match Id.Map.find_opt task m with Some l -> l | None -> [] in
    match (b, N.copy_ref ~root:r (view w task)) with
    | c :: _, Some Pending -> List.mem c (at w.mirror)
    (* The branch only after a fetch that answered, as the host. *)
    | c :: _, Some Pushed -> fetched && List.mem c (at w.forge)
    | _ -> false

  let tip_of ?fetched w r v task : N.tip =
    let b = Option.value (Id.Map.find_opt task v.branches) ~default:[] in
    {
      head = (match b with c :: _ -> Some (head_of c) | [] -> None);
      ahead = List.length (List.filter (fun c -> not (List.mem c w.base)) b);
      copy = copy_in ?fetched w r task b;
    }

  let forge_head w task = match Id.Map.find_opt task w.forge with Some (c :: _) -> Some (head_of c) | _ -> None

  (* Where the head of a task's work is, at a tip or under it (the host's
     Shadow.member_forge); what was merged is in the base. The mirror's ref
     read for a waiting one only. *)
  let in_base w h = List.exists (fun c -> head_of c = h) w.base

  let copies w (v : Coalesce_api.V1.Task_view.t) =
    let has m head = List.exists (fun c -> head_of c = head) (Option.value (Id.Map.find_opt v.task.id m) ~default:[]) in
    let forge head : N.at_forge = if in_base w head then Merged else if has w.forge head then In_branch else Not_there in
    match v.task.hosted.work with
    | Waiting { head; _ } -> Some { N.mirror = has w.mirror head; forge = forge head }
    | At_forge { head; _ } -> Some { N.mirror = false; forge = forge head }
    | Unknown | Nothing_to_push _ | Refused _ -> None

  (* The base as it is now, also where a fetch failed, and a merge always
     told ([Merge_not_known] never happens here): the host knows less, so it
     does the same later or not at all. Only its own tests cover those. *)
  let is_merged w v = match copies w v with Some { forge = Merged; _ } -> true | _ -> false

  (* A reader of the members' forges (B2b-2c): a task waiting or at the
     forge (its rows), or a volume holding a member (its comparison reads
     those with export work; SH-5 every member's, since while collecting
     its "not known" waits where SH-4's "unsettled" gives up). Each force
     is checked against it as it is made: a volume can be made and
     collected within one pass (3czxy4ty). One without a reader then
     passes if there is one at the pass's start or at its end, so that
     what the pass itself changes (a record, a collection) is not read as
     a force without reader. *)
  let forge_reader w =
    Id.Map.exists
      (fun id (t : Task.t) ->
        match t.hosted.work with
        | Waiting _ -> true
        (* B4a: a task at the forge whose watch ended reads nothing. *)
        | At_forge _ ->
            not (N.watch_ended (view w id) ~merged:(is_merged w (view w id)))
        | _ -> false)
      (State.tasks w.state)
    || Id.Map.exists
         (fun r (vol : volume) -> (not (Id.Map.is_empty (members w r))) || not (Id.Map.is_empty vol.branches))
         w.volumes

  (* A member's forge forced. *)
  let force w = if not (forge_reader w) then w.forces_unread <- w.forces_unread + 1

  (* [listed]: the control plane's listing answered; [fetched]: the
     mirror's fetch did (R5): else those inputs are not known. *)
  (* [me]: the host whose listing this is (a0eb41a). Its own sandbox and
     volume (by their maker's label) as they are; another principal's not
     known; none at all absent only when the slot is wholly its own (a
     host may run elsewhere, on a control plane not seen here). Without
     [me], the facts. *)
  let slot_obs ?(listed = true) ?(fetched = true) ?root ?me ~markless w r ~status : N.slot_observed =
    let views = Id.Map.mapi (fun id _ -> view w id) (State.tasks w.state) in
    let fact : N.Sandbox_obs.t =
      match Id.Map.find_opt r w.sandbox with
      | Some Live -> Live { problems = [] }
      | Some Suspended -> Suspended { problems = [] }
      | Some Ended -> Ended { problems = [] }
      | Some Absent | None -> Absent { volume = Id.Map.mem r w.volumes }
    in
    let sandbox : N.Sandbox_obs.t N.seen =
      match me with
      | None -> Seen fact
      | Some p -> (
          let made m = match Id.Map.find_opt r m with Some q -> q = p | None -> true in
          let own id = match State.find w.state id with Some (t : Task.t) -> Handle.equal t.owner w.principals.(p) | None -> false in
          let others_may_run () =
            (not (own r))
            || Id.Map.exists (fun id _ -> not (own id)) (members w r)
            || match (State.get w.state r).hosted.slot with Some { occupants = Some { tasks; _ }; _ } -> Id.Set.exists (fun i -> not (own i)) tasks | _ -> false
          in
          let not_known why =
            w.others_listed <- w.others_listed + 1;
            N.Not_known why
          in
          let vol = Id.Map.mem r w.volumes in
          match Id.Map.find_opt r w.sandbox with
          | Some (Live | Suspended | Ended) when made w.made_by -> Seen fact
          | Some (Live | Suspended | Ended) ->
              if U.others_absent then Seen (Absent { volume = vol && made w.vol_made_by }) else not_known "another principal's sandbox"
          | Some Absent | None ->
              if vol && made w.vol_made_by then Seen (Absent { volume = true })
              (* Another principal's kept volume, no sandbox on it (the
                 hand-off, between B1 and B2): seen, so that this host may
                 make its own sandbox there (U-2) and compare it; never
                 collected by it (the collection goes by the volume's
                 maker). *)
              else if vol then (if U.others_absent then Seen (Absent { volume = false }) else Seen (Absent { volume = true }))
              (* Only with a mark: what that rule guards (SH-0b, SH-3, the
                 sweep) all needs one, and with none a slot not known
                 would read as markless for ever (found by these runs). *)
              else if (not U.others_absent) && others_may_run () && (State.get w.state r).hosted.slot <> None then
                not_known "another principal's host may run it"
              else Seen (Absent { volume = false }))
    in
    (* The members by the rule, and the occupants: Host_needs adds them. *)
    N.slot_of ~markless
      ~root:(match root with Some v -> v | None -> view w r)
      ~by_rule:(Id.Map.mapi (fun id _ -> view w id) (members w r))
      ~views
      ~sandbox:(if listed then sandbox else Not_known "listing failed")
      ~status
      ~forge:(fun id ->
        force w;
        {
          N.branch = (if fetched then Seen (forge_head w id) else Not_known "fetch failed");
          merged = Id.Map.find_opt id w.merged;
          copies =
            (match Option.bind (Id.Map.find_opt id views) (copies w) with
            | None -> Not_asked
            | Some c -> if fetched then Seen c else Not_known "fetch failed");
        })
      ()

  (* A host's scope (model 1.4): its tasks' roots by the rule (a pin
     included), the roots whose mark records one of its tasks as an
     occupant (R1: found through the mark), and its own tasks with a volume
     or a sandbox (the listing: a volume no rule gives any more, its task
     moved, is still compared). *)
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

  (* Its markless slots: what is markless does not depend on the guard,
     so read without it. *)
  let host_markless ?(listed = true) ?(fetched = true) w me =
    let p = Array.find_index (Handle.equal me) w.principals in
    N.markless (List.map (fun r -> slot_obs ~listed ~fetched ?me:p ~markless:N.no_markless w r ~status:Not_asked) (host_roots ~listed w me))

  let status ?fetched ?me w r : N.status N.seen =
    let others = match (me, Id.Map.find_opt r w.made_by) with Some p, Some q -> p <> q | _ -> false in
    match (Id.Map.find_opt r w.sandbox, Id.Map.find_opt r w.volumes) with
    (* Only a sandbox of its own is read (Q1 of commit 4). *)
    | Some Live, Some _ when others -> Not_known "another principal's sandbox"
    (* Every branch in the volume, a member's or not. *)
    | Some Live, Some v -> Seen { tips = Id.Map.mapi (fun id _ -> tip_of ?fetched w r v id) v.branches; turn_running = Id.Set.mem r w.turn }
    | _ -> Not_known "no running sandbox"

  let obs ?(listed = true) ?(fetched = true) ~slot w id : N.observed =
    (* As the host's Shadow.observed (B2b-2c): the forge read only for a
       task whose rows read it, waiting or at the forge (a force). *)
    let task = view w id in
    let pr : N.Pr_obs.t N.seen = Seen (match Id.Map.find_opt id w.merged with Some h -> Merged { url = ""; head = Some h } | None -> None_open) in
    (* B4a: an ended watch (merged, or F-4 said) reads no forge. *)
    let reads = match task.task.hosted.work with Waiting _ -> true | At_forge _ -> not (N.watch_ended task ~merged:(is_merged w task)) | Unknown | Nothing_to_push _ | Refused _ -> false in
    if reads then force w;
    let fetched_or v = if not reads then N.Not_asked else if fetched then N.Seen v else N.Not_known "fetch failed" in
    {
      task;
      slot;
      forge_branch = fetched_or (forge_head w id);
      copies_at =
        (match copies w task with
        | Some ({ forge = Merged; _ } as c) when not reads -> N.Seen c
        | None -> Not_asked
        | Some c -> fetched_or c);
      pr;
      forge = `Answering;
      has_forge = false;
      now = now w;
      notice_after = N.push_notice_after;
    }

  (* ---------- A pass of host [p], as steps (R1, R3, R6) ---------- *)

  exception Stopped

  (* X5: push [h], at the pending ref or under it, then record (model
     4.3). The ref goes only when it is at [h]. *)
  let push w p id h step =
    let kept = Option.value (Id.Map.find_opt id w.mirror) ~default:[] in
    let rec from = function c :: _ as l when head_of c = h -> l | _ :: l -> from l | [] -> [] in
    match from kept with
    | _ :: _ as branch ->
        step ();
        if call w p Push (fun () ->
               w.forge <- Id.Map.add id branch w.forge;
               w.pushes <- (id, h) :: w.pushes) then begin
          if branch = kept then w.mirror <- Id.Map.remove id w.mirror;
          let t = State.get w.state id in
          let round = match t.hosted.work with Waiting { round; _ } -> round | _ -> None in
          step ();
          ignore (write w p id [ Set_work { expected = t.hosted.work; next = At_forge { head = h; round } } ])
        end
    | [] -> ()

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
  (* The strays of volume [r] as its host classifies them (S2), on the
     volume as it truly is, whatever its sandbox: every branch read, with
     the fetch answered. *)
  let strays_in w r =
    match Id.Map.find_opt r w.volumes with
    | None -> Id.Set.empty
    | Some v ->
        let st : N.status = { tips = Id.Map.mapi (fun id _ -> tip_of w r v id) v.branches; turn_running = false } in
        Id.Set.inter (slot_obs ~markless:N.no_markless w r ~status:(Seen st)).strays (N.occupants_of st)

  (* A stray of [id] in [r], said on [r]'s root (its mark, or the one
     past the cap): its commits there wait on a person (S2). *)
  let stray_said_in w id r =
    Id.Set.mem id (strays_in w r)
    &&
    let told = (State.get w.state r).hosted.told in
    Hosted.Told.mem (Stray id) told || Hosted.Told.mem Strays_more told

  (* A host's suspend or delete of [r]'s sandbox, its volume kept: only of
     one that is there when the call comes (wfphqex5). A reset may have
     destroyed it since the host decided; the control plane then has none to
     suspend, and the host plans again in its next pass. "There" is by root,
     not by which sandbox it was: control names a sandbox by its key, so the
     call reaches one made again under that key too. *)
  let put_away w p r state =
    ignore
      (call w p Delete (fun () ->
           match Id.Map.find_opt r w.sandbox with
           | Some (Live | Suspended | Ended) -> w.sandbox <- Id.Map.add r state w.sandbox
           | Some Absent | None -> ()))

  let pass w p ~act =
    let me = w.principals.(p) in
    let unread0 = w.forces_unread in
    let reader0 = forge_reader w in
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
      (* Its markless slots (the guard), read once. *)
      let markless = host_markless ~listed ~fetched w me in
      let seen =
        List.map
          (fun r ->
            let so = slot_obs ~listed ~fetched ~me:p ~markless w r ~status:Not_asked in
            (r, so, Id.Map.mapi (fun id _ -> obs ~listed ~fetched ~slot:so w id) so.members))
          roots
      in
      List.iter
        (fun (r, (so : N.slot_observed), task_obs) ->
          let mine = Id.Map.filter (fun _ (o : N.observed) -> Handle.equal o.task.task.owner me) task_obs in
          let task_needs = Id.Map.fold (fun id o acc -> acc @ List.map (fun n -> (id, n)) (U.needs o)) mine [] in
          let slot_n = U.slot_needs so in
          let wants n = List.exists (fun (_, x) -> x = n) task_needs || List.mem n slot_n in
          (* The mark's turn now, which a verdict of this host's on it is
             kept at (7a). *)
          let turn_now () = match (State.get w.state r).hosted.slot with Some sl -> sl.turn | None -> 0 in
          let verdict () = match List.assoc_opt (p, r) w.last with Some v when v.at = turn_now () -> Some v.releasable | _ -> None in
          let seen = match List.assoc_opt (p, r) w.last with Some v -> v.seen | None -> None in
          let own_sandbox () = match Id.Map.find_opt r w.made_by with Some q -> q = p | None -> true in
          (* The values its tasks want a comparison with (the shadow's
             row_key). *)
          let row_key =
            ( (match so.root.task.hosted.slot with Some sl -> sl.turn | None -> 0),
              List.filter_map (fun (id, n) -> if n = N.Compare then Some (id, (Id.Map.find id mine).task.task.hosted.work) else None) task_needs )
          in
          let suspended () = Id.Map.find_opt r w.sandbox = Some Suspended in
          (* A suspended sandbox (qvrt4rt7): started again for its host's own
             sake only by the rule, whatever is wanted of one not there. *)
          if
            suspended () && own_sandbox ()
            && U.wakes so ~rows:(List.map snd task_needs) ~compared:(List.assoc_opt (p, r) w.rows_compared = Some row_key) (List.assoc_opt (p, r) w.last)
          then begin
            step ();
            ignore
              (call w p Create (fun () ->
                   (* Still there to start, as [put_away]'s. *)
                   if suspended () then begin
                     w.sandbox <- Id.Map.add r Live w.sandbox;
                     w.resumed <- Id.Map.update r (fun n -> Some (1 + Option.value n ~default:0)) w.resumed
                   end))
          end;
          (* SH-2: the sweep leaves alone a slot its last verdict says so of. *)
          (* Read only when a make is wanted (B2b-2c: sweep_again reads the
             members' forges, as the host's sweep after its volume check). *)
          let swept_off () = not (U.sweep_again so seen) in
          if wants N.Make_sandbox && Id.Map.find_opt r w.sandbox <> Some Live && (not (suspended ())) && not (swept_off ()) then begin
            (* R-2 (W1): the sweep makes a slot it read before again only
               when something it was read from changed, by the real rule
               (a remake for nothing costs a sandbox); its remakes
               counted. A task's work asking for a sandbox is not it. *)
            let sweep_only = List.mem N.Make_sandbox slot_n && not (List.exists (fun (_, x) -> x = N.Make_sandbox) task_needs) in
            if sweep_only && seen <> None then begin
              if not (N.sweep_again so seen) then
                raise (Broken (Printf.sprintf "R-2: %s's sandbox made again by the sweep with nothing changed since its last read" (Id.to_string r)));
              w.remakes <- w.remakes + 1
            end;
            step ();
            ignore
              (call w p Create (fun () ->
                   if not (Id.Map.mem r w.volumes) then begin
                     w.volumes <- Id.Map.add r { branches = Id.Map.empty; ghost = Id.Map.empty } w.volumes;
                     w.vol_made_by <- Id.Map.add r p w.vol_made_by;
                     w.ever_volume <- Id.Set.add r w.ever_volume
                   end;
                   w.sandbox <- Id.Map.add r Live w.sandbox;
                   w.made_by <- Id.Map.add r p w.made_by))
          end;
          if wants N.Compare && not (suspended ()) then begin
            step ();
            (* The status, read now; the mark's turn read with the
               observation (right), or after the status (variant 4). *)
            (* The pass's observation, with a fresh status (R4); the root
               re-read only by variant 4's order. *)
            let st = if call w p Status (fun () -> ()) then status ~fetched ~me:p w r else Not_known "status failed" in
            (* A step between the status and what follows: a real host
               has that gap, where variant 4 reads the mark. *)
            step ();
            let root = match w.order with Turn_before_status -> so.root | Turn_after_status -> view w r in
            let so_now = slot_obs ~listed ~fetched ~root ~me:p ~markless w r ~status:st in
            let owners =
              Id.Map.fold (fun _ (v : V.Task_view.t) acc -> if List.exists (Handle.equal v.task.owner) acc then acc else v.task.owner :: acc) so_now.members []
            in
            if List.length owners >= 2 then w.two_owner_comparisons <- w.two_owner_comparisons + 1;
            let c = U.comparison ~me so_now in
            (match st with
            | N.Seen _ when (not fetched) && Id.Map.exists (fun _ (v : V.Task_view.t) -> Hosted.export_work v.effective_status) so_now.members ->
                w.forge_unknown <- w.forge_unknown + 1
            | _ -> ());
            (* The occupants first, whatever the judgement: they make the
               members the says below are about (the slot hosts' right
               reads them on the stored mark, N1). *)
            (* Stale (a turn, a collection since the read): the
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
                 gone (a collection), the refusal is not its. *)
              && (State.get w.state r).hosted.slot <> None
              &&
              let so = slot_obs ~me:p ~markless:(host_markless w me) w r ~status:(status ~me:p w r) in
              List.mem_assoc id (N.to_say so (U.comparison ~me so))
            in
            if fresh then List.iter (fun (id, s) -> step (); say w p id s ~fresh:(again id)) (N.to_say so_now c);
            let marked =
              match c.mark with
              | `Compared n when all_written && late ->
                  w.late <- (p, (r, [ Hosted.Compared { turn = n } ])) :: w.late;
                  false
              | `Compared n when all_written ->
                  step ();
                  write_ok w p r [ Hosted.Compared { turn = n } ]
              | `Compared _ | `Stays_dirty -> false
            in
            (* P1's converse for strays (S2): a slot marked clean by a read
               tells no stray that read did not find (its take-backs are
               among the updates, written before the mark). *)
            (if marked then
               match so_now.status with
               | Seen st ->
                   let found = Id.Set.inter so_now.strays (N.occupants_of st) in
                   List.iter
                     (function
                       | Hosted.Told.Stray s when not (Id.Set.mem s found) ->
                           raise (Broken (Printf.sprintf "Strays told: %s's stray of %s told, not found by the read that marked it clean" (Id.to_string r) (Id.to_string s)))
                       | Strays_more when Id.Set.cardinal found <= Hosted.Told.strays_max ->
                           raise (Broken (Printf.sprintf "Strays told: %s's more strays told, %d found" (Id.to_string r) (Id.Set.cardinal found)))
                       | _ -> ())
                     (Hosted.Told.elements (State.get w.state r).hosted.told)
               | Not_asked | Not_known _ -> ());
            (* Its verdict (7a), with this comparison's writes taken: kept
               at the mark's turn as read. *)
            let at = match so_now.root.task.hosted.slot with Some sl -> sl.turn | None -> 0 in
            let rel = U.releasable ~me so_now c && fresh && match c.mark with `Compared _ -> marked | `Stays_dirty -> true in
            (* What the read left unsettled, kept across passes that read
               nothing (as the shadow's). *)
            let seen' = match so_now.status with Seen _ -> if fresh then N.last_read so_now c else None | Not_known _ | Not_asked -> seen in
            let read = match so_now.status with Seen _ -> true | Not_known _ | Not_asked -> false in
            w.last <- ((p, r), { at; releasable = rel; read; seen = seen' }) :: List.remove_assoc (p, r) w.last;
            if read then w.rows_compared <- ((p, r), row_key) :: List.remove_assoc (p, r) w.rows_compared;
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
          (* The slot's sayings (SH-3's "lost"), on its root: a refused
             right is not a finding here (the root may be another's). *)
          List.iter
            (function
              | N.Say s ->
                  step ();
                  say w p r s ~fresh:(fun () -> false)
              | _ -> ())
            slot_n;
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
            slot_obs ~listed ~fetched ~markless w r ~status:Not_asked
          in
          let records so = List.filter_map (function N.Record u -> Some u | _ -> None) (U.slot_needs so) in
          let destroy turn =
            step ();
            let destroyed =
              call w p Collect (fun () ->
                  match Id.Map.find_opt r w.volumes with
                  (* Taken since the re-read by a person's reset: nothing to
                     destroy, nor to count. A real host takes the 404 as done
                     (5p984qpk). *)
                  | None -> ()
                  | Some v ->
                      s1_at_collection w r v;
                      (* S1's guard for strays (kx0m7ttm's step S2): no
                         collection destroys a stray with commits of its own,
                         found neither at the forge, in the mirror nor in the
                         base, by the volume as it is (a person's reset may:
                         S1's stated exception). A branch whose commits are all
                         there loses nothing: a checkout whose task's work left
                         the pushed head reads as no copy by the rule, and is
                         still one in substance (the strays' own runs' seed
                         6684). *)
                      (let own t =
                         let at m = Option.value (Id.Map.find_opt t m) ~default:[] in
                         List.exists (fun c -> not (List.mem c (at w.forge) || List.mem c (at w.mirror) || List.mem c w.base)) (Option.value (Id.Map.find_opt t v.branches) ~default:[])
                       in
                       match List.filter own (Id.Set.elements (strays_in w r)) with
                       | [] -> ()
                       | t :: _ ->
                           raise (Broken (Printf.sprintf "S1, a stray: the volume of %s collected holding a stray of %s with commits of its own" (Id.to_string r) (Id.to_string t))));
                      if Id.Map.exists (fun id _ -> (tip_of w r v id).copy) v.branches then w.copies_collected <- w.copies_collected + 1;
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
            (* Only a volume this host made (abscind labels a volume once:
               the hand-off's sandbox on another's volume leaves it the
               maker's to collect). No maker recorded: none of the world's
               own actions makes such a volume, so any host may collect it
               (a fixture's, if one leaves the maker out). *)
            | [] when Id.Map.mem r w.volumes && U.collectable so && (match Id.Map.find_opt r w.vol_made_by with Some q -> q = p | None -> true) ->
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
          (* SH-1 (7a): a slot that wants a comparison keeps its sandbox
             until this host's last verdict, at the mark's turn now, lets it
             go. Its own sandbox only (by its label). *)
          else
            let own = own_sandbox () in
            (* Suspended while a question waits on an open task of this
               host's there (qvrt4rt7), else deleted. *)
            let waits = Id.Set.mem r w.asking && Id.Map.exists (fun _ (o : N.observed) -> not (Eff.is_terminal o.task.effective_status)) mine in
            let released = match verdict () with Some true -> true | _ -> false in
            if
              (not (Id.Set.mem r w.turn))
              && own
              && Id.Map.find_opt r w.sandbox = Some Live
              && (not (wants N.Export || wants N.Make_sandbox))
              && ((not (wants N.Compare)) || released)
            then begin
              step ();
              if wants N.Compare then w.released_dirty <- w.released_dirty + 1;
              put_away w p r (if waits then Suspended else Absent)
            end
            (* Also after a start of it that failed above, where the host would
               hold it: its volume is kept either way. *)
            else if suspended () && own && not waits then begin
              step ();
              put_away w p r Absent
            end)
        seen;
      (* SH-1 by its own records, not its scope (plan 48e1b4f6): a running
         sandbox this host made whose slot left its scope is released when
         no turn runs there (the world's stand-in for busy false), its
         volume kept; the hand-off then lets another member's host take it
         over. *)
      List.iter
        (fun r ->
          step ();
          put_away w p r Absent)
        (Id.Map.fold
           (fun r sb acc ->
             if (sb = Live || sb = Suspended) && Id.Map.find_opt r w.made_by = Some p && (not (List.mem r roots)) && not (Id.Set.mem r w.turn) then r :: acc else acc)
           w.sandbox []);
      (* B2b-2c's gating (coalesce-e8's condition 2, as restated for F's
         watches): a pass forces a member's forge only when some task is
         waiting or at the forge, or some volume holds a task with export
         work (its comparison, its holds): as it forces it, or at the
         pass's start or end. *)
      if w.forces_unread > unread0 && not (reader0 || forge_reader w) then
        raise (Broken (Printf.sprintf "B2b-2c: %d forge reads in a pass with no reader for them" (w.forces_unread - unread0)))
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

  (* R-1: while a mark is resetting, nothing of it is written but the
     reset's own end (its turn, comparison and occupants as the reset
     found them). *)
  let r1_check w =
    w.resetting <-
      List.filter
        (fun (r, (s0 : Hosted.slot)) ->
          match (State.get w.state r).hosted.slot with
          | Some s when Hosted.resetting s ->
              if s.turn <> s0.turn || s.compared <> s0.compared || not (Option.equal (fun (a : Hosted.occupants) b -> a.at = b.at && Id.Set.equal a.tasks b.tasks) s.occupants s0.occupants)
              then raise (Broken (Printf.sprintf "R-1: the mark of %s written while resetting" (Id.to_string r)));
              true
          | Some s when U.reset_marks_clean && Hosted.collecting s -> true
          | _ -> false)
        w.resetting

  (* A reset under way on [r]: given up, the mark as it was (A1). *)
  let refuse_reset w p r =
    match (State.get w.state r).hosted.slot with
    | Some s when List.mem_assoc r w.resetting && (Hosted.resetting s || (U.reset_marks_clean && Hosted.collecting s)) ->
        (* Its write failed: the reset still under way, to be run again
           (the deep run's seed 424650503). *)
        if write_ok w p r [ Not_collected { turn = s.turn } ] then begin
          w.resets_refused <- w.resets_refused + 1;
          w.resetting <- List.remove_assoc r w.resetting
        end
    | _ -> ()

  let rec act w a =
    r1_check w;
    w.clock <- w.clock +. 60.;
    match a with
    | Turn_start ri ->
        let id = task w ri in
        let t = State.get w.state id in
        let p = Option.get (Array.find_index (Handle.equal t.owner) w.principals) in
        (* A first prompt of the host's own unpinned task (model 1.4):
           occupancy first, its pin where one mark records it; else its pin
           to its root by the rule (a), its branches elsewhere strays (S2).
           Then the turn, in the slot its pin now gives. *)
        let go =
          let views = Id.Map.mapi (fun id _ -> view w id) (State.tasks w.state) in
          (* Its scope needs the listing (its own tasks' volumes): not
             known, a first prompt is held for now (as SH-5 holds). *)
          let listed = t.hosted.pin <> None || call w p Listing (fun () -> ()) in
          if not listed then false
          else
          match U.first_prompt ~views (view w id) with
          | `Pinned -> true
          | `Pin r' -> write_ok w p id [ Set_pin { expected = None; next = Some r' } ]
          | `Go -> write_ok w p id [ Set_pin { expected = None; next = Some (slot w ri) } ]
        in
        let r = slot w ri in
        if go && not (Id.Set.mem r w.turn) then begin
          (* The reconciler makes the sandbox, if not running, on its
             kept volume or a new one: not while its volume is being
             collected or reset (model 2.3). A new volume on a root with
             no mark gets its first mark first, clean (Host_needs.
             first_mark: 7b2a); the create, a call to the control plane,
             may then fail or not be known. *)
          let made =
            Id.Map.find_opt r w.sandbox = Some Live
            ||
            let slot = (State.get w.state r).hosted.slot in
            let settling = match slot with Some s -> Hosted.collecting s || Hosted.resetting s | None -> false in
            let marked = Id.Map.mem r w.volumes || slot <> None || write_ok w p r N.first_mark in
            (not settling) && marked
            && call w p Create (fun () ->
                   if not (Id.Map.mem r w.volumes) then begin
                     w.volumes <- Id.Map.add r { branches = Id.Map.empty; ghost = Id.Map.empty } w.volumes;
                     w.vol_made_by <- Id.Map.add r p w.vol_made_by;
                     w.ever_volume <- Id.Set.add r w.ever_volume
                   end;
                   w.sandbox <- Id.Map.add r Live w.sandbox;
                   w.made_by <- Id.Map.add r p w.made_by)
          in
          (* Then the runner's prompt: its write-ahead Turn first (stale
             while the volume is being collected or reset: no turn). *)
          if made then begin
            let expected = Option.map (fun (s : Hosted.slot) -> s.turn) (State.get w.state r).hosted.slot in
            if write_ok w p r [ Turn { expected } ] then begin
              w.turn <- Id.Set.add r w.turn;
              w.asking <- Id.Set.remove r w.asking;
              (* A task's turns run in one slot, for good: its pin's (or,
                 unpinned, its rule's), never moved once set (80f2dfbq,
                 B5a; coalesce-e8 on 1eb60fe). Before Set_pin's
                 compare-and-set, the pass's pin from stale views could
                 overwrite the gate's after a turn had started. *)
              (match Id.Map.find_opt id w.turn_slot with
              | Some s when not (Id.equal s r) ->
                  raise (Broken (Printf.sprintf "a turn of %s in %s, its earlier turns in %s" (Id.to_string id) (Id.to_string r) (Id.to_string s)))
              | Some _ -> ()
              | None -> w.turn_slot <- Id.Map.add id r w.turn_slot)
            end
          end
        end
    | Commit (ri, ti) -> (
        let r = slot w ri and id = task w ti in
        (* A4: only during a turn; any member of the slot. *)
        match Id.Map.find_opt r w.volumes with
        | Some v when Id.Set.mem r w.turn && Id.equal (root_of w id) r ->
            if (State.get w.state id).hosted.pin = None && not (List.mem (id, r) w.unpinned_commits) then w.unpinned_commits <- (id, r) :: w.unpinned_commits;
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
    | Checkout (ri, ti) -> (
        let r = slot w ri and id = task w ti in
        match (Id.Map.find_opt r w.volumes, Id.Map.find_opt id w.forge) with
        (* As git's checkout of a remote branch: only where the volume
           has none of that name (never over its own commits). *)
        | Some v, Some (_ :: _ as l) when Id.Set.mem r w.turn && not (Id.Map.mem id v.branches) ->
            w.volumes <- Id.Map.add r { v with branches = Id.Map.add id l v.branches } w.volumes
        | _ -> ())
    | Delete_some k -> (
        let all = Id.Map.fold (fun r (v : volume) acc -> Id.Map.fold (fun t _ acc -> (r, t) :: acc) v.branches acc) w.volumes [] |> List.rev in
        match all with
        | [] -> ()
        | _ -> (
            let r, t = List.nth all (k mod List.length all) in
            let index id = Array.find_index (Id.equal id) w.tasks in
            let ri = Array.find_index (fun id -> Id.equal (slot w (Option.get (index id))) r) w.tasks in
            match (ri, index t) with Some ri, Some ti -> act w (Delete_branch (ri, ti)) | _ -> ()))
    | Delete_stray -> (
        (* The slot's index: a task of it whose root is that volume's. *)
        let found = Id.Map.fold (fun r _ acc -> match acc with Some _ -> acc | None -> Option.map (fun t -> (r, t)) (Id.Set.min_elt_opt (strays_in w r))) w.volumes None in
        match found with
        | Some (r, t) -> (
            let index id = Array.find_index (Id.equal id) w.tasks in
            let ri = Array.find_index (fun id -> Id.equal (slot w (Option.get (index id))) r) w.tasks in
            match (ri, index t) with Some ri, Some ti -> act w (Delete_branch (ri, ti)) | _ -> ())
        | None -> ())
    | Delete_branch (ri, ti) -> (
        let r = slot w ri and id = task w ti in
        (* A person's edit inside a volume goes through an attach, which
           writes Turn first (7b2; model.md's assumption beside A9): the
           mark moves, so a slot released while waiting on others is swept
           again and sees it. Stale (being collected or reset): no edit.
           Its sandbox made if absent, as the attach's. *)
        match (Id.Map.find_opt r w.volumes, Array.find_index (Handle.equal (State.get w.state r).owner) w.principals) with
        | Some _, Some p ->
            let expected = Option.map (fun (s : Hosted.slot) -> s.turn) (State.get w.state r).hosted.slot in
            if write_ok w p r [ Turn { expected } ] then begin
              if Id.Map.find_opt r w.sandbox <> Some Live then begin
                w.sandbox <- Id.Map.add r Live w.sandbox;
                w.made_by <- Id.Map.add r p w.made_by
              end;
              let v = Id.Map.find r w.volumes in
              w.volumes <- Id.Map.add r { branches = Id.Map.remove id v.branches; ghost = Id.Map.remove id v.ghost } w.volumes
            end
        | _ -> ())
    | Ask ti -> w.asking <- Id.Set.add (slot w ti) w.asking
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
    | Send_back ti -> person_op w (Op.Review { task = task w ti; approve = false; round = None })
    | Approve ti -> person_op w (Op.Review { task = task w ti; approve = true; round = None })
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
    | Forge_away (pi, k) ->
        let p = principal w pi in
        w.fails <- w.fails @ List.concat (List.init k (fun _ -> [ (p, Fetch, Not_known_not_done); (p, Push, Not_known_not_done) ]))
    | Lose_mirror -> w.mirror <- Id.Map.empty
    | Stall pi -> if not (List.mem (principal w pi) w.stalled) then w.stalled <- principal w pi :: w.stalled
    | Arrive pi ->
        let p = principal w pi in
        let mine, others = List.partition (fun (q, _) -> q = p) w.late in
        w.late <- others;
        List.iter (fun (_, (r, us)) -> List.iter (fun u -> ignore (write w p r [ u ])) us) (List.rev mine)
    | Reset ti | Reset_stopped ti | Reset_refused ti -> (
        let id = task w ti and r = slot w ti in
        let p = Option.get (Array.find_index (Handle.equal (State.get w.state id).owner) w.principals) in
        let mark () = (State.get w.state r).hosted.slot in
        let under_way () =
          List.mem_assoc r w.resetting && match mark () with Some s -> Hosted.resetting s || (U.reset_marks_clean && Hosted.collecting s) | None -> false
        in
        (* Its first step: [None], refused (a turn since its read: stale);
           [Some n]: under way at turn n, [n] none with no mark. *)
        let begin_ () =
          match mark () with
          | None -> Some None
          | Some s when under_way () -> Some (Some s.turn)
          | Some s ->
              let us =
                if U.reset_marks_clean then
                  if Hosted.collecting s then [] else [ Hosted.Occupants { turn = s.turn; occupants = Id.Set.empty }; Compared { turn = s.turn }; Collecting { turn = s.turn } ]
                else [ Hosted.Resetting { turn = s.turn } ]
              in
              if us <> [] && write_ok w p r us then begin
                w.resetting <- (r, s) :: List.remove_assoc r w.resetting;
                Some (Some s.turn)
              end
              else None
        in
        match a with
        | Reset _ -> (
            match begin_ () with
            | None -> ()
            | Some n ->
                (* The destroy: S1's stated exception (F5), not checked. *)
                w.volumes <- Id.Map.remove r w.volumes;
                w.sandbox <- Id.Map.remove r w.sandbox;
                w.turn <- Id.Set.remove r w.turn;
                w.made_by <- Id.Map.remove r w.made_by;
                w.vol_made_by <- Id.Map.remove r w.vol_made_by;
                w.resets <- w.resets + 1;
                Option.iter (fun n -> ignore (write w p r [ Collected { turn = n } ])) n;
                w.resetting <- List.remove_assoc r w.resetting)
        | Reset_stopped _ ->
            if begin_ () <> None then w.resets_stopped <- w.resets_stopped + 1
        | _ -> refuse_reset w p r)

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
        order; collected = 0; stopped_in_export = 0; two_owner_comparisons = 0; strays = Id.Set.empty; strays_said = 0; strays_taken_back = 0; copies_collected = 0; unpinned_commits = []; handoff = Id.Set.empty; handoff_unsaid = Id.Set.empty; pushes = []; gone = []; rule = None;
        made_by = Id.Map.empty; vol_made_by = Id.Map.empty; resetting = []; last = []; resets = 0; resets_stopped = 0; resets_refused = 0;
        others_listed = 0; released_dirty = 0; remakes = 0; forces_unread = 0; forge_unknown = 0; pins_stale = 0; pins_stale_elsewhere = 0; turn_slot = Id.Map.empty; ever_volume = Id.Set.empty; p5 = []; r3 = []; r4 = 0; rows_compared = []; asking = Id.Set.empty; resumed = Id.Map.empty;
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
        ignore (write w (Array.find_index (Handle.equal t.owner) principals |> Option.get) id [ Set_pin { expected = None; next = Some r } ]))
      pins;
    w

  (* P1's converse for strays (kx0m7ttm, S2; coalesce-e8 on 0c18105):
     a stray told on a root whose volume is gone, the slot neither being
     collected nor reset (their [Collected] drops it at once), is a told
     stray not there. The other half, a read that finds it gone, is
     checked where a comparison marks the slot clean. *)
  let told_strays_present w =
    Id.Map.iter
      (fun r (t : Task.t) ->
        let settling = match t.hosted.slot with Some s -> Hosted.collecting s || Hosted.resetting s | None -> false in
        if (not (Id.Map.mem r w.volumes)) && not settling then
          List.iter
            (function
              | Hosted.Told.Stray s ->
                  raise (Broken (Printf.sprintf "Strays told: %s's stray of %s told, its volume gone" (Id.to_string r) (Id.to_string s)))
              | Strays_more -> raise (Broken (Printf.sprintf "Strays told: %s's more strays told, its volume gone" (Id.to_string r)))
              | _ -> ())
            (Hosted.Told.elements t.hosted.told))
      (State.tasks w.state)

  let run w actions = List.iter (fun a -> act w a; told_strays_present w) actions

  (* A volume with no mark beside it (model.md's A-row broken: one left
     from before the typed value, or made outside coalesce): on root
     [ri]'s slot, task [ti]'s branch there with one commit, its label its
     root owner's host's, no sandbox. Fixtures only: no action makes one. *)
  let markless_volume w ri ti =
    let r = root w ri and id = task w ti in
    let c = new_commit w in
    let one = Id.Map.singleton id [ c ] in
    let p = Option.get (Array.find_index (Handle.equal (State.get w.state r).owner) w.principals) in
    w.volumes <- Id.Map.add r { branches = one; ghost = one } w.volumes;
    w.vol_made_by <- Id.Map.add r p w.vol_made_by;
    w.ever_volume <- Id.Set.add r w.ever_volume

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
    (* A reset left under way is a person's to end (P1's stated
       exception): here, given up. *)
    List.iter
      (fun (r, _) ->
        match Array.find_index (Handle.equal (State.get w.state r).owner) w.principals with Some p -> refuse_reset w p r | None -> ())
      w.resetting;
    for _ = 1 to rounds do
      Array.iteri (fun p _ -> act w (Pass p); told_strays_present w) w.principals
    done

  (* P5 (model 1.5): collection goes on. After a fair suffix no volume is
     left of a slot P5 judges: one host's alone (its root, every member by
     the rule or on its mark, and its sandbox's and volume's maker one
     principal), no member in the world's gap or held (1.4), and every
     member done and settled as the collection reads it (at the forge with
     the forge at its head, or merged there, or nothing to push), its commits in that
     volume at the forge or in the base. Every slot that had a volume in
     the run is classed: judged (its volume collected, or left: a
     failure), or left out by the first condition it fails, counted, so
     that the reader sees where the kept volumes went. *)
  (* R-3 (R1 of the review of ae05112): SH-1's release goes on. After a
     fair suffix, a running sandbox whose slot, with no turn running, has
     no held member, and every member of
     its host's own settled as the collection reads it (another owner's,
     settled or not, waits on others: in the world's hand-off gap too,
     where it stays unsettled for good) is released. Judged from the world's
     truth, not from a comparison: a host that keeps one because its own
     verdict said so (the told marks read by the verdict, before R1) breaks
     it. Counted: judged, and the live sandboxes left out by why. *)
  let r3 w =
    Id.Map.iter
      (fun r _ ->
        if State.find w.state r <> None && not (Id.Set.mem r w.turn) then
          match Id.Map.find_opt r w.made_by with
          | None -> ()
          | Some q ->
              let me = w.principals.(q) in
              let count k = w.r3 <- (k, 1 + Option.value (List.assoc_opt k w.r3) ~default:0) :: List.remove_assoc k w.r3 in
              (* A stray keeps the volume, not the sandbox (S2): not among
                 what may keep it running. *)
              let so = slot_obs ~markless:N.no_markless w r ~status:Not_asked in
              let strays = so.strays in
              let occupants = match (State.get w.state r).hosted.slot with Some { occupants = Some { tasks; _ }; _ } -> Id.Set.elements tasks | _ -> [] in
              let ids = List.sort_uniq Id.compare ((r :: List.map fst (Id.Map.bindings (members w r))) @ occupants) in
              let ids = List.filter (fun id -> State.find w.state id <> None && not (Id.Set.mem id strays)) ids in
              let settled id =
                let v = view w id in
                (not (N.has_export_work v))
                || N.settled (State.get w.state id).hosted.work { N.branch = Seen (forge_head w id); merged = Id.Map.find_opt id w.merged; copies = (match copies w (view w id) with Some c -> Seen c | None -> Not_asked) }
              in
              (* Its maker's host no longer has the slot among its roots
                 (the root another's now): another principal's sandbox,
                 which no host here deletes, the world's hand-off gap. *)
              if not (List.exists (Id.equal r) (host_roots w me)) then count "kept: not its maker's slot now (the hand-off gap)"
              (* An unpinned task's stray keeps its slot dirty, read each
                 pass (kx0m7ttm, S2): its sandbox kept running. *)
              else if not (Id.Set.is_empty so.strays_unpinned) then count "kept: an unpinned task's stray"
              else if List.exists (fun id -> Handle.equal (State.get w.state id).owner me && not (settled id)) ids then count "kept: its own member not settled"
              else begin
                count "judged";
                if Id.Map.find_opt r w.sandbox = Some Live then
                  raise (Broken (Printf.sprintf "R-3: %s's sandbox left running, its slot waiting only on others or settled" (Id.to_string r)))
              end)
      w.volumes

  (* R-4 (qvrt4rt7): a suspended sandbox stays so. Over more fair rounds in
     which nothing changes (the board, the forge), no slot is resumed more
     than once: a person's question may wait for days. Counted: the runs
     judged, with a sandbox suspended. *)
  let r4 w =
    let facts () = (w.state, w.forge, w.base, w.merged, w.mirror) in
    let same (a, b, c, d, e) (a', b', c', d', e') =
      let commits = Id.Map.equal (List.equal Int.equal) in
      a == a' && commits b b' && List.equal Int.equal c c' && Id.Map.equal ( = ) d d' && commits e e'
    in
    let before = facts () in
    w.resumed <- Id.Map.empty;
    let down = Id.Map.exists (fun _ sb -> sb = Suspended) w.sandbox in
    for _ = 1 to 4 do
      Array.iteri (fun p _ -> act w (Pass p)) w.principals
    done;
    if same before (facts ()) then begin
      if down then w.r4 <- w.r4 + 1;
      Id.Map.iter
        (fun r n -> if n > 1 then raise (Broken (Printf.sprintf "R-4: %s's suspended sandbox resumed %d times with nothing changed" (Id.to_string r) n)))
        w.resumed
    end

  let p5 w =
    let count k = w.p5 <- (k, 1 + Option.value (List.assoc_opt k w.p5) ~default:0) :: List.remove_assoc k w.p5 in
    Id.Set.iter
      (fun r ->
        if State.find w.state r <> None then begin
          let occupants = match (State.get w.state r).hosted.slot with Some { occupants = Some { tasks; _ }; _ } -> Id.Set.elements tasks | _ -> [] in
          let ids = List.sort_uniq Id.compare ((r :: List.map fst (Id.Map.bindings (members w r))) @ occupants) in
          let ids = List.filter (fun id -> State.find w.state id <> None) ids in
          let owners = List.sort_uniq Handle.compare (List.map (fun id -> (State.get w.state id).owner) ids) in
          let maker_is_owner m = match (Id.Map.find_opt r m, owners) with Some q, [ o ] -> Handle.equal w.principals.(q) o | None, _ -> true | _ -> false in
          let strays = (slot_obs ~markless:N.no_markless w r ~status:Not_asked).strays in
          let work id = (State.get w.state id).hosted.work in
          let safe id =
            let ghost = match Id.Map.find_opt r w.volumes with Some vol -> Option.value (Id.Map.find_opt id vol.ghost) ~default:[] | None -> [] in
            let forge = Option.value (Id.Map.find_opt id w.forge) ~default:[] in
            List.for_all (fun c -> List.mem c forge || List.mem c w.base) ghost
          in
          let why =
            if List.length owners <> 1 || not (maker_is_owner w.made_by && maker_is_owner w.vol_made_by) then Some "two principals'"
            else if List.exists (fun id -> Id.Set.mem id w.handoff) ids then Some "the world's gap"
            (* A stray keeps the volume (S2), till a person ends it. *)
            else if not (Id.Set.is_empty strays) then Some "a stray"
            else if List.exists (fun id -> not (N.has_export_work (view w id))) ids then Some "a member not done"
            else if List.exists (fun id -> match work id with Refused _ -> true | _ -> false) ids then Some "a member refused or given up"
            (* Settled as the collection reads it: its head seen in the
               forge's branch, or merged, a person's push over it or not
               (vysgc915; the deep runs' seeds 661685593, 492929934). *)
            else if List.exists (fun id -> not (N.settled (work id) { N.branch = Seen (forge_head w id); merged = Id.Map.find_opt id w.merged; copies = (match copies w (view w id) with Some c -> Seen c | None -> Not_asked) })) ids
            then Some "a member not settled"
            else if not (List.for_all safe ids) then Some "commits of a task whose typed work says otherwise"
            else None
          in
          match why with
          | Some k -> if Id.Map.mem r w.volumes then count ("kept: " ^ k) else count ("gone: " ^ k)
          | None ->
              count "judged";
              if Id.Map.mem r w.volumes then
                raise
                  (Broken
                     (Printf.sprintf "P5: the volume of %s left, every member settled, one host's (%s; mark %s, sandbox %s)" (Id.to_string r)
                        (String.concat ", " (List.map (fun id -> Printf.sprintf "%s %s" (Id.to_string id) (Hosted.to_flat (State.get w.state id).hosted).f_work) ids))
                        (match (State.get w.state r).hosted.slot with
                        | Some sl -> Printf.sprintf "t%d c%s%s" sl.turn (match sl.compared with Some c -> string_of_int c | None -> "-") (if Hosted.collecting sl then " collecting" else "")
                        | None -> "none")
                        (match Id.Map.find_opt r w.sandbox with Some Live -> "live" | Some Absent -> "absent" | Some _ -> "other" | None -> "none")))
        end)
      w.ever_volume



  (* The end condition per case (R10, P-5); [Error] names the task. *)
  let p1 w =
    Array.iter
      (fun id ->
        let v = view w id in
        if N.has_export_work v then
          (* A volume where the task's branch is a stray (S2), said on its
             root: its commits there wait on a person, kept, not lost.
             Outside what P1 asks. *)
          let stray_said r = stray_said_in w id r in
          (* The world's gap (coalesce-61 on 97c4e3b1), narrowed by the
             hand-off: its work in a sandbox another principal's host made
             and still runs (live, suspended or ended), which this task's
             host cannot read. A kept volume with no sandbox is taken over
             by the hand-off (this task's host makes its own sandbox on
             it), so no longer the gap. *)
          let owner_p = Array.find_index (Handle.equal v.task.owner) w.principals in
          let another m r = match Id.Map.find_opt r m with Some q -> Some q <> owner_p | None -> false in
          let no_branch r = match Id.Map.find_opt r w.volumes with Some vol -> not (Id.Map.mem id vol.branches) | None -> true in
          (* Said or not: the maker's host may no longer have the slot in
             its scope, so nothing says it; those are counted apart, as
             unsaid. *)
          ignore no_branch;
          (* A slot across principals: made by another than this task's
             owner (its own root's slot), or by another than its root's
             owner (this task's work in it, the root's host unable to read
             it, its maker perhaps no longer looking). *)
          let root_p r = Array.find_index (Handle.equal (State.get w.state r).owner) w.principals in
          let has_work r = match Id.Map.find_opt r w.volumes with Some vol -> Id.Map.mem id vol.ghost | None -> false in
          let made_not_by_root r = (match Id.Map.find_opt r w.made_by with Some q -> Some q <> root_p r | None -> false) || match Id.Map.find_opt r w.vol_made_by with Some q -> Some q <> root_p r | None -> false in
          let running_another m r = (match Id.Map.find_opt r w.sandbox with Some (Live | Suspended | Ended) -> true | _ -> false) && m r in
          let gap r =
            (running_another (another w.made_by) r && Id.equal (root_of w id) r || (running_another made_not_by_root r && has_work r))
            && not (stray_said r)
          in
          if Id.Map.exists (fun r _ -> gap r) w.volumes then w.handoff_unsaid <- Id.Set.add id w.handoff_unsaid;
          (* Its commits wait on a person: a stray said, or the gap. *)
          let held_said r = stray_said r || gap r in
          if Id.Map.exists (fun r _ -> stray_said r) w.volumes then w.strays <- Id.Set.add id w.strays;
          if Id.Map.exists (fun r _ -> gap r) w.volumes then w.handoff <- Id.Set.add id w.handoff;
          let ghost = Id.Map.fold (fun r vol acc -> if held_said r then acc else match Id.Map.find_opt id vol.ghost with Some g -> g @ acc | None -> acc) w.volumes [] in
          let forge = Option.value (Id.Map.find_opt id w.forge) ~default:[] in
          (* F-3 and F-4 said. Once F-4 is, the watch is over: a push to the
             branch after it is told nobody (71mfyedm). *)
          let moved_said h = Hosted.Told.mem (Branch_moved h) v.task.hosted.told and gone_said h = Hosted.Told.mem (Branch_gone h) v.task.hosted.told in
          let ok =
            match v.task.hosted.work with
            (* No work: its commits, if any, all in the base or at the
               forge (a merge by hand), outside a held volume. *)
            | Nothing_to_push _ -> List.for_all (fun c -> List.mem c w.base || List.mem c forge) ghost
            | At_forge { head; _ } -> (
                (forge_head w id = Some head && List.for_all (fun c -> List.mem c forge || List.mem c w.base) ghost)
                (* Merged, at its head or with another's on top: the work in
                   the base, the watch ended, nothing to say (B4a; Ilias's
                   answer 1 to d6aeafe2; vysgc915). *)
                || in_base w head
                || (* the forge moved or deleted by a person: said once *)
                match forge_head w id with
                | Some h when h <> head -> moved_said h || gone_said head
                | None -> gone_said head
                | Some _ -> false)
            (* A person's give-up; no refusal for good is generated (S2). *)
            | Refused { refusal = Given_up _; _ } -> true
            | Refused { refusal = Ours _ | Repositorys _; _ } -> false
            (* Lost (L1): true, its head found nowhere, and said. *)
            | Refused { refusal = Lost; head = Some h } -> nowhere w id h && Hosted.Told.mem (Work_lost h) v.task.hosted.told
            | Refused { refusal = Lost; head = None } -> false
            (* No evidence: its slot has neither a volume nor a sandbox (C2);
               with one, U-2 and K-3 should have settled it. *)
            (* A stray said, or the gap, in a volume: waiting on a person. *)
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
            | At_forge { head; _ }, None -> gone_said head
            | At_forge { head; _ }, Some h when h <> head -> moved_said h || gone_said head
            | _ -> false
          in
          (* A merge that has the work is never told as a deletion (F-4
             decides on a read after the branch went: 03c21c6, coalesce-e8's
             point 1). *)
          let ok =
            ok
            &&
            match v.task.hosted.work with
            | At_forge { head; _ } when in_base w head -> not (gone_said head)
            | _ -> true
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
