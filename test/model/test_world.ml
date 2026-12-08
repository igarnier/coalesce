(* The world model's required runs (sgqj9d7n; plan note 3c7621c8), each a
   fixed run. Task indices are the world's: the members in order, a root
   without members being one itself; then the roots with members. *)

open Coalesce_core
open World
module W = World (Real)
module N = Coalesce_api.Host_needs

let broken w run =
  match W.run w run with
  | () -> None
  | exception Broken m -> Some m

let no_break name w run =
  match broken w run with None -> () | Some m -> Alcotest.failf "%s: %s\n  run: %s" name m (show_run run)

let settles name w ~rounds =
  match
    W.fair_suffix w ~rounds;
    W.p1 w
  with
  | () -> ()
  | exception Broken m -> Alcotest.failf "%s: %s" name m

let is_at = function Hosted.At_forge _ -> true | _ -> false
let show_work w = (Hosted.to_flat (Hosted.with_work w Hosted.empty)).f_work

(* One root, agent-a's, with one member, agent-a's: task 0. *)
let one () = W.make [ (0, [ 0 ]) ]

let test_basic () =
  let w = one () in
  no_break "a turn, a commit, done, passes" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Pass 0 ];
  Alcotest.(check string) "at the forge" "at_forge" (show_work (W.work w 0));
  settles "P1" w ~rounds:3

(* R1: a turn starts and commits after the status read, before the mark's
   write: the slot stays dirty, and the commit is not lost. *)
let test_turn_during_comparison () =
  let w = one () in
  no_break "status read, then a turn and a commit, then the mark" w
    [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0;
      During_pass (0, 3, [ Turn_start 0; Commit (0, 0) ]); Pass 0 ];
  (match W.mark w 0 with
  | Some s -> Alcotest.(check bool) "dirty after it" true (Hosted.dirty s)
  | None -> Alcotest.fail "no mark");
  no_break "the turn ends, passes" w [ Turn_end 0; Pass 0; Pass 0 ];
  settles "P1" w ~rounds:3

(* A comparison between a turn's start and its last commit. *)
let test_compare_mid_turn () =
  let w = one () in
  no_break "mid-turn" w [ Turn_start 0; Commit (0, 0); Complete 0; Pass 0; Commit (0, 0); Pass 0; Turn_end 0; Pass 0 ];
  settles "P1" w ~rounds:3

(* The deep run's seed 424650503: a stopped reset given up, its write
   failing: still under way, given up again by the fair suffix. *)
let test_reset_give_up_failing () =
  let w = W.make [ (0, []) ] in
  no_break "stopped, done, the give-up refused" w [ Turn_start 0; Reset_stopped 0; Complete 0; Fail_next (0, Value, Refused); Reset_refused 0 ];
  settles "P1" w ~rounds:4

(* The deep run's seed 496071121: a stop between the push and its
   record, then the branch merged and deleted, then a reset (its volume
   gone): W-5 records the push from the forge's word, with no export. *)
let test_push_landed_record_lost () =
  let w = W.make [ (1, []) ] in
  no_break "pushed, unrecorded, merged, reset" w
    [ During_pass (1, 1, [ Commit (0, 0) ]); Complete 0; Turn_start 0; Pass 1; Stop_after (1, 7); Turn_end 0; Pass 1; Merge_and_delete 0; Reset 0 ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* R1 of the review of ae05112: a slot waiting only on another's member
   is released at every comparison, not only at the one that first says
   it. agent-a's root, its member (task 0) and agent-b's pinned there
   (task 1), worked and done; agent-a's passes only, agent-b's member left
   unsettled. The first pass exports agent-a's (kept for it) and says
   agent-b's; the second finds only agent-b's, told: released. Before R1
   the told mark emptied the list the verdict read, and the sandbox was
   kept until agent-b's member moved. *)
let test_released_once_told () =
  let w = W.make ~pins:[ (1, 0) ] [ (0, [ 0; 1 ]) ] in
  let r = W.root w 0 and m = W.task w 1 in
  no_break "worked, done, agent-a's passes" w
    [ Turn_start 0; Commit (0, 0); Commit (0, 1); Turn_end 0; Complete 0; Complete 1; Pass 0; Pass 0 ];
  Alcotest.(check bool) "agent-b's member said" true
    (List.exists (function Hosted.Told.Unsettled_member _ -> true | _ -> false) (Hosted.Told.elements (State.get w.W.state m).hosted.told));
  Alcotest.(check bool) "released, told or not" true (Id.Map.find_opt r w.W.sandbox <> Some W.Live);
  settles "P1" w ~rounds:4

(* L1 (80f2dfbq, the deep run's seed 659808004): an export stopped, the
   task done in a pass, the push refused, then a person's reset (the
   volume destroyed) and the mirror lost: its waiting head is nowhere.
   Lost, recorded and said, by needs' door (no volume); before, W-3 made
   an empty sandbox and exported nothing, for good. *)
let lost_is_refused name w =
  let t = W.task w 0 in
  (match W.work w 0 with
  | Refused { refusal = Lost; head = Some h } ->
      Alcotest.(check bool) (name ^ ": said") true (Hosted.Told.mem (Work_lost h) (State.get w.W.state t).hosted.told)
  | x -> Alcotest.failf "%s: lost, not %s" name (show_work x))

let test_lost_no_volume () =
  let w = W.make [ (0, []) ] in
  no_break "seed 659808004" w
    [ Turn_start 0; Stop_in_export (0, 0); Commit (0, 0); During_pass (0, 1, [ Complete 0 ]); Fail_next (0, Push, Refused); Turn_end 0;
      Pass 0; Pass 0; Reset 0; Lose_mirror ];
  settles "P1" w ~rounds:4;
  lost_is_refused "no volume" w

(* L1, the comparison's door: the same, but a turn makes a fresh volume
   after the reset, before the mirror is lost; its comparison finds no
   branch for the task. Before, K-3 recorded the lost work as nothing to
   push. *)
let test_lost_empty_volume () =
  let w = W.make [ (0, []) ] in
  no_break "an empty volume read" w
    [ Turn_start 0; Stop_in_export (0, 0); Commit (0, 0); During_pass (0, 1, [ Complete 0 ]); Fail_next (0, Push, Refused); Turn_end 0;
      Pass 0; Pass 0; Reset 0; Turn_start 0; Turn_end 0; Lose_mirror; Pass 0 ];
  settles "P1" w ~rounds:4;
  lost_is_refused "an empty volume" w

(* Not lost (wjpjt1p1): a head waiting is kept by a pending ref ahead of it
   (an export stopped before its record: the deep runs' seeds 1016547850
   and 39121544, shrunk), and at the forge under another's push, merged or
   not. Pushed or recorded at its own head, "lost" never said. *)
let test_not_lost () =
  let is c = function Hosted.At_forge { head; _ } -> head = head_of c | _ -> false in
  let check_at what w c =
    settles (what ^ ": P1") w ~rounds:6;
    Alcotest.(check bool) (what ^ ": at the forge, at its own head") true (is c (W.work w 0));
    Alcotest.(check bool) (what ^ ": not said lost") false
      (List.exists (function Hosted.Told.Work_lost _ -> true | _ -> false) (Hosted.Told.elements (State.get w.W.state (W.task w 0)).hosted.told))
  in
  let waiting = [ Complete 0; Turn_start 0; Fail_next (0, Push, Refused); Commit (0, 0); Turn_end 0; Pass 0 ] in
  let ahead = waiting @ [ Stop_in_export (0, 1); Turn_start 0; Commit (0, 0); Turn_end 0; Pass 0 ] in
  let run what actions c =
    let w = W.make [ (0, []) ] in
    no_break what w actions;
    check_at what w c
  in
  run "the ref ahead, a reset" (ahead @ [ Reset 0 ]) 0;
  run "the ref ahead, a reset (seed 39121544)"
    [ Turn_start 0; Commit (0, 0); Stop_in_export (0, 2); Complete 0; Turn_end 0; Pass 0; Turn_start 0; Commit (0, 0); Stop_in_export (0, 1); Turn_end 0;
      Pass 0; Reset 0 ]
    0;
  (* The comparison's door: a fresh volume read, with no branch of it. *)
  run "the ref ahead, a fresh volume" (ahead @ [ Reset 0; Turn_start 0; Turn_end 0 ]) 0;
  (* The volume still there: the later commit is exported as usual. *)
  run "the ref ahead, the volume there" ahead 1;
  let landed = [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Stop_after (0, 7); Pass 0; Forge_push 0 ] in
  run "landed unrecorded, another's on top" landed 0;
  run "landed unrecorded, another's on top, a reset" (landed @ [ Reset 0 ]) 0;
  run "landed unrecorded, merged with another's on top, a reset" (landed @ [ Merge_and_delete 0; Reset 0 ]) 0

(* The deep run's seed 326627177: agent-a's root pinned to agent-b's,
   its sandbox made there by agent-a's host, released for agent-b's root
   (waiting on others), then agent-a's task done. The sweep's record held
   only the members waiting on others, so the done task went unseen and
   the slot was never swept again. Every member is in the record now. *)
let test_own_member_done_since () =
  let w = W.make ~pins:[ (3, 0) ] [ (1, []); (0, []) ] in
  no_break "worked, released, then done" w [ Turn_start 1; Complete 0; Turn_end 0; Pass 0; Complete 3 ];
  settles "P1" w ~rounds:4

(* A two-owner slot: agent-b's member under agent-a's root, pinned to it
   (by today's rule another owner's task is otherwise its own slot), both
   hosts interleaved, commits on both in each one's turn. *)
let test_two_owners () =
  let w = W.make ~pins:[ (1, 0) ] [ (0, [ 0; 1 ]) ] in
  no_break "two owners" w
    [ Turn_start 0; Commit (0, 0); Commit (0, 1); Turn_end 0; Complete 0; Complete 1; Pass 0; Pass 1;
      Turn_start 0; Commit (0, 1); Turn_end 0; Pass 1; Pass 0 ];
  settles "P1" w ~rounds:4

(* The mirror lost while waiting: the push refused, the mirror lost, then
   P1 ends at the forge. *)
let test_mirror_lost () =
  let w = one () in
  no_break "waiting, the mirror lost" w
    [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Fail_next (0, Push, Refused); Pass 0 ];
  Alcotest.(check string) "waiting" "waiting" (show_work (W.work w 0));
  no_break "lost" w [ Lose_mirror ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* Owner changes: of a member, and of the root. *)
let test_owner_change () =
  let w = W.make [ (0, [ 0; 0 ]) ] in
  no_break "a member reassigned with work" w
    [ Turn_start 0; Commit (0, 1); Turn_end 0; Reassign (1, 1); Pass 0; Pass 1; Complete 1; Pass 1; Pass 0 ];
  let w = W.make [ (0, [ 0 ]) ] in
  no_break "the root reassigned" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Reassign (0, 1); Pass 0; Pass 1 ];
  settles "P1" w ~rounds:3

(* R7: done, exported, the forge at its head, reopened, a turn commits on
   it, passes: nothing collected while its work is only in the volume. *)
let test_reopen () =
  let w = one () in
  no_break "reopened with new work" w
    [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Reopen 0; Turn_start 0; Commit (0, 0); Turn_end 0; Pass 0; Pass 0 ];
  Alcotest.(check bool) "its volume kept" true (Coalesce_core.Id.Map.cardinal w.W.volumes = 1)

(* X3's push done and not known: recorded at the next pass, not exported twice. *)
let test_push_not_known () =
  let w = one () in
  no_break "the push done, not known" w
    [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Fail_next (0, Push, Not_known_done); Pass 0 ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* P-2's case: merged at one head, more work exported and pushed, the
   branch then deleted by a person: the new head is in neither the forge
   nor the base, so nothing may be collected. *)
let test_merged_then_more () =
  let w = one () in
  no_break "merged, more work, deleted" w
    [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Merge_and_delete 0; Reopen 0;
      Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Forge_delete 0; Pass 0; Pass 0 ]

(* ---------- The collection (model 2.3, 1a) ---------- *)

(* Every step of a pass, for a run that puts something between two of
   them: [k] from 1 to past any pass's length here. *)
let every_step = List.init 30 (fun i -> i + 1)
let collected w = Coalesce_core.Id.Map.is_empty w.W.volumes
let exported_one () =
  let w = W.make [ (0, []) ] in
  no_break "a turn with a commit, done" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0 ];
  w

(* The passes of host [p] before the one that collects, after [prefix]
   from [make]: so that a run puts something inside that very pass. *)
let passes_before_collecting make prefix p =
  let rec go n =
    if n > 6 then Alcotest.failf "no pass of host %d collects after the prefix" p
    else
      let w = make () in
      no_break "the prefix" w (prefix @ List.init n (fun _ -> Pass p));
      if collected w then Alcotest.failf "collected before the pass searched" else (
        no_break "one more pass" w [ Pass p ];
        if collected w then List.init n (fun _ -> Pass p) else go (n + 1))
  in
  go 0

(* The race (shrunk to 4 actions by Hedgehog before 1a): the volume
   judged collectable, then a turn starting and committing before the
   destroy. At every step of the collecting pass: never lost; and without
   [Collecting], lost at some step. *)
let test_collect_race () =
  let race = [ Turn_start 0; Commit (0, 0) ] in
  let prefix = [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0 ] in
  let make () = W.make [ (0, []) ] in
  let before = passes_before_collecting make prefix 0 in
  List.iter
    (fun k ->
      let w = make () in
      no_break (Printf.sprintf "a turn at step %d" k) w (prefix @ before @ [ During_pass (0, k, race); Pass 0; Turn_end 0 ]);
      settles (Printf.sprintf "P1, a turn at step %d" k) w ~rounds:4)
    every_step;
  let module V = World (struct include Real let collect_guarded = false end) in
  let lost =
    List.exists
      (fun k ->
        let w = V.make [ (0, []) ] in
        match V.run w (prefix @ before @ [ During_pass (0, k, race); Pass 0 ]) with
        | () -> false
        | exception Broken m -> String.starts_with ~prefix:"S1" m)
      every_step
  in
  Alcotest.(check bool) "without Collecting: lost at some step" true lost

(* The forge read only with a reader (B2b-2c, 3czxy4ty; the deep runs' seeds
   457081125 and 451315000, shrunk). A volume made and collected within one
   pass: its reads had a reader, at neither end of the pass. And a slot of
   two owners, its work merged and its volume gone: whether the other's
   sandbox is there is not known, and no forge is read for it. *)
let test_forge_readers () =
  let w = W.make [ (1, []) ] in
  no_break "a volume within one pass" w [ Complete 0; During_pass (1, 1, [ Turn_start 0; Turn_end 0 ]); Pass 1 ];
  settles "P1, a volume within one pass" w ~rounds:4;
  let w = W.make ~pins:[ (0, 0) ] [ (0, [ 1 ]) ] in
  no_break "two owners, merged" w [ Complete 0; Turn_start 3; Commit (0, 1); Turn_end 0; Pass 0; Merge_and_delete 1 ];
  settles "P1, two owners, merged" w ~rounds:8

(* A reset that destroys the sandbox between the host's decision to suspend
   it and its call (wfphqex5; the deep run's seed 863366160, shrunk): there is
   nothing to suspend, so no sandbox is left without its volume. *)
let test_suspend_reset () =
  let w = W.make [ (0, []) ] in
  no_break "the run" w [ Turn_start 0; During_pass (0, 3, [ Reset 0 ]); Turn_end 0; Reset_stopped 0; Ask 0; Pass 0 ];
  Alcotest.(check int) "the reset came in the pass" 1 w.W.resets;
  Alcotest.(check bool) "no sandbox without its volume" true
    (Id.Map.for_all (fun r (sb : W.sandbox) -> sb = Absent || Id.Map.mem r w.W.volumes) w.W.sandbox);
  no_break "completed" w [ Complete 0 ];
  settles "P1" w ~rounds:4

(* A person's reset at every step of the collecting pass (5p984qpk). Among
   them, between the re-read and the destroy, which then finds nothing.
   Where the reset took the volume, the mark is open at its turn + 1: the
   pass's late [Collected] is refused, not taken for the next volume's. *)
let test_collect_reset () =
  let prefix = [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0 ] in
  let make () = W.make [ (0, []) ] in
  let before = passes_before_collecting make prefix 0 in
  let by_reset = ref 0 in
  List.iter
    (fun k ->
      let at what = Printf.sprintf "a reset at step %d: %s" k what in
      let w = make () in
      no_break (at "before") w (prefix @ before);
      let turn () = match W.mark w 0 with Some s -> s.turn | None -> Alcotest.fail (at "no mark") in
      let n = turn () in
      no_break (at "the pass") w [ During_pass (0, k, [ Reset 0 ]); Pass 0 ];
      if w.W.collected = 0 then begin
        incr by_reset;
        Alcotest.(check (pair int int)) (at "one reset, the mark's turn") (1, n + 1) (w.W.resets, turn ())
      end;
      Alcotest.(check bool) (at "no volume") true (collected w);
      Alcotest.(check bool) (at "the mark open") true
        (match W.mark w 0 with Some s -> not (Hosted.dirty s || Hosted.collecting s || Hosted.resetting s) | None -> false);
      settles (at "P1") w ~rounds:4)
    every_step;
  Alcotest.(check bool) "some volumes taken by the reset" true (!by_reset > 0)

(* SH-1 by its own records (plan 48e1b4f6): agent-a's root, worked in
   agent-a's sandbox, reassigned to agent-b while it runs, then done.
   Out of agent-a's scope, its sandbox is released (no turn there), its
   volume kept; agent-b's host takes it over (the hand-off) and settles
   it. Nothing left running, nothing in the gap. *)
let test_released_out_of_scope () =
  let w = W.make [ (0, []) ] in
  no_break "worked, reassigned while its sandbox runs, done" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Reassign (0, 1); Complete 0 ];
  Alcotest.(check bool) "agent-b's now" true (Handle.equal (State.get w.W.state (W.root w 0)).owner w.W.principals.(1));
  no_break "agent-a's pass" w [ Pass 0 ];
  Alcotest.(check bool) "released, its volume kept" true
    (Id.Map.find_opt (W.root w 0) w.W.sandbox <> Some W.Live && Id.Map.mem (W.root w 0) w.W.volumes);
  settles "P1" w ~rounds:5;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0));
  Alcotest.(check bool) "not in the world's gap" false (Coalesce_core.Id.Set.mem (W.task w 0) w.W.handoff)

(* Two hosts on one slot: B's member pinned to A's root, B's host made the
   sandbox. Only its maker reads a running sandbox (a0eb41a), and A's
   root, another owner's member to B, is A's to settle: B's host releases
   its sandbox, the volume kept (B's label). The hand-off (between B1 and
   B2): A's host takes the kept volume over, its own sandbox on it,
   compares and settles A's root; B's host, the volume's maker, then
   collects it. Nothing in the world's gap. The one-host race is
   test_collect_race's. *)
let test_two_hosts_collect () =
  let w = W.make ~pins:[ (0, 0) ] [ (0, [ 1 ]) ] in
  no_break "B's turn in A's root, both done, passes" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Complete 1; Pass 1; Pass 0; Pass 1; Pass 0 ];
  settles "P1" w ~rounds:6;
  Alcotest.(check bool) "collected, by its maker" true (collected w);
  Alcotest.(check bool) "not in the world's gap" false (Coalesce_core.Id.Set.mem (W.task w 1) w.W.handoff)

(* A stop at every step of the collecting pass, then fair passes: never
   lost, and the mark kept clean (no volume, the turn kept for the next). Among them, a stop after [Collecting]
   (the volume still there) and one after the destroy (gone, the mark
   still collecting): SH-0a and SH-0b finish them. *)
let test_collect_stopped () =
  let after_collecting = ref false and after_destroy = ref false in
  List.iter
    (fun k ->
      let w = exported_one () in
      no_break (Printf.sprintf "a stop after step %d" k) w [ Pass 0 ];
      (* The export's pass, then the collecting one, stopped. *)
      no_break (Printf.sprintf "a stop after step %d" k) w [ Stop_after (0, k); Pass 0 ];
      (match W.mark w 0 with
      | Some s when Hosted.collecting s -> if collected w then after_destroy := true else after_collecting := true
      | _ -> ());
      settles (Printf.sprintf "P1, a stop after step %d" k) w ~rounds:4;
      Alcotest.(check bool) (Printf.sprintf "finished, a stop after step %d" k) true
        (collected w && match W.mark w 0 with Some s -> not (Hosted.dirty s || Hosted.collecting s) | None -> false))
    every_step;
  Alcotest.(check (pair bool bool)) "stopped after Collecting, and after the destroy" (true, true) (!after_collecting, !after_destroy)

(* A stop at every step of the exporting pass (F1 in X3 and X5: between
   the mirror, Waiting, the push and At_forge), then fair passes: never
   lost, and at the forge. *)
let test_export_stopped () =
  List.iter
    (fun k ->
      let w = exported_one () in
      no_break (Printf.sprintf "the export stopped after step %d" k) w [ Stop_after (0, k); Pass 0 ];
      settles (Printf.sprintf "P1, the export stopped after step %d" k) w ~rounds:4;
      Alcotest.(check bool) (Printf.sprintf "at the forge, stopped after step %d" k) true (is_at (W.work w 0)))
    every_step

(* The finish's re-read with a fetch not known: no destroy and no
   [Not_collected] (nothing known to have changed); the next pass
   finishes. *)
let test_collect_fetch_not_known () =
  let held =
    List.exists
      (fun k ->
        let w = exported_one () in
        no_break "exported" w [ Pass 0 ];
        no_break (Printf.sprintf "a fetch fails at step %d" k) w [ During_pass (0, k, [ Fail_next (0, Fetch, Not_known_not_done) ]); Pass 0 ];
        match W.mark w 0 with
        | Some s when Hosted.collecting s && not (collected w) ->
            no_break "the next pass" w [ Pass 0 ];
            Alcotest.(check bool) "finished by the next pass" true (collected w && match W.mark w 0 with Some s -> not (Hosted.dirty s || Hosted.collecting s) | None -> false);
            true
        | _ -> false)
      every_step
  in
  Alcotest.(check bool) "held collecting at some step" true held

(* ---------- Open members compared (2a) ---------- *)

(* R1: done and pushed, reopened, a turn commits; compared while open (the
   branch left A: unknown, the slot clean); then completed outside a turn:
   compared and exported, never collected at A. *)
let test_reopen_compared () =
  let w = exported_one () in
  no_break "pushed" w [ Pass 0 ];
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0));
  no_break "reopened, a turn commits, compared while open" w [ Reopen 0; Turn_start 0; Commit (0, 0); Turn_end 0; Pass 0 ];
  Alcotest.(check string) "its branch left A: unknown" "unknown" (show_work (W.work w 0));
  Alcotest.(check bool) "the slot clean" true (match W.mark w 0 with Some s -> not (Hosted.dirty s) | None -> false);
  no_break "completed outside a turn, passes" w [ Complete 0; Pass 0; Pass 0; Pass 0 ];
  settles "P1" w ~rounds:4

(* R1's second form: in review and pushed, sent back, a turn commits,
   compared while open, then submitted again outside a turn: the new
   round recorded at the new head, never at the old one. *)
let round_of w i = match W.work w i with Hosted.At_forge { round = Some r; _ } -> (r :> int) | _ -> 0
let head_of_work w i = match W.work w i with Hosted.At_forge { head; _ } -> Some head | _ -> None

let test_sent_back () =
  let w = W.make [ (0, []) ] in
  no_break "submitted, pushed" w [ Ask_review 0; Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Pass 0 ];
  Alcotest.(check int) "at the forge for round 1" 1 (round_of w 0);
  let first = head_of_work w 0 in
  no_break "sent back, a turn commits, compared while open" w [ Send_back 0; Turn_start 0; Commit (0, 0); Turn_end 0; Pass 0 ];
  Alcotest.(check string) "its branch left the head: unknown" "unknown" (show_work (W.work w 0));
  no_break "submitted again outside a turn, passes" w [ Complete 0; Pass 0; Pass 0; Pass 0 ];
  settles "P1: round 2" w ~rounds:4;
  Alcotest.(check int) "at the forge for round 2" 2 (round_of w 0);
  Alcotest.(check bool) "at a new head" true (head_of_work w 0 <> first)

(* Sent back and submitted again with no new commit: the new round at
   the same head, recorded so that its review may start (K-1, S3). *)
let test_resubmitted_unchanged () =
  let w = W.make [ (0, []) ] in
  no_break "submitted, pushed" w [ Ask_review 0; Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Pass 0 ];
  let first = head_of_work w 0 in
  no_break "sent back, submitted again" w [ Send_back 0; Complete 0; Pass 0; Pass 0 ];
  settles "P1: round 2" w ~rounds:4;
  Alcotest.(check (pair int bool)) "round 2, the same head" (2, true) (round_of w 0, head_of_work w 0 = first)

(* coalesce-52's deep run (base 204824006, seed 3718): pushed, done, the
   volume rightly collected; reopened; a person deletes the forge's
   branch; submitted for review. The work is nowhere, by a person's act:
   F-4 says it once, and the round waits on a person (P1 accepts it,
   model 1.4's F-4). *)
let test_forge_gone_in_review () =
  let w = W.make [ (0, []) ] in
  no_break "the deep run" w
    [ Turn_start 0; Commit (0, 0); Turn_end 0; Pass 0; Complete 0; Pass 0; Reopen 0; Forge_delete 0; Ask_review 0; Complete 0 ];
  settles "P1: the round waits on a person" w ~rounds:4;
  let t = State.get w.W.state (W.task w 0) in
  Alcotest.(check bool) "F-4 said once" true
    (match t.hosted.work with At_forge { head; _ } -> Hosted.Told.mem (Branch_gone head) t.hosted.told | _ -> false);
  Alcotest.(check bool) "the round not recorded" true (round_of w 0 <> t.round)

(* The watch over a pushed branch (71mfyedm). F-3's mark names the head
   another pushed; the agent then takes it in, and the work is recorded
   there: the watch goes on all the same (coalesce-04's A, B and C). Over
   once F-4 is said, or once the work is merged, with another's commit on
   top too and nothing said (vysgc915): a push after it told nobody (the
   deep runs' seeds 920352354 and 1073256990, shrunk). *)
let test_branch_watch () =
  let told w k = Hosted.Told.mem k (State.get w.W.state (W.task w 0)).hosted.told in
  let work_head w = match W.work w 0 with At_forge { head; _ } -> head | _ -> Alcotest.fail "not at the forge" in
  let forge_head w = match W.forge_head w (W.task w 0) with Some h -> h | None -> Alcotest.fail "no branch" in
  let taken_in what ?(review = []) () =
    let w = W.make [ (0, []) ] in
    no_break (what ^ ": pushed") w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Pass 0; Pass 0 ];
    let first = work_head w in
    no_break (what ^ ": another's push, taken in") w
      ([ Forge_push 0; Pass 0; Reopen 0 ] @ review @ [ Turn_start 0; Checkout (0, 0); Turn_end 0; Complete 0; Pass 0; Pass 0; Pass 0 ]);
    Alcotest.(check bool) (what ^ ": the work at the other's head, said moved") true
      (work_head w <> first && work_head w = forge_head w && told w (Branch_moved (work_head w)));
    w
  in
  let w = taken_in "A" () in
  no_break "A: deleted" w [ Forge_delete 0; Pass 0; Pass 0 ];
  Alcotest.(check bool) "A: said gone" true (told w (Branch_gone (work_head w)));
  settles "A: P1" w ~rounds:6;
  let w = taken_in "B" () in
  no_break "B: another push" w [ Forge_push 0; Pass 0; Pass 0 ];
  Alcotest.(check bool) "B: said moved again" true (told w (Branch_moved (forge_head w)));
  settles "B: P1" w ~rounds:6;
  let w = taken_in "C" ~review:[ Ask_review 0 ] () in
  no_break "C: sent back, submitted again unchanged" w [ Send_back 0; Complete 0; Pass 0; Pass 0; Pass 0 ];
  settles "C: P1" w ~rounds:6;
  Alcotest.(check int) "C: its round recorded" (State.get w.W.state (W.task w 0)).round (round_of w 0);
  List.iter
    (fun (what, gone, run) ->
      let w = W.make [ (0, []) ] in
      no_break what w run;
      settles (what ^ ": P1") w ~rounds:6;
      Alcotest.(check (pair bool bool)) (what ^ ": gone said if not merged, the later push not") (gone, false)
        (told w (Branch_gone (work_head w)), told w (Branch_moved (forge_head w))))
    [
      ("merged and deleted, then pushed", false,
       [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Forge_push 0; Merge_and_delete 0; Pass 0; Forge_push 0 ]);
      ("deleted, then replaced", true, [ Turn_start 0; Complete 0; Commit (0, 0); Turn_end 0; Pass 0; Forge_delete 0; Pass 0; Forge_replace 0 ]);
    ]

(* Merged with another's commit on top (vysgc915): the work is merged, "gone"
   not said, its volume let go; with it on top and not merged, let go too. A
   round submitted before the merge and not recorded is, so that its review
   may start. *)
let test_merged_over () =
  let gone w = List.exists (function Hosted.Told.Branch_gone _ -> true | _ -> false) (Hosted.Told.elements (State.get w.W.state (W.task w 0)).hosted.told) in
  let volume w = Id.Map.mem (W.root w 0) w.W.volumes in
  let pushed = [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Forge_push 0 ] in
  List.iter
    (fun (what, run) ->
      let w = W.make [ (0, []) ] in
      no_break what w run;
      settles (what ^ ": P1") w ~rounds:6;
      Alcotest.(check (pair bool bool)) (what ^ ": gone said, a volume kept") (false, false) (gone w, volume w))
    [ ("merged with another's on top", pushed @ [ Merge_and_delete 0 ]); ("another's on top", pushed) ];
  let round_2 = [ Ask_review 0; Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Pass 0; Pass 0; Send_back 0; Complete 0 ] in
  List.iter
    (fun (what, merge) ->
      let w = W.make [ (0, []) ] in
      no_break what w (round_2 @ merge);
      settles (what ^ ": P1") w ~rounds:6;
      Alcotest.(check (pair int bool)) (what ^ ": its round recorded, gone said") (2, false) (round_of w 0, gone w))
    [
      ("round 2, merged at its head", [ Merge_and_delete 0 ]);
      ("round 2, merged with another's on top", [ Forge_push 0; Merge_and_delete 0 ]);
      (* Its slot dirty: compared first, then recorded. *)
      ("round 2, a turn since, merged", [ Turn_start 0; Checkout (0, 0); Turn_end 0; Merge_and_delete 0 ]);
    ]

(* A cancelled member whose tip moved: unknown (core's edge allows it on a
   task without export work), the mark written: not compared for ever. *)
let test_cancelled_moved () =
  let w = W.make [ (0, [ 0; 0 ]) ] in
  no_break "a member pushed" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0 ];
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0));
  no_break "reopened, a commit, cancelled, a pass" w [ Reopen 0; Turn_start 0; Commit (0, 0); Turn_end 0; Cancel 0; Pass 0 ];
  Alcotest.(check string) "unknown" "unknown" (show_work (W.work w 0));
  Alcotest.(check bool) "the slot clean" true (match W.mark w 0 with Some s -> not (Hosted.dirty s) | None -> false);
  Alcotest.(check bool) "its volume kept (SH-4)" false (collected w)

(* ---------- Occupants and the pin (Ilias's 1a, 2a, 3a of a0e14ad6) ---------- *)

let pin_of w i = (State.get w.W.state (W.task w i)).hosted.pin
let root_id w i = W.root w i

(* Seed 346: a member commits, then is reassigned, its own slot by today's
   rule: its pin (written at its first prompt) keeps it, and the occupants
   would. *)
let test_seed_346 () =
  let w = W.make [ (1, [ 0; 1; 1 ]) ] in
  no_break "seed 346" w
    [ During_pass (0, 1, [ Reassign (2, 0) ]); Turn_start 1; Commit (1, 2); Complete 1; During_pass (0, 1, [ Complete 0 ]); Pass 0; Complete 2 ];
  settles "P1" w ~rounds:4

(* R1 of the review of ba335cde: C under R (agent-a's), worked in R by
   R's own turn (so C has no pin: no first prompt of its own),
   reassigned to agent-b, done and unpushed. By today's rule C is agent-b's
   own slot; only R's volume knows it. R's comparison records it
   (Occupants, R dirty); agent-b's host finds it through the mark, pins it
   to R, compares R and exports it. *)
let test_found_through_the_mark () =
  let w = W.make [ (0, [ 0 ]) ] in
  no_break "worked in R's turn, reassigned, done" w [ Turn_start 1; Commit (1, 0); Turn_end 1; Reassign (0, 1); Complete 0 ];
  Alcotest.(check bool) "agent-b's" true (Handle.equal (State.get w.W.state (W.task w 0)).owner w.W.principals.(1));
  Alcotest.(check bool) "no pin" true (pin_of w 0 = None);
  no_break "agent-a's pass" w [ Pass 0 ];
  Alcotest.(check bool) "recorded on R's mark" true
    (match W.mark w 0 with Some { occupants = Some { tasks; _ }; _ } -> Id.Set.mem (W.task w 0) tasks | _ -> false);
  no_break "agent-b's pass" w [ Pass 1 ];
  Alcotest.(check bool) "pinned to R" true (pin_of w 0 = Some (root_id w 0));
  settles "P1" w ~rounds:6;
  (* agent-a's host made R's sandbox: agent-b's cannot read it while it
     runs (a0eb41a). Released by agent-a's host (only another owner's
     member left), its volume kept: the hand-off lets agent-b's host make
     its own sandbox there and export its work. *)
  Alcotest.(check bool) "at the forge, by the hand-off" true (is_at (W.work w 0));
  Alcotest.(check bool) "not in the world's gap" false (Coalesce_core.Id.Set.mem (W.task w 0) w.W.handoff)

(* P2's cross case: m0 with its branch in R0, m1 in R1, each worked by
   its root's own turn (no pin), then each moved under the other's root:
   neither comparison waits on the other; each records its occupants and
   exports its own, both at the forge. No pin is needed: each volume is
   collected once its member is at the forge, before a pass would pin it
   ((b) runs at a pass's start). *)
let test_cross () =
  let w = W.make [ (0, [ 0 ]); (0, [ 0 ]) ] in
  no_break "each worked, then moved under the other's" w
    [ Turn_start 2; Commit (2, 0); Turn_end 2; Turn_start 3; Commit (3, 1); Turn_end 3; Move (0, Some 3); Move (1, Some 2); Complete 0; Complete 1 ];
  Alcotest.(check (pair bool bool)) "no pins" (true, true) (pin_of w 0 = None, pin_of w 1 = None);
  settles "P1" w ~rounds:5;
  Alcotest.(check (pair bool bool)) "both at the forge" (true, true) (is_at (W.work w 0), is_at (W.work w 1));
  Alcotest.(check (pair bool bool)) "both volumes collected" (false, false) (Id.Map.mem (root_id w 0) w.W.volumes, Id.Map.mem (root_id w 1) w.W.volumes)

(* m worked in R1 by R1's own turn (no pin), then moved under R2, done;
   R1's mark at that turn. *)
let moved_out () =
  let w = W.make [ (0, [ 0 ]); (0, []) ] in
  no_break "m worked in R1, moved under R2, done" w [ Turn_start 2; Commit (2, 0); Turn_end 2; Move (0, Some 1); Complete 0 ];
  let turn = match W.mark w 0 with Some s -> s.turn | None -> Alcotest.fail "R1 has a mark" in
  (w, turn)

(* P3: the occupants on R1 written, a stop before the pin: R2's comparison
   (its tree's slot) does not judge m, so no "nothing to push" for it. *)
let test_occupancy_before_the_pin () =
  let w, turn = moved_out () in
  let m = W.task w 0 and r1 = root_id w 0 and r2 = root_id w 1 in
  ignore (W.write w 0 r1 [ Occupants { turn; occupants = Id.Set.singleton m } ]);
  Alcotest.(check bool) "no pin yet" true (pin_of w 0 = None);
  let so = W.slot_obs ~markless:N.no_markless w r2 ~status:(W.status w r2) in
  Alcotest.(check bool) "not R2's member" false (Id.Map.mem m so.members);
  Alcotest.(check bool) "R2's comparison writes nothing for it" true
    (List.for_all (fun (id, _) -> not (Id.equal id m)) (N.comparison ~me:w.W.principals.(0) so).updates);
  settles "P1" w ~rounds:5;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* A session started between two passes, its task recorded on one mark
   and not pinned yet ((b) runs at a pass): its first prompt pins it there
   and its turn goes there, not to its tree's root. *)
let test_first_prompt_by_occupancy () =
  let w, turn = moved_out () in
  let m = W.task w 0 and r1 = root_id w 0 in
  ignore (W.write w 0 r1 [ Occupants { turn; occupants = Id.Set.singleton m } ]);
  no_break "reopened, a first prompt" w [ Reopen 0; Turn_start 0 ];
  Alcotest.(check bool) "pinned to R1" true (pin_of w 0 = Some r1);
  Alcotest.(check bool) "the turn in R1" true (Id.Set.mem r1 w.W.turn && not (Id.Set.mem (root_id w 1) w.W.turn));
  no_break "a commit, done" w [ Commit (0, 0); Turn_end 0; Complete 0 ];
  settles "P1" w ~rounds:5;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* The markless guard (model.md's A-row: every volume of a host's label
   has a mark; a broken one is checked). m under R0, done, no branch in
   R0's running sandbox; R1's slot never worked. *)
let markless_world () =
  let w = W.make [ (0, [ 0 ]); (0, []) ] in
  no_break "R0's turn, nothing on m; m done" w [ Turn_start 2; Turn_end 2; Complete 0 ];
  w

let markless_read ?listed w =
  let me = w.W.principals.(0) and r0 = root_id w 0 in
  let markless = W.host_markless ?listed w me in
  (markless, W.slot_obs ~me:0 ~markless w r0 ~status:(W.status ~me:0 w r0))

let update_for w (c : N.comparison) f = List.exists (fun (id, u) -> Id.equal id (W.task w 0) && match u with Hosted.Set_work { next; _ } -> f next | _ -> false) c.updates
let nothing_to_push = function Hosted.Nothing_to_push _ -> true | _ -> false
let lost = function Hosted.Refused { refusal = Lost; _ } -> true | _ -> false
let markless_said w so c = List.exists (fun (id, sy) -> Id.equal id (W.task w 0) && match sy with N.Markless _ -> true | _ -> false) (N.to_say so c)
let unguarded so = N.Testing.unchecked ~markless:N.no_markless so

(* A markless volume seen: m's work in it, on R1's slot. R0's comparison
   judges m neither "nothing to push" nor lost, and says it once; the
   guard dropped, it does (the wrong variant fails). R1 is not collected
   while markless; its first comparison records m, which is then pinned
   there and exported. *)
let test_markless_seen () =
  let w = markless_world () in
  W.markless_volume w 1 0;
  let me = w.W.principals.(0) and r1 = root_id w 1 in
  let markless, so = markless_read w in
  Alcotest.(check bool) "R1 seen markless" true (Id.Set.mem r1 markless.seen);
  let c = N.comparison ~me so in
  Alcotest.(check bool) "guarded: not nothing to push" false (update_for w c nothing_to_push);
  Alcotest.(check bool) "  said" true (markless_said w so c);
  Alcotest.(check bool) "the guard dropped: nothing to push" true (update_for w (N.comparison ~me (unguarded so)) nothing_to_push);
  Alcotest.(check bool) "R1 not collectable" false (N.collectable (W.slot_obs ~me:0 ~markless:N.no_markless w r1 ~status:(W.status ~me:0 w r1)));
  (* A pass that cannot make R1's sandbox (the control plane refusing):
     R0 compared and the guard said; R1 not read, still markless. *)
  no_break "a pass, R1's sandbox refused" w [ Fail_next (0, Create, Refused); Pass 0 ];
  Alcotest.(check bool) "said (its told mark)" true (Hosted.Told.mem (Start_held N.markless_kind) (State.get w.W.state (W.task w 0)).hosted.told);
  (* Once: read again while R1 is still markless, the guard stands and
     nothing is left to say. *)
  let markless, so = markless_read w in
  Alcotest.(check bool) "  R1 still seen markless after the pass" true (Id.Set.mem r1 markless.seen);
  let c = N.comparison ~me so in
  Alcotest.(check bool) "  still guarded" false (update_for w c nothing_to_push);
  Alcotest.(check bool) "  said once: nothing left to say" false (markless_said w so c);
  settles "P1" w ~rounds:5;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* L1's guard: m waiting at the markless volume's head, the mirror and the
   forge without it, no branch in R0: not lost while R1 may hold it; the
   guard dropped, lost. *)
let test_markless_not_lost () =
  let w = markless_world () in
  W.markless_volume w 1 0;
  let r1 = root_id w 1 and m = W.task w 0 in
  let h = match Id.Map.find_opt m (Id.Map.find r1 w.W.volumes).branches with Some (c :: _) -> head_of c | _ -> Alcotest.fail "m's branch in R1" in
  let since = Timestamp.of_string_exn "2026-11-27T12:00:00Z" in
  ignore (W.write w 0 m [ Set_work { expected = Unknown; next = Waiting { head = h; round = None; since } } ]);
  let me = w.W.principals.(0) in
  let _, so = markless_read w in
  Alcotest.(check bool) "guarded: not lost" false (update_for w (N.comparison ~me so) lost);
  Alcotest.(check bool) "the guard dropped: lost" true (update_for w (N.comparison ~me (unguarded so)) lost)

(* A slot with no mark whose listing failed (R1, never worked): maybe
   markless. Guarded (a pass later), and nothing said: a failed listing
   is no news for a person. *)
let test_markless_maybe () =
  let w = markless_world () in
  let me = w.W.principals.(0) and r1 = root_id w 1 in
  let markless, so = markless_read ~listed:false w in
  Alcotest.(check (pair bool bool)) "R1 maybe, not seen" (true, false) (Id.Set.mem r1 markless.maybe, Id.Set.mem r1 markless.seen);
  let c = N.comparison ~me so in
  Alcotest.(check bool) "guarded: not nothing to push" false (update_for w c nothing_to_push);
  Alcotest.(check bool) "  nothing said" false (markless_said w so c);
  no_break "the listing back, passes" w [ Pass 0 ];
  settles "P1" w ~rounds:4

(* 7b2a (coalesce-e8's finding on dd29b9c): a new volume's first mark is
   written clean (Host_needs.first_mark) before its create. The create
   refused: no turn, the mark clean at 1, no volume, nothing said lost;
   the next start makes it without writing the first mark again, its
   prompt's Turn at 2. *)
let test_first_mark_create_refused () =
  let w = one () in
  no_break "the create refused" w [ Fail_next (0, Create, Refused); Turn_start 0 ];
  let r = root_id w 0 in
  Alcotest.(check bool) "no volume, no turn" true ((not (Id.Map.mem r w.W.volumes)) && Id.Set.is_empty w.W.turn);
  Alcotest.(check bool) "the mark clean at 1" true (match W.mark w 0 with Some s -> s.turn = 1 && not (Hosted.dirty s) | None -> false);
  no_break "passes: no loss said of a volume never made" w [ Pass 0; Pass 0 ];
  no_break "the next start" w [ Turn_start 0 ];
  Alcotest.(check (pair bool (option int))) "made, its prompt's Turn at 2" (true, Some 2)
    (Id.Map.mem r w.W.volumes, Option.map (fun (s : Hosted.slot) -> s.turn) (W.mark w 0));
  no_break "done" w [ Commit (0, 0); Turn_end 0; Complete 0 ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* The create done but not known (as a success): the volume there, the
   mark clean at 1, no turn. Its open member holds it (SH-4): not
   collectable; the first prompt's Turn makes it dirty, at 2. *)
let test_first_mark_create_not_known () =
  let w = one () in
  no_break "the create done, not known" w [ Fail_next (0, Create, Not_known_done); Turn_start 0 ];
  let r = root_id w 0 in
  Alcotest.(check bool) "the volume there, no turn" true (Id.Map.mem r w.W.volumes && Id.Set.is_empty w.W.turn);
  Alcotest.(check bool) "the mark clean at 1" true (match W.mark w 0 with Some s -> s.turn = 1 && not (Hosted.dirty s) | None -> false);
  Alcotest.(check bool) "not collectable, its member open" false (N.collectable (W.slot_obs ~me:0 ~markless:N.no_markless w r ~status:(W.status ~me:0 w r)));
  no_break "the first prompt" w [ Turn_start 0 ];
  Alcotest.(check bool) "dirty at 2" true (match W.mark w 0 with Some s -> s.turn = 2 && Hosted.dirty s | None -> false);
  no_break "done" w [ Commit (0, 0); Turn_end 0; Complete 0 ];
  settles "P1" w ~rounds:3

(* A real loss (F7, made by hand here: the world draws none): the mark
   dirty with work, the volume gone. Lost is said once; the next start's
   make writes no first mark (the root has one), and its create goes
   ahead: the new, empty volume reads dirty (the mark as it was, then the
   prompt's Turn) and is compared at the next pass. *)
let test_real_loss_no_first_mark () =
  let w = one () in
  no_break "worked" w [ Turn_start 0; Commit (0, 0); Turn_end 0 ];
  let r = root_id w 0 in
  let turn_before = match W.mark w 0 with Some s -> s.turn | None -> Alcotest.fail "a mark" in
  w.W.volumes <- Id.Map.remove r w.W.volumes;
  w.W.sandbox <- Id.Map.remove r w.W.sandbox;
  no_break "a pass" w [ Pass 0 ];
  let lost () = Hosted.Told.mem (Lost None) (State.get w.W.state r).hosted.told in
  Alcotest.(check bool) "lost, said" true (lost ());
  no_break "another pass, then the next start" w [ Pass 0; Turn_start 0 ];
  Alcotest.(check bool) "made again" true (Id.Map.mem r w.W.volumes);
  Alcotest.(check (option int)) "no first mark: only the prompt's Turn" (Some (turn_before + 1)) (Option.map (fun (s : Hosted.slot) -> s.turn) (W.mark w 0));
  Alcotest.(check bool) "  dirty" true (match W.mark w 0 with Some s -> Hosted.dirty s | None -> false)

(* (a): the pin written, a stop before the turn: pinned, no turn, nothing
   lost; the next start goes. *)
let test_pin_then_stop () =
  let w = W.make [ (0, [ 0 ]) ] in
  ignore (W.write w 0 (W.task w 0) [ Set_pin { expected = None; next = Some (root_id w 0) } ]);
  Alcotest.(check bool) "no turn" false (Id.Set.mem (root_id w 0) w.W.turn);
  no_break "the next start" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0 ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* R4, a stray since S2 (kx0m7ttm): m pinned to R1 and pushed from
   there; an agent in R2 commits on m's branch (F4). A stray of R2's
   volume: said once on R2's root, R2 clean and its sandbox released, its
   volume kept; m judged at its pin as usual. A person deletes that
   branch (an attach: a turn, so read again): taken back, and R2 (done
   with m) collected. *)
let test_pinned_elsewhere () =
  let w = W.make ~pins:[ (1, 0) ] [ (0, []); (0, [ 0 ]) ] in
  no_break "m worked in R1, done" w [ Turn_start 1; Commit (1, 1); Turn_end 1; Complete 1; Pass 0; Pass 0 ];
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 1));
  no_break "a stray commit in R2" w [ Turn_start 2; Stray_commit (2, 1); Turn_end 2; Pass 0; Pass 0; Pass 0 ];
  let r2 = root_id w 1 and m = W.task w 1 in
  let said () = Hosted.Told.mem (Stray m) (State.get w.W.state r2).hosted.told in
  Alcotest.(check bool) "R2's volume kept" true (Id.Map.mem r2 w.W.volumes);
  Alcotest.(check bool) "said on R2's root" true (said ());
  Alcotest.(check bool) "  nothing said on m" true (Hosted.Told.elements (State.get w.W.state m).hosted.told |> List.for_all (function Hosted.Told.Stray _ -> false | _ -> true));
  Alcotest.(check bool) "R2 clean" false (match W.mark w 1 with Some s -> Hosted.dirty s | None -> true);
  Alcotest.(check bool) "R2's sandbox released" true (Id.Map.find_opt r2 w.W.sandbox <> Some W.Live);
  Alcotest.(check bool) "m still at the forge, judged at its pin" true (is_at (W.work w 1));
  no_break "a person deletes it" w [ Delete_stray; Pass 0; Pass 0 ];
  Alcotest.(check bool) "gone: taken back" false (said ());
  Alcotest.(check int) "  counted" 1 w.W.strays_taken_back;
  Alcotest.(check bool) "R2's volume collected (R2 done with m)" false (Id.Map.mem r2 w.W.volumes);
  Alcotest.(check bool) "still at the forge" true (is_at (W.work w 1))

(* A stray's volume reset (coalesce-e8 on 0c18105): its Collected takes
   R2's stray mark with the volume, at once; a later stray of m in R2's
   next volume is said again. *)
let test_stray_reset () =
  let w = W.make ~pins:[ (1, 0) ] [ (0, []); (0, [ 0 ]) ] in
  no_break "m worked in R1, done" w [ Turn_start 1; Commit (1, 1); Turn_end 1; Complete 1; Pass 0; Pass 0 ];
  let r2 = root_id w 1 and m = W.task w 1 in
  let said () = Hosted.Told.mem (Stray m) (State.get w.W.state r2).hosted.told in
  no_break "a stray commit in R2" w [ Turn_start 2; Stray_commit (2, 1); Turn_end 2; Pass 0; Pass 0 ];
  Alcotest.(check bool) "said" true (said ());
  no_break "R2 reset" w [ Reset 2 ];
  Alcotest.(check bool) "the volume gone" false (Id.Map.mem r2 w.W.volumes);
  Alcotest.(check bool) "  and its stray's mark with it" false (said ());
  no_break "m strays into R2's next volume" w [ Turn_start 2; Stray_commit (2, 1); Turn_end 2; Pass 0; Pass 0 ];
  Alcotest.(check bool) "said again" true (said ())

(* S1 (kx0m7ttm): m pinned to R1 and pushed from there; an agent in R2
   checks out m's pushed branch to read it, no commit of its own: a copy,
   no hold. m is judged at its pin as usual: a later turn's commit there
   is exported. R2's volume does not wait on m: the copy is reachable
   from m's branch as the mirror fetched it, and R2's volume is collected with it. *)
let test_copy_elsewhere () =
  let w = W.make ~pins:[ (1, 0) ] [ (0, []); (0, [ 0 ]) ] in
  no_break "m worked in R1, done" w [ Turn_start 1; Commit (1, 1); Turn_end 1; Complete 1; Pass 0; Pass 0 ];
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 1));
  let r2 = root_id w 1 and m = W.task w 1 in
  let in_r2 () = match Id.Map.find_opt r2 w.W.volumes with Some v -> Id.Map.mem m v.branches | None -> false in
  no_break "a checkout in R2" w [ Turn_start 2; Checkout (2, 1) ];
  Alcotest.(check bool) "the copy in R2's volume" true (in_r2 ());
  no_break "the turn ends" w [ Turn_end 2; Pass 0 ];
  Alcotest.(check bool) "no stray, nothing said" false (Hosted.Told.mem (Stray m) (State.get w.W.state r2).hosted.told);
  Alcotest.(check bool) "R2's volume collected (R2 done with, the copy no occupant)" false (Id.Map.mem r2 w.W.volumes);
  Alcotest.(check bool) "  R2's mark records no m" false
    (match (State.get w.W.state r2).hosted.slot with Some { occupants = Some { tasks; _ }; _ } -> Id.Set.mem m tasks | _ -> false);
  let before = W.work w 1 in
  no_break "another commit in R1" w [ Turn_start 1; Commit (1, 1); Turn_end 1; Pass 0; Pass 0 ];
  Alcotest.(check bool) "exported again from its pin" true (is_at (W.work w 1) && W.work w 1 <> before)

(* S1 against the ref, not the head (coalesce-e8 on d0ec638): the same
   checkout, then m's branch deleted at the forge (the fetch prunes it,
   the head's objects outliving it): no copy any more, a stray (S2), said
   on R2's root, R2's volume kept. *)
let test_copy_ref_gone () =
  let w = W.make ~pins:[ (1, 0) ] [ (0, []); (0, [ 0 ]) ] in
  no_break "m worked in R1, done" w [ Turn_start 1; Commit (1, 1); Turn_end 1; Complete 1; Pass 0; Pass 0 ];
  let r2 = root_id w 1 and m = W.task w 1 in
  no_break "a checkout in R2, then m's branch deleted at the forge" w [ Turn_start 2; Checkout (2, 1); Forge_delete 1; Turn_end 2; Pass 0; Pass 0 ];
  Alcotest.(check bool) "a stray, said" true (Hosted.Told.mem (Stray m) (State.get w.W.state r2).hosted.told);
  Alcotest.(check bool) "R2's volume kept" true (Id.Map.mem r2 w.W.volumes)

(* The review of d2a48e1's deep runs. D1: a reassign in the middle of
   agent-a's pass, then the says of its stale comparison: dropped with it
   (its Occupants stale), not refused. D2: a second start of the same
   task's session after a reassign, by its new owner's host now. *)
let test_d1 () =
  let w = W.make ~pins:[ (0, 0) ] [ (1, [ 0; 1 ]) ] in
  no_break "D1" w [ Turn_start 0; Complete 1; Turn_end 0; During_pass (0, 2, [ Reassign (0, 1) ]); Pass 0 ];
  settles "P1" w ~rounds:4

(* The same, by a reassign that takes the host's right away mid-pass
   (a deep run of this commit's own, seed 791575678). *)
let test_d1b () =
  let w = W.make ~pins:[ (2, 0) ] [ (0, []); (0, [ 0; 1 ]) ] in
  no_break "D1b" w [ Turn_start 0; During_pass (1, 5, [ Reassign (2, 0) ]); Turn_end 0; Complete 0; Pass 1 ];
  settles "P1" w ~rounds:4

let test_d2 () =
  let w = W.make [ (1, [ 1; 0; 0 ]) ] in
  no_break "D2" w [ Turn_start 0; Commit (0, 0); Complete 0; Reassign (3, 0); Turn_start 0; Commit (0, 0) ];
  settles "P1" w ~rounds:4

(* ---------- Moves in the generated runs (commit 4) ---------- *)

(* A member commits, then is moved out of the tree: its pin keeps it. *)
let test_move () =
  let w = W.make [ (0, [ 0 ]); (0, []) ] in
  no_break "worked, moved out, done" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Move (0, Some 1); Complete 0 ];
  settles "P1" w ~rounds:4;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* A move after a clean comparison, the sandbox down: the volume's
   occupants are on its mark, and the moved task, done, is exported from
   the kept volume. *)
let test_move_after_clean () =
  let w = W.make [ (0, [ 0; 0 ]); (0, []) ] in
  no_break "worked, compared clean while open, the sandbox down" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Pass 0; Pass 0 ];
  Alcotest.(check bool) "clean" true (match W.mark w 0 with Some s -> not (Hosted.dirty s) | None -> false);
  no_break "moved out, done" w [ Move (0, Some 2); Complete 0 ];
  settles "P1" w ~rounds:4;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* A parent closed while its child has work: m1 under m0, m1 done with
   commits, m0 done by it; m1 climbs through closed ones to R. *)
let test_parent_closed () =
  let w = W.make [ (0, [ 0; 0 ]) ] in
  no_break "m1 under m0, worked, done" w [ Move (1, Some 0); Turn_start 1; Commit (1, 1); Turn_end 1; Complete 1 ];
  settles "P1" w ~rounds:4;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 1))

(* T1 of the review of c9861df: a turn number reused after a collection.
   One host and an earlier run of it: m, worked, done, exported, the mark
   still dirty at turn 1 (a stop). A pass reads it (m Same) and its mark's
   writes are late (Stall, F2); a later pass compares and collects; m is
   reopened, a turn starts in R and commits, m is done again; then the
   late Occupants and Compared at turn 1 arrive. With the mark dropped at
   Collected (before the fix) the new turn was turn 1 again, they were
   taken, and the new commit went with the volume. *)
let test_turn_reused () =
  let run = [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Stop_after (0, 9); Pass 0; Stall 0; Pass 0; Pass 0;
              Reopen 0; Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Arrive 0; Pass 0; Pass 0 ] in
  let w = W.make [ (0, [ 0 ]) ] in
  no_break "the late writes after a collection and a new turn" w run;
  settles "P1" w ~rounds:4;
  let module V = World (struct include Real let turn_restarts = true end) in
  let lost = match V.run (V.make [ (0, [ 0 ]) ]) run with () -> false | exception Broken m -> String.starts_with ~prefix:"S1" m in
  Alcotest.(check bool) "with the turn restarting at 1: lost" true lost

let () =
  Alcotest.run "coalesce.world"
    [
      ( "required runs",
        [ Alcotest.test_case "a turn, a commit, done" `Quick test_basic;
          Alcotest.test_case "a turn during the comparison (R1)" `Quick test_turn_during_comparison;
          Alcotest.test_case "a comparison mid-turn" `Quick test_compare_mid_turn;
          Alcotest.test_case "two owners, interleaved (R2)" `Quick test_two_owners;
          Alcotest.test_case "an own member done after the slot was released" `Quick test_own_member_done_since;
          Alcotest.test_case "released once told (R1)" `Quick test_released_once_told;
          Alcotest.test_case "lost, no volume (L1, seed 659808004)" `Quick test_lost_no_volume;
          Alcotest.test_case "lost, an empty volume read (L1)" `Quick test_lost_empty_volume;
          Alcotest.test_case "not lost: kept ahead, or under another's push (wjpjt1p1)" `Quick test_not_lost;
          Alcotest.test_case "a reset's give-up refused, still under way" `Quick test_reset_give_up_failing;
          Alcotest.test_case "a push landed, its record lost, then a reset (W-5)" `Quick test_push_landed_record_lost;
          Alcotest.test_case "the mirror lost while waiting" `Quick test_mirror_lost;
          Alcotest.test_case "owner changes" `Quick test_owner_change;
          Alcotest.test_case "reopened with new work (R7)" `Quick test_reopen;
          Alcotest.test_case "a push done, not known (X3)" `Quick test_push_not_known;
          Alcotest.test_case "merged, more work, the branch deleted (P-2)" `Quick test_merged_then_more ] );
      ( "the collection (1a)",
        [ Alcotest.test_case "a turn at every step of the collecting pass" `Quick test_collect_race;
          Alcotest.test_case "a suspend, the sandbox reset meanwhile (wfphqex5)" `Quick test_suspend_reset;
          Alcotest.test_case "a reset at every step of the collecting pass (5p984qpk)" `Quick test_collect_reset;
          Alcotest.test_case "the forge read only with a reader (3czxy4ty)" `Quick test_forge_readers;
          Alcotest.test_case "two hosts on one slot: the hand-off, its maker collects" `Quick test_two_hosts_collect;
          Alcotest.test_case "released out of its maker's scope (SH-1 by records)" `Quick test_released_out_of_scope;
          Alcotest.test_case "a stop at every step, finished" `Quick test_collect_stopped;
          Alcotest.test_case "the export stopped at every step" `Quick test_export_stopped;
          Alcotest.test_case "the finish with a fetch not known" `Quick test_collect_fetch_not_known ] );
      ( "open members compared (2a)",
        [ Alcotest.test_case "reopened, compared while open, completed" `Quick test_reopen_compared;
          Alcotest.test_case "a cancelled member, its tip moved" `Quick test_cancelled_moved;
          Alcotest.test_case "sent back, a turn commits, submitted again" `Quick test_sent_back;
          Alcotest.test_case "sent back, submitted again unchanged" `Quick test_resubmitted_unchanged;
          Alcotest.test_case "in review, its pushed head gone from the forge" `Quick test_forge_gone_in_review;
          Alcotest.test_case "the watch over a branch another moved (71mfyedm)" `Quick test_branch_watch;
          Alcotest.test_case "merged with another's commit on top (vysgc915)" `Quick test_merged_over ] );
      ( "occupants and the pin (1a, 2a, 3a)",
        [ Alcotest.test_case "seed 346: reassigned after its commit" `Quick test_seed_346;
          Alcotest.test_case "another's occupant found through the mark" `Quick test_found_through_the_mark;
          Alcotest.test_case "the cross case (P2)" `Quick test_cross;
          Alcotest.test_case "occupancy before the pin (P3)" `Quick test_occupancy_before_the_pin;
          Alcotest.test_case "a first prompt by occupancy, between passes" `Quick test_first_prompt_by_occupancy;
          Alcotest.test_case "a markless volume seen: guarded, said once (A-row)" `Quick test_markless_seen;
          Alcotest.test_case "a markless volume: not lost (L1's guard)" `Quick test_markless_not_lost;
          Alcotest.test_case "maybe markless (a failed listing): guarded, not said" `Quick test_markless_maybe;
          Alcotest.test_case "the first mark, its create refused (7b2a)" `Quick test_first_mark_create_refused;
          Alcotest.test_case "the first mark, its create not known (7b2a)" `Quick test_first_mark_create_not_known;
          Alcotest.test_case "a real loss: no first mark, said once (7b2a)" `Quick test_real_loss_no_first_mark;
          Alcotest.test_case "the pin, then a stop before the turn" `Quick test_pin_then_stop;
          Alcotest.test_case "pinned elsewhere: a stray, kept (R4, S2)" `Quick test_pinned_elsewhere;
          Alcotest.test_case "a copy elsewhere: no hold (S1)" `Quick test_copy_elsewhere;
          Alcotest.test_case "a stray's volume reset: its mark gone (S2)" `Quick test_stray_reset;
          Alcotest.test_case "a copy whose ref is gone: a stray (S1, S2)" `Quick test_copy_ref_gone;
          Alcotest.test_case "D1: says of a stale comparison" `Quick test_d1;
          Alcotest.test_case "D1b: a right taken away mid-pass" `Quick test_d1b;
          Alcotest.test_case "D2: a reassign, the next start" `Quick test_d2 ] );
      ( "moves (commit 4)",
        [ Alcotest.test_case "a member moved out after its commit" `Quick test_move;
          Alcotest.test_case "a move after a clean comparison, the sandbox down" `Quick test_move_after_clean;
          Alcotest.test_case "a parent closed while its child has work" `Quick test_parent_closed;
          Alcotest.test_case "the turn not reused after a collection (T1)" `Quick test_turn_reused ] );
    ]
