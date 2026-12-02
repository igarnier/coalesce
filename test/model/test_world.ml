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

(* A two-owner slot: agent-b's member under agent-a's root, pinned to it
   (by today's rule another owner's task is otherwise its own slot), both
   hosts interleaved, commits on both in each one's turn. *)
(* Seed 39 of the review of the world change (W1): a slot dirty only
   because its own member is held by the unswept hold on another root.
   Releasing it then (as for another owner's member) and never sweeping it
   again left it dirty for good: P1. An unswept hold is not what waits on
   others; the slot is kept, compared again once swept, settled. *)
(* The deep run's seed 424650503: a stopped reset given up, its write
   failing: still under way, given up again by the fair suffix. *)
let test_reset_give_up_failing () =
  let w = W.make [ (0, []) ] in
  no_break "stopped, done, the give-up refused" w [ Turn_start 0; Reset_stopped 0; Complete 0; Fail_next (0, Value, Refused); Reset_refused 0 ];
  settles "P1" w ~rounds:4

(* The deep run's seed 205163449: agent-b's root released for agent-a's
   member while its own task was held by the unswept hold on agent-b's
   other root, which says nothing there. Once that root was read the hold
   lifted, but nothing the record held had changed: never read again.
   Kept while an unswept hold stands, and the unswept slots in the record. *)
let test_released_while_unswept () =
  let w = W.make ~pins:[ (0, 0) ] [ (1, [ 0; 0 ]); (1, []) ] in
  no_break "released while unswept" w
    [ Cancel 1; During_pass (0, 1, [ Commit (0, 0); Turn_start 2 ]); Turn_start 3; Pass 0; Complete 0; Wipe; During_pass (1, 1, [ Turn_start 3 ]); Pass 1 ];
  settles "P1" w ~rounds:3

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

let test_seed39 () =
  let w = W.make [ (0, []); (0, []) ] in
  no_break "seed 39" w [ During_pass (0, 1, [ Turn_start 1 ]); Pass 0; Turn_start 0; Complete 0; Wipe ];
  settles "P1" w ~rounds:4

(* The deep run's seed 326627177: agent-a's root pinned to agent-b's,
   its sandbox made there by agent-a's host, released for agent-b's root
   (waiting on others), then agent-a's task done. The sweep's record held
   only the members waiting on others, so the done task went unseen and
   the slot was never swept again. Every member is in the record now. *)
let test_own_member_done_since () =
  let w = W.make ~pins:[ (3, 0) ] [ (1, []); (0, []) ] in
  no_break "worked, released, then done" w [ Turn_start 1; Complete 0; Turn_end 0; Pass 0; Complete 3 ];
  settles "P1" w ~rounds:4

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

(* No mark at the start (the switch): the values wiped with a volume
   kept; the slot is compared before anything is collected (C1). *)
let test_no_mark () =
  let w = one () in
  no_break "exported" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Pass 0 ];
  W.wipe w;
  no_break "after the switch" w [ Pass 0 ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "re-derived: at the forge" true (is_at (W.work w 0))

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

(* Two hosts on one slot: B's member pinned to A's root, B's host made the
   sandbox. Before a0eb41a's listing, either host collected it, and the
   run checked a second host's start refused while the first collected.
   Now only the maker reads it, and A's root, another owner's member to B,
   is settled only by A's host, which cannot read it: neither collects.
   The world's hand-off gap (coalesce-61 on 97c4e3b1): counted, the volume
   kept. The two-host race comes back with the hand-off (a condition of
   3.1); the one-host race is test_collect_race's. *)
let test_two_hosts_collect () =
  let w = W.make ~pins:[ (0, 0) ] [ (0, [ 1 ]) ] in
  no_break "B's turn in A's root, both done, passes" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0; Complete 1; Pass 1; Pass 0; Pass 1; Pass 0 ];
  Alcotest.(check bool) "the volume kept" true (not (collected w));
  settles "P1 (the world's gap)" w ~rounds:4;
  Alcotest.(check bool) "kept still" true (not (collected w));
  Alcotest.(check bool) "A's root in the world's hand-off gap" true (Coalesce_core.Id.Set.mem (W.task w 1) w.W.handoff)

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
    (match t.hosted.work with At_forge { head; _ } -> Hosted.Told.mem (Forge_outcome head) t.hosted.told | _ -> false);
  Alcotest.(check bool) "the round not recorded" true (round_of w 0 <> t.round)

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
let told_unswept w i = Hosted.Told.mem (Start_held N.unswept_kind) (State.get w.W.state (W.task w i)).hosted.told

(* Seed 346: a member commits, then is reassigned, its own slot by today's
   rule: its pin (written at its first prompt) keeps it, and the occupants
   would. *)
let test_seed_346 () =
  let w = W.make [ (1, [ 0; 1; 1 ]) ] in
  no_break "seed 346" w
    [ During_pass (0, 1, [ Reassign (2, 0) ]); Turn_start 1; Commit (1, 2); Complete 1; During_pass (0, 1, [ Complete 0 ]); Pass 0; Complete 2 ];
  settles "P1" w ~rounds:4

(* R1 of the review of ba335cde: C under R (agent-a's), worked in R,
   reassigned to agent-b, done and unpushed, then the switch. By today's rule C
   is agent-b's own slot; only R's volume knows it. R's comparison records
   it (Occupants, R dirty); agent-b's host finds it through the mark, pins
   it to R, compares R and exports it. *)
let test_found_through_the_mark () =
  let w = W.make [ (0, [ 0 ]) ] in
  no_break "worked, done, reassigned" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Reassign (0, 1); Complete 0 ];
  Alcotest.(check bool) "agent-b's" true (Handle.equal (State.get w.W.state (W.task w 0)).owner w.W.principals.(1));
  W.wipe w;
  no_break "agent-a's pass" w [ Pass 0 ];
  Alcotest.(check bool) "recorded on R's mark" true
    (match W.mark w 0 with Some { occupants = Some { tasks; _ }; _ } -> Id.Set.mem (W.task w 0) tasks | _ -> false);
  no_break "agent-b's pass" w [ Pass 1 ];
  Alcotest.(check bool) "pinned to R" true (pin_of w 0 = Some (root_id w 0));
  settles "P1" w ~rounds:4;
  (* agent-a's host made R's sandbox: agent-b's cannot read it (a0eb41a),
     and the hand-off that would let it make its own there is not modelled
     yet: counted as the world's gap (coalesce-61 on 97c4e3b1), not
     settled. *)
  Alcotest.(check bool) "the world's hand-off gap" true (Coalesce_core.Id.Set.mem (W.task w 0) w.W.handoff)

(* P2's cross case: m1 under R1 with its branch in R2, m2 under R2 with
   its branch in R1 (pinned so, then the switch drops the pins): neither
   comparison waits on the other; each records its occupants, the pins
   follow, both are exported. *)
let test_cross () =
  let w = W.make ~pins:[ (0, 1); (1, 0) ] [ (0, [ 0 ]); (0, [ 0 ]) ] in
  no_break "each worked in the other's" w
    [ Turn_start 0; Commit (0, 0); Turn_end 0; Turn_start 1; Commit (1, 1); Turn_end 1; Complete 0; Complete 1 ];
  W.wipe w;
  settles "P1" w ~rounds:5;
  Alcotest.(check (pair bool bool)) "pinned where their work is" (true, true)
    (pin_of w 0 = Some (root_id w 1), pin_of w 1 = Some (root_id w 0));
  Alcotest.(check (pair bool bool)) "both at the forge" (true, true) (is_at (W.work w 0), is_at (W.work w 1))

(* P3: the occupants on R1 written, a stop before the pin: R2's comparison
   (its tree's slot) does not judge m, so no "nothing to push" for it. *)
let test_occupancy_before_the_pin () =
  let w = W.make ~pins:[ (1, 0) ] [ (0, []); (0, [ 0 ]) ] in
  no_break "m worked in R1" w [ Turn_start 1; Commit (1, 1); Turn_end 1; Complete 1 ];
  W.wipe w;
  let m = W.task w 1 and r1 = root_id w 0 and r2 = root_id w 1 in
  ignore (W.write w 0 r1 [ Occupants { turn = 0; occupants = Id.Set.singleton m } ]);
  Alcotest.(check bool) "no pin yet" true (pin_of w 1 = None);
  let so = W.slot_obs ~unswept:Id.Set.empty w r2 ~status:(W.status w r2) in
  Alcotest.(check bool) "not R2's member" false (Id.Map.mem m so.members);
  Alcotest.(check bool) "R2's comparison writes nothing for it" true
    (List.for_all (fun (id, _) -> not (Id.equal id m)) (N.comparison ~me:w.W.principals.(0) so).updates);
  settles "P1" w ~rounds:5;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 1))

(* A session started between two passes, its task recorded on one mark
   and not pinned yet ((b) runs at a pass): its first prompt pins it there
   and its turn goes there, not to its tree's root. *)
let test_first_prompt_by_occupancy () =
  let w = W.make ~pins:[ (1, 0) ] [ (0, []); (0, [ 0 ]) ] in
  no_break "m worked in R1" w [ Turn_start 1; Commit (1, 1); Turn_end 1; Complete 1 ];
  W.wipe w;
  let m = W.task w 1 and r1 = root_id w 0 in
  ignore (W.write w 0 r1 [ Occupants { turn = 0; occupants = Id.Set.singleton m } ]);
  no_break "reopened, a first prompt" w [ Reopen 1; Turn_start 1 ];
  Alcotest.(check bool) "pinned to R1" true (pin_of w 1 = Some r1);
  Alcotest.(check bool) "the turn in R1" true (Id.Set.mem r1 w.W.turn && not (Id.Set.mem (root_id w 1) w.W.turn));
  no_break "a commit, done" w [ Commit (1, 1); Turn_end 1; Complete 1 ];
  settles "P1" w ~rounds:5;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 1))

(* The second root's first prompt is not held by the first root's running
   turn (R1 of the review of 34d2864): a fresh slot is not unswept. *)
let test_fresh_slot_not_unswept () =
  let w = W.make [ (0, []); (0, []) ] in
  no_break "a turn in the first" w [ Turn_start 0; Commit (0, 0) ];
  no_break "the second's first prompt" w [ Turn_start 1 ];
  Alcotest.(check bool) "its turn runs" true (Id.Set.mem (root_id w 1) w.W.turn);
  Alcotest.(check bool) "nothing said" false (told_unswept w 1)

(* The hold after a switch: an unpinned task's first prompt held while a
   kept volume is unswept, said once; the volume read, the hold lifts, the
   mark is taken back, and the prompt goes. *)
let test_unswept_hold () =
  let w = W.make [ (0, [ 0 ]); (0, []) ] in
  no_break "work in R1, kept" w [ Turn_start 0; Commit (0, 0); Turn_end 0 ];
  W.wipe w;
  no_break "a first prompt in the other" w [ Turn_start 1 ];
  Alcotest.(check bool) "held: no turn" false (Id.Set.mem (root_id w 1) w.W.turn);
  Alcotest.(check bool) "said" true (told_unswept w 1);
  no_break "R1 read, then the prompt again" w [ Pass 0; Pass 0; Turn_start 1 ];
  Alcotest.(check bool) "taken back" false (told_unswept w 1);
  Alcotest.(check bool) "its turn runs" true (Id.Set.mem (root_id w 1) w.W.turn);
  settles "P1" w ~rounds:4

(* (a): the pin written, a stop before the turn: pinned, no turn, nothing
   lost; the next start goes. *)
let test_pin_then_stop () =
  let w = W.make [ (0, [ 0 ]) ] in
  ignore (W.write w 0 (W.task w 0) [ Set_pin (Some (root_id w 0)) ]);
  Alcotest.(check bool) "no turn" false (Id.Set.mem (root_id w 0) w.W.turn);
  no_break "the next start" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0 ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* Another owner's task under agent-a's root, its own slot by today's
   rule, worked there, then the switch: its slot (not a tree root, not
   pinned to) takes a mark, is compared, swept and collected. *)
let test_own_slot_after_switch () =
  let w = W.make [ (0, [ 1 ]) ] in
  no_break "agent-b's own slot" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Complete 0 ];
  Alcotest.(check bool) "its own slot" true (Id.equal (W.root_of w (W.task w 0)) (W.task w 0));
  W.wipe w;
  settles "P1" w ~rounds:4;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0));
  Alcotest.(check bool) "its volume collected" false (Id.Map.mem (W.task w 0) w.W.volumes)

(* R4's fail-safe: m pinned to R1 and pushed from there; an agent in R2
   commits on m's branch (F4). R2 holds an occupant pinned elsewhere:
   held, said once, R2 dirty, its volume kept; a person deletes that
   branch in R2's volume, and R2 (done with m) is collected. *)
let test_pinned_elsewhere () =
  let w = W.make ~pins:[ (1, 0) ] [ (0, []); (0, [ 0 ]) ] in
  no_break "m worked in R1, done" w [ Turn_start 1; Commit (1, 1); Turn_end 1; Complete 1; Pass 0; Pass 0 ];
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 1));
  no_break "a stray commit in R2" w [ Turn_start 2; Stray_commit (2, 1); Turn_end 2; Pass 0; Pass 0; Pass 0 ];
  let r2 = root_id w 1 and m = W.task w 1 in
  Alcotest.(check bool) "R2's volume kept" true (Id.Map.mem r2 w.W.volumes);
  Alcotest.(check bool) "R2 dirty" true (match W.mark w 1 with Some s -> Hosted.dirty s | None -> true);
  Alcotest.(check bool) "said once" true
    (List.exists (function Hosted.Told.Unsettled_member _ -> true | _ -> false) (Hosted.Told.elements (State.get w.W.state m).hosted.told));
  no_break "a person deletes it" w [ Delete_branch (2, 1); Pass 0; Pass 0 ];
  Alcotest.(check bool) "R2's volume collected (R2 done with m)" false (Id.Map.mem r2 w.W.volumes);
  Alcotest.(check bool) "still at the forge" true (is_at (W.work w 1))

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

(* Seed 2771: R0 (agent-a's) pinned to agent-b's R1 and worked there; the
   switch; its first prompt again, R1 outside agent-a's scope (no mark,
   another's): pinned to itself, a fresh turn. agent-b's host records R0
   in R1, held (pinned elsewhere) and said: kept, waiting on a person
   (1.4's fail-safe, the switch's count), no commit lost. *)
let test_held_outside_scope () =
  let w = W.make ~pins:[ (0, 1) ] [ (0, []); (1, []) ] in
  no_break "seed 2771" w [ Turn_start 0; Commit (0, 0); Complete 0; Commit (0, 0); Turn_end 0 ];
  W.wipe w;
  no_break "the first prompt again, then passes" w [ Turn_start 0; Turn_end 0; Pass 1; Pass 1; Pass 0 ];
  Alcotest.(check bool) "R1's volume kept" true (Id.Map.mem (root_id w 1) w.W.volumes);
  (* agent-a's host made R1's sandbox; after the switch R1's owner's host
     cannot read it and agent-a's no longer looks: nothing says it. The
     world's hand-off gap (coalesce-61 on 97c4e3b1), counted. *)
  settles "P1 (the world's gap)" w ~rounds:4;
  Alcotest.(check bool) "the world's hand-off gap" true (Coalesce_core.Id.Set.mem (W.task w 0) w.W.handoff)

(* ---------- The switch and moves in the generated runs (commit 4) ---------- *)

(* A volume no rule gives (its root moved under another), the switch, and
   the listing failing at a first prompt: held for now (the scope's own
   volumes are known through the listing); then a pass reads that volume,
   and the first prompt pins the task there and turns there. *)
let test_listing_unknown_at_first_prompt () =
  let w = W.make [ (0, [ 0 ]); (0, []) ] in
  no_break "m worked in R, R moved under Q" w [ Turn_start 0; Commit (0, 0); Turn_end 0; Move (2, Some 1) ];
  let r = W.task w 2 in
  Alcotest.(check bool) "no rule gives R" false (Id.equal (W.root_of w r) r);
  W.wipe w;
  no_break "the listing fails, a first prompt" w [ Fail_next (0, Listing, Refused); Turn_start 0 ];
  Alcotest.(check bool) "held: no turn" true (Id.Set.is_empty w.W.turn);
  no_break "a pass, then the first prompt" w [ Pass 0; Turn_start 0 ];
  Alcotest.(check bool) "pinned to R" true (pin_of w 0 = Some r);
  Alcotest.(check bool) "its turn in R" true (Id.Set.mem r w.W.turn);
  no_break "done" w [ Commit (0, 0); Turn_end 0; Complete 0 ];
  settles "P1" w ~rounds:5;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* The parked variant's switch run: R1 pinned to R0, worked there, the
   switch; R0's volume holds R1's commits, its rule now elsewhere: found
   only by the first comparison, asked only because the missing mark
   reads dirty. *)
let test_switch_missing_mark () =
  let w = W.make ~pins:[ (2, 0) ] [ (0, []); (0, [ 0 ]) ] in
  no_break "R1 worked in R0's" w [ Complete 0; Turn_start 0; Commit (0, 2); Turn_end 0 ];
  W.wipe w;
  settles "P1" w ~rounds:5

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
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 1));
  W.wipe w;
  settles "P1 after the switch" w ~rounds:4

(* The review of eb6fc4f's D1 (seeds 95309081, 728773885): a Wipe inside
   a pass, and without the hold a commit lost. The pass's stale
   compare-and-sets on the turn number passed after the Wipe set the
   counter back (the mark at turn 1, the Wipe, a Turn, turn 1 again:
   its Occupants and Compared at 1 covered a turn they never saw). The
   switch is made with the hosts stopped (§6 step 4), so the generator
   draws it between passes only; here, the same runs with the switch so
   made: nothing lost, with the hold or without. *)
let no_loss name runs =
  let module V = World (struct include Real let first_prompt ~unswept:_ ~views v = match Coalesce_api.Host_needs.first_prompt ~unswept:Id.Set.empty ~views v with `Unswept _ -> `Go | x -> x end) in
  List.iter
    (fun (shape, run) ->
      no_break name (W.make shape) run;
      match V.run (V.make shape) run with
      | () -> ()
      | exception Broken m when String.starts_with ~prefix:"S1" m -> Alcotest.failf "%s, without the hold: %s" name m
      | exception Broken _ -> ())
    runs

let test_switch_between_passes () =
  no_loss "the switch between passes"
    [ ([ (1, []) ], [ Wipe; Turn_start 0; During_pass (1, 3, [ Turn_start 0 ]); Complete 0; Turn_end 0; During_collection (1, [ Commit (0, 0) ]); Pass 1 ]);
      ([ (0, []) ], [ Wipe; Turn_start 0; Commit (0, 0); Complete 0; Turn_start 0; Turn_end 0; Pass 0 ]) ]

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
          Alcotest.test_case "held unswept, not released (W1, seed 39)" `Quick test_seed39;
          Alcotest.test_case "released once told (R1)" `Quick test_released_once_told;
          Alcotest.test_case "lost, no volume (L1, seed 659808004)" `Quick test_lost_no_volume;
          Alcotest.test_case "lost, an empty volume read (L1)" `Quick test_lost_empty_volume;
          Alcotest.test_case "a reset's give-up refused, still under way" `Quick test_reset_give_up_failing;
          Alcotest.test_case "not released while an unswept hold stands" `Quick test_released_while_unswept;
          Alcotest.test_case "a push landed, its record lost, then a reset (W-5)" `Quick test_push_landed_record_lost;
          Alcotest.test_case "the mirror lost while waiting" `Quick test_mirror_lost;
          Alcotest.test_case "no mark at the start" `Quick test_no_mark;
          Alcotest.test_case "owner changes" `Quick test_owner_change;
          Alcotest.test_case "reopened with new work (R7)" `Quick test_reopen;
          Alcotest.test_case "a push done, not known (X3)" `Quick test_push_not_known;
          Alcotest.test_case "merged, more work, the branch deleted (P-2)" `Quick test_merged_then_more ] );
      ( "the collection (1a)",
        [ Alcotest.test_case "a turn at every step of the collecting pass" `Quick test_collect_race;
          Alcotest.test_case "two hosts on one slot: neither collects (the world's gap)" `Quick test_two_hosts_collect;
          Alcotest.test_case "a stop at every step, finished" `Quick test_collect_stopped;
          Alcotest.test_case "the export stopped at every step" `Quick test_export_stopped;
          Alcotest.test_case "the finish with a fetch not known" `Quick test_collect_fetch_not_known ] );
      ( "open members compared (2a)",
        [ Alcotest.test_case "reopened, compared while open, completed" `Quick test_reopen_compared;
          Alcotest.test_case "a cancelled member, its tip moved" `Quick test_cancelled_moved;
          Alcotest.test_case "sent back, a turn commits, submitted again" `Quick test_sent_back;
          Alcotest.test_case "sent back, submitted again unchanged" `Quick test_resubmitted_unchanged;
          Alcotest.test_case "in review, its pushed head gone from the forge" `Quick test_forge_gone_in_review ] );
      ( "occupants and the pin (1a, 2a, 3a)",
        [ Alcotest.test_case "seed 346: reassigned after its commit" `Quick test_seed_346;
          Alcotest.test_case "another's occupant found through the mark" `Quick test_found_through_the_mark;
          Alcotest.test_case "the cross case (P2)" `Quick test_cross;
          Alcotest.test_case "occupancy before the pin (P3)" `Quick test_occupancy_before_the_pin;
          Alcotest.test_case "a first prompt by occupancy, between passes" `Quick test_first_prompt_by_occupancy;
          Alcotest.test_case "a fresh slot is not unswept" `Quick test_fresh_slot_not_unswept;
          Alcotest.test_case "the hold after a switch" `Quick test_unswept_hold;
          Alcotest.test_case "the pin, then a stop before the turn" `Quick test_pin_then_stop;
          Alcotest.test_case "another's own slot after a switch" `Quick test_own_slot_after_switch;
          Alcotest.test_case "pinned elsewhere: held, kept (R4)" `Quick test_pinned_elsewhere;
          Alcotest.test_case "D1: says of a stale comparison" `Quick test_d1;
          Alcotest.test_case "D1b: a right taken away mid-pass" `Quick test_d1b;
          Alcotest.test_case "D2: a reassign, the next start" `Quick test_d2;
          Alcotest.test_case "held outside the scope (seed 2771)" `Quick test_held_outside_scope ] );
      ( "the switch and moves (commit 4)",
        [ Alcotest.test_case "the listing not known at a first prompt" `Quick test_listing_unknown_at_first_prompt;
          Alcotest.test_case "the switch, a missing mark read dirty" `Quick test_switch_missing_mark;
          Alcotest.test_case "a member moved out after its commit" `Quick test_move;
          Alcotest.test_case "a move after a clean comparison, the sandbox down" `Quick test_move_after_clean;
          Alcotest.test_case "a parent closed while its child has work" `Quick test_parent_closed;
          Alcotest.test_case "the switch between passes (D1 of eb6fc4f)" `Quick test_switch_between_passes;
          Alcotest.test_case "the turn not reused after a collection (T1)" `Quick test_turn_reused ] );
    ]
