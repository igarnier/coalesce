(* The world model's required runs (sgqj9d7n; plan note 3c7621c8), each a
   fixed run. Task indices are the world's (roots without members are
   tasks themselves; else their members, in order). *)

open Coalesce_core
open World
module W = World (Real)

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
  no_break "a turn, a commit, done, passes" w [ Turn_start (0, 0); Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Pass 0 ];
  Alcotest.(check string) "at the forge" "at_forge" (show_work (W.work w 0));
  settles "P1" w ~rounds:3

(* R1: a turn starts and commits after the status read, before the mark's
   write: the slot stays dirty, and the commit is not lost. *)
let test_turn_during_comparison () =
  let w = one () in
  no_break "status read, then a turn and a commit, then the mark" w
    [ Turn_start (0, 0); Commit (0, 0); Turn_end 0; Complete 0;
      During_pass (0, 3, Turn_start (0, 0)); During_pass (0, 3, Commit (0, 0)); Pass 0 ];
  (match W.mark w 0 with
  | Some s -> Alcotest.(check bool) "dirty after it" true (Hosted.dirty s)
  | None -> Alcotest.fail "no mark");
  no_break "the turn ends, passes" w [ Turn_end 0; Pass 0; Pass 0 ];
  settles "P1" w ~rounds:3

(* A comparison between a turn's start and its last commit. *)
let test_compare_mid_turn () =
  let w = one () in
  no_break "mid-turn" w [ Turn_start (0, 0); Commit (0, 0); Complete 0; Pass 0; Commit (0, 0); Pass 0; Turn_end 0; Pass 0 ];
  settles "P1" w ~rounds:3

(* A two-owner slot: agent-b's member under agent-a's root, both hosts
   interleaved, commits on both in each one's turn. *)
let test_two_owners () =
  let w = W.make [ (0, [ 0; 1 ]) ] in
  no_break "two owners" w
    [ Turn_start (0, 0); Commit (0, 0); Commit (0, 1); Turn_end 0; Complete 0; Complete 1; Pass 0; Pass 1;
      Turn_start (0, 1); Commit (0, 1); Turn_end 0; Pass 1; Pass 0 ];
  settles "P1" w ~rounds:4

(* The mirror lost while waiting: the push refused, the mirror lost, then
   P1 ends at the forge. *)
let test_mirror_lost () =
  let w = one () in
  no_break "waiting, the mirror lost" w
    [ Turn_start (0, 0); Commit (0, 0); Turn_end 0; Complete 0; Fail_next (0, Push, Refused); Pass 0 ];
  Alcotest.(check string) "waiting" "waiting" (show_work (W.work w 0));
  no_break "lost" w [ Lose_mirror ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* No mark at the start (the switch): the values wiped with a volume
   kept; the slot is compared before anything is collected (C1). *)
let test_no_mark () =
  let w = one () in
  no_break "exported" w [ Turn_start (0, 0); Commit (0, 0); Turn_end 0; Complete 0; Pass 0 ];
  W.wipe w;
  no_break "after the switch" w [ Pass 0 ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "re-derived: at the forge" true (is_at (W.work w 0))

(* Owner changes: of a member, and of the root. *)
let test_owner_change () =
  let w = W.make [ (0, [ 0; 0 ]) ] in
  no_break "a member reassigned with work" w
    [ Turn_start (0, 0); Commit (0, 1); Turn_end 0; Reassign (1, 1); Pass 0; Pass 1; Complete 1; Pass 1; Pass 0 ];
  let w = W.make [ (0, [ 0 ]) ] in
  no_break "the root reassigned" w [ Turn_start (0, 0); Commit (0, 0); Turn_end 0; Complete 0; Reassign (0, 1); Pass 0; Pass 1 ];
  settles "P1" w ~rounds:3

(* R7: done, exported, the forge at its head, reopened, a turn commits on
   it, passes: nothing collected while its work is only in the volume. *)
let test_reopen () =
  let w = one () in
  no_break "reopened with new work" w
    [ Turn_start (0, 0); Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Reopen 0; Turn_start (0, 0); Commit (0, 0); Turn_end 0; Pass 0; Pass 0 ];
  Alcotest.(check bool) "its volume kept" true (Coalesce_core.Id.Map.cardinal w.W.volumes = 1)

(* X3's push done and not known: recorded at the next pass, not exported twice. *)
let test_push_not_known () =
  let w = one () in
  no_break "the push done, not known" w
    [ Turn_start (0, 0); Commit (0, 0); Turn_end 0; Complete 0; Fail_next (0, Push, Not_known_done); Pass 0 ];
  settles "P1" w ~rounds:3;
  Alcotest.(check bool) "at the forge" true (is_at (W.work w 0))

(* P-2's case: merged at one head, more work exported and pushed, the
   branch then deleted by a person: the new head is in neither the forge
   nor the base, so nothing may be collected. *)
let test_merged_then_more () =
  let w = one () in
  no_break "merged, more work, deleted" w
    [ Turn_start (0, 0); Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Merge_and_delete 0; Reopen 0;
      Turn_start (0, 0); Commit (0, 0); Turn_end 0; Complete 0; Pass 0; Forge_delete 0; Pass 0; Pass 0 ]

let () =
  Alcotest.run "coalesce.world"
    [
      ( "required runs",
        [ Alcotest.test_case "a turn, a commit, done" `Quick test_basic;
          Alcotest.test_case "a turn during the comparison (R1)" `Quick test_turn_during_comparison;
          Alcotest.test_case "a comparison mid-turn" `Quick test_compare_mid_turn;
          Alcotest.test_case "two owners, interleaved (R2)" `Quick test_two_owners;
          Alcotest.test_case "the mirror lost while waiting" `Quick test_mirror_lost;
          Alcotest.test_case "no mark at the start" `Quick test_no_mark;
          Alcotest.test_case "owner changes" `Quick test_owner_change;
          Alcotest.test_case "reopened with new work (R7)" `Quick test_reopen;
          Alcotest.test_case "a push done, not known (X3)" `Quick test_push_not_known;
          Alcotest.test_case "merged, more work, the branch deleted (P-2)" `Quick test_merged_then_more ] );
    ]
