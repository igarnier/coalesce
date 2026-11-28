(* The world model's generated runs (sgqj9d7n; plan note 3c7621c8): S1
   at every collection, P1 after a fair suffix; wrong variants of the
   code under test, each required to fail; counts with minimums, so that
   S1 is not passed by never collecting.

   Not checked yet: C1 and C2 over generated runs (the differential with
   and without a wipe, and nothing at the forge exported again), since
   Wipe and Move are out of the generator until question a0e14ad6 on
   g028244k is decided. Nor does the generator draw Stray_commit (F4) or
   Delete_branch (a person's, as a reset): fixed runs only.

   COALESCE_DEEP=n (the alias @model-deep, by hand) draws n runs from a
   random base, instead of the suite's fixed seeds. A failure prints its
   seed; COALESCE_SEED=that seed replays it first.

   Hedgehog gives the generators and their integrated shrinking. The
   runner is ours, a few lines over [Gen.t]: Hedgehog seeds from the
   clock and its seed cannot be printed, while the suite needs fixed
   seeds, and a failure printed with its seed and its run, pasteable. *)

open Coalesce_core
open Hedgehog
open World
module N = Coalesce_api.Host_needs

(* ---------- Generators: actions independent of the state ---------- *)

let idx = Gen.int (Range.constant 0 3)
let pidx = Gen.int (Range.constant 0 1)

let call_g = Gen.element [ Value; Mirror; Push; Status; Create; Delete; Collect; Listing; Fetch ]
let outcome_g = Gen.element [ Refused; Not_known_not_done; Not_known_done ]

let map2' f a b = Gen.map (fun (x, y) -> f x y) (Gen.pair a b)

let plain_action : action Gen.t =
  let open Gen in
  frequency
    [
      (6, map2' (fun r p -> Turn_start (r, p)) idx pidx);
      (10, map2' (fun r t -> Commit (r, t)) idx idx);
      (5, map (fun r -> Turn_end r) idx);
      (18, map (fun t -> Complete t) idx);
      (1, map2' (fun t p -> Reassign (t, p)) idx pidx);
      (1, map (fun t -> Reopen t) idx);
      (2, map (fun t -> Ask_review t) idx);
      (1, map (fun t -> Send_back t) idx);
      (1, map (fun t -> Approve t) idx);
      (1, map (fun t -> Cancel t) idx);
      (* A move out of a tree (or into another) changes the members while
         the work is still in the old volume: S1 and P1 fail, the same
         hole as Wipe's (question a0e14ad6). Out until it is decided. *)
      (0, map2' (fun t p -> Move (t, p)) idx (option idx));
      (1, map (fun t -> Give_up t) idx);
      (1, map (fun t -> Lift t) idx);
      (1, map (fun t -> Forge_push t) idx);
      (1, map (fun t -> Forge_delete t) idx);
      (1, map (fun t -> Forge_replace t) idx);
      (1, map (fun t -> Merge_and_delete t) idx);
      (10, map (fun p -> Pass p) pidx);
      (4, map2' (fun p k -> Stop_after (p, k)) pidx (int (Range.constant 1 8)));
      (8, map2' (fun p j -> Stop_in_export (p, j)) pidx (int (Range.constant 0 3)));
      (2, map2' (fun p (c, o) -> Fail_next (p, c, o)) pidx (pair call_g outcome_g));
      (1, return Lose_mirror);
      (* The switch (C1) drops the pins, and with them the members a
         volume holds: S1 fails (g028244k, question a0e14ad6, the
         occupants). Out until that is decided; its fixed run comes with
         the fix. *)
      (0, return Wipe);
    ]

let action : action Gen.t =
  Gen.frequency
    [ (12, plain_action);
      (* What falls between two steps of a pass: a turn starting and
         committing, mostly (R1). *)
      (3, Gen.map (fun ((p, k), l) -> During_pass (p, k, l))
            (Gen.pair (Gen.pair pidx (Gen.int (Range.constant 1 8)))
               (Gen.list (Range.constant 1 3)
                  (Gen.frequency [ (3, map2' (fun r p -> Turn_start (r, p)) idx pidx); (4, map2' (fun r t -> Commit (r, t)) idx idx); (2, plain_action) ]))));
      (* What falls between a collection's judgement and the collection
         (R3): a turn and its commits, mostly. *)
      (2, Gen.map (fun (p, l) -> During_collection (p, l))
            (Gen.pair pidx
               (Gen.list (Range.constant 1 3)
                  (Gen.frequency [ (3, map2' (fun r p -> Turn_start (r, p)) idx pidx); (4, map2' (fun r t -> Commit (r, t)) idx idx); (1, plain_action) ])))) ]

(* The topology: 1 to 3 roots, each an owner and 0 to 3 members' owners;
   up to two pins of a task to a root. By today's rule another owner's
   task under a root is its own slot, so a two-owner slot needs a pin. *)
let shape : ((int * int list) list * (int * int) list) Gen.t =
  let open Gen in
  pair (list (Range.constant 1 3) (pair pidx (list (Range.constant 0 3) pidx))) (list (Range.constant 0 2) (pair idx idx))

let case = Gen.pair shape (Gen.list (Range.linear 0 60) action)

(* ---------- Our runner: fixed seeds, Hedgehog's shrink tree ---------- *)

let rec smallest fails (Tree.Node (x, children)) =
  match Seq.find (fun t -> fails (Tree.value t)) children with Some t -> smallest fails t | None -> x

(* [check name gen fails]: the first failing case of [count] seeds,
   shrunk, or None. *)
(* The size every run is drawn at: [Range.linear 0 60] scales with it,
   and at 30 the runs were too short to reach an export. *)
let size = 100

(* The suite's fixed seeds, or a deep run's random base. *)
let deep = match Sys.getenv_opt "COALESCE_DEEP" with Some n -> int_of_string_opt n | None -> None

(* Seeds base + 1 to base + count; a failure names its seed, which
   COALESCE_SEED replays first. *)
let base =
  match Option.bind (Sys.getenv_opt "COALESCE_SEED") int_of_string_opt with
  | Some s -> s - 1
  | None -> (
      match deep with
      | None -> 0
      | Some n ->
          Random.self_init ();
          let b = Random.bits () in
          Printf.printf "deep run: %d runs from seed %d (COALESCE_SEED=%d replays it)\n%!" n (b + 1) (b + 1);
          b)

let search ?(count = Option.value deep ~default:3000) gen fails =
  let rec go i =
    if i > count then None
    else
      match gen size (Seed.from (Int64.of_int (base + i))) with
      | Some tree when fails (Tree.value tree) -> Some (base + i, smallest fails tree)
      | _ -> go (i + 1)
  in
  go 1

let show_case ((shape, pins), run) =
  Printf.sprintf "shape %s, pins %s,\n  run %s"
    ("[ " ^ String.concat "; " (List.map (fun (o, ms) -> Printf.sprintf "(%d, [ %s ])" o (String.concat "; " (List.map string_of_int ms))) shape) ^ " ]")
    ("[ " ^ String.concat "; " (List.map (fun (t, r) -> Printf.sprintf "(%d, %d)" t r) pins) ^ " ]")
    (show_run run)

(* ---------- One run, under a code under test ---------- *)

type outcome_of_run = { broke : string option; unbuilt : bool; collected : int; stopped_in_export : int; two_owner : int }

module Run (U : Under_test) = struct
  module W = World (U)

  let none = { broke = None; unbuilt = false; collected = 0; stopped_in_export = 0; two_owner = 0 }

  let run ?(order = Turn_before_status) ((shape, pins), actions) =
    if shape = [] then none
    else
    match W.make ~order ~pins shape with
    (* A shape the world cannot build: counted (test_counts), not read as
       a run that passed. *)
    | exception _ -> { none with unbuilt = true }
    | w ->
        let broke =
          match
            W.run w actions;
            W.fair_suffix w ~rounds:4;
            W.p1 w
          with
          | () -> None
          | exception Broken m -> Some m
        in
        { broke; unbuilt = false; collected = w.collected; stopped_in_export = w.stopped_in_export; two_owner = w.two_owner_comparisons }
end

module Real_run = Run (Real)

(* ---------- The properties, with the real code ---------- *)

let test_properties () =
  match search case (fun c -> (Real_run.run c).broke <> None) with
  | None -> ()
  | Some (seed, c) -> Alcotest.failf "seed %d (COALESCE_SEED=%d replays it): %s\n  %s" seed seed (Option.get (Real_run.run c).broke) (show_case c)

(* The counts: S1 is not passed by never collecting. *)
let test_counts () =
  let n = 300 in
  let collected = ref 0 and stopped = ref 0 and two = ref 0 and unbuilt = ref 0 in
  for i = 1 to n do
    match case size (Seed.from (Int64.of_int i)) with
    | Some t ->
        let o = Real_run.run (Tree.value t) in
        if o.unbuilt then incr unbuilt;
        if o.collected > 0 then incr collected;
        if o.stopped_in_export > 0 then incr stopped;
        if o.two_owner > 0 then incr two
    | None -> ()
  done;
  let pct x = 100 * x / n in
  Printf.printf "counts over %d runs: collect %d%%, stopped in an export %d%%, a two-owner comparison %d%%, not built %d\n%!" n (pct !collected) (pct !stopped) (pct !two) !unbuilt;
  if !unbuilt * 50 > n then Alcotest.failf "shapes the world cannot build: %d of %d runs" !unbuilt n;
  let at_least what x min = if pct x < min then Alcotest.failf "%s: %d%% of runs, under %d%%" what (pct x) min in
  at_least "runs that collect a volume" !collected 20;
  (* Few generated runs export before the fault-free suffix; every gap of
     an export is a fixed run besides (test_world, "the export stopped at
     every step"). *)
  at_least "runs stopped in the middle of an export" !stopped 2;
  at_least "runs that compare a two-owner slot" !two 10

(* ---------- Wrong variants: each must fail (R9) ---------- *)

module Sh4_dropped : Under_test = struct
  include Real
  let strip (s : N.slot_observed) = N.Testing.unchecked ~members:Id.Map.empty ~forges:Id.Map.empty s
  let slot_needs s = N.slot_needs (strip s)
  let collectable s = N.collectable (strip s)
end

(* Parked, not run. Today a mark is missing only where every value is
   empty too (the switch, C1), so SH-4 holds the volume whatever the mark
   reads (it was caught, before, only through the real code's own move
   hole). It matters again with the occupants (question a0e14ad6 on
   g028244k): a task with a branch in the volume but not a member by the
   tree (its pin emptied at the switch: shape [ (0, []); (0, [ 0 ]) ],
   pins [ (2, 0) ], run [ Complete 0; Turn_start (0, 0); Commit (0, 2);
   Wipe ]) is found only by the first comparison, asked only because the
   missing mark reads dirty. Back in the required list when occupants
   land, with the switch's fixed run catching it; if they are refused,
   what replaces them says what becomes of it. *)
module Missing_mark_clean : Under_test = struct
  include Real
  let marked (s : N.slot_observed) =
    match s.root.task.hosted.slot with
    | Some _ -> s
    | None ->
        let t = s.root.task in
        let clean = Result.get_ok (Hosted.slot_of_ints ~turn:0 ~compared:(Some 0) ~occupants:(Some { at = 0; tasks = Id.Set.empty })) in
        N.Testing.unchecked ~root:{ s.root with task = { t with hosted = Hosted.with_slot (Some clean) t.hosted } } s
  let slot_needs s = N.slot_needs (marked s)
  let collectable s = N.collectable (marked s)
end

module Compared_during_turn : Under_test = struct
  include Real
  let comparison ~me (s : N.slot_observed) =
    let s = match s.status with Seen st -> N.Testing.unchecked ~status:(Seen { st with turn_running = false }) s | _ -> s in
    N.comparison ~me s
end

module Compared_with_export : Under_test = struct
  include Real
  let comparison ~me (s : N.slot_observed) =
    let c = N.comparison ~me s in
    match (c.mark, s.status) with
    | `Stays_dirty, Seen { turn_running = false; _ } when c.exports <> [] ->
        { c with mark = `Compared (match s.root.task.hosted.slot with Some sl -> sl.turn | None -> 0) }
    | _ -> c
end

(* The collection decided, then destroyed, with no mark between: a turn
   started meanwhile commits into a volume about to go (model 2.3). *)
module Collects_without_collecting : Under_test = struct
  include Real
  let collect_guarded = false
end

let must_fail name ?order (module U : Under_test) () =
  let module R = Run (U) in
  (* Caught only by S1: a variant is a way to lose work. *)
  (* And on a case the real code passes: else the variant is caught by a
     hole of the real code's, not by its own fault. *)
  let s1 c =
    (match (R.run ?order c).broke with Some m -> String.starts_with ~prefix:"S1" m | None -> false)
    && (Real_run.run c).broke = None
  in
  match search ~count:(max 10000 (Option.value deep ~default:0)) case s1 with
  | Some _ -> ()
  | None -> Alcotest.failf "the variant %S passed its runs (10000, or a deep run's): the generator is too weak for it" name

let () =
  Alcotest.run "coalesce.runs"
    [
      ( "properties",
        [ Alcotest.test_case "S1, P1 over generated runs" `Quick test_properties;
          Alcotest.test_case "the runs reach what S1 judges" `Quick test_counts ] );
      ( "wrong variants fail",
        [ Alcotest.test_case "SH-4 dropped" `Quick (must_fail "SH-4 dropped" (module Sh4_dropped));
          Alcotest.test_case "Compared while a turn runs" `Quick (must_fail "compared during a turn" (module Compared_during_turn));
          Alcotest.test_case "Compared with the turn read after the status" `Quick
            (must_fail "turn read after the status" ~order:Turn_after_status (module Real));
          Alcotest.test_case "Compared with a member exported" `Quick (must_fail "compared with an export" (module Compared_with_export));
          Alcotest.test_case "collected without Collecting" `Quick (must_fail "collects without collecting" (module Collects_without_collecting)) ] );
    ]
