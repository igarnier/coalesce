(* The world model's generated runs (sgqj9d7n; plan note 3c7621c8): S1
   at every collection, P1 after a fair suffix; wrong variants of the
   code under test, each required to fail; counts with minimums, so that
   S1 is not passed by never collecting.

   Move is drawn. Stray_commit (F4), Checkout (a copy, S1), Delete_stray and Delete_some (a
   person's deletion of a stray's branch, or of any branch there is, as Delete_branch) are
   drawn at a low rate since kx0m7ttm's step S2 (coalesce-e8's ask), so
   that the deep runs check S1's stray guard (no collection destroys a stray) over copies and
   strays.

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

let plain : action Gen.t =
  let open Gen in
  frequency
    [
      (6, map (fun t -> Turn_start t) idx);
      (10, map2' (fun r t -> Commit (r, t)) idx idx);
      (5, map (fun r -> Turn_end r) idx);
      (18, map (fun t -> Complete t) idx);
      (1, map2' (fun t p -> Reassign (t, p)) idx pidx);
      (1, map (fun t -> Reopen t) idx);
      (2, map (fun t -> Ask_review t) idx);
      (1, map (fun t -> Send_back t) idx);
      (1, map (fun t -> Approve t) idx);
      (1, map (fun t -> Cancel t) idx);
      (* A move out of a tree (or into another): the work still in the old
         volume, held by its occupants and its pin (Ilias's 1a, 2a). *)
      (1, map2' (fun t p -> Move (t, p)) idx (option idx));
      (1, map (fun t -> Give_up t) idx);
      (1, map (fun t -> Lift t) idx);
      (* kx0m7ttm's S2: a commit on another task's branch, a checkout of one (a
         copy), a person's deletion of one, each in a turn's slot; one
         weight for the three, a low rate. *)
      ( 1,
        frequency
          [ (1, map2' (fun r t -> Stray_commit (r, t)) idx idx); (1, map2' (fun r t -> Checkout (r, t)) idx idx);
            (* A person's deletion, of a stray (the take-back's way), or
               of any branch there is, a member's own included
               (coalesce-e8 on 0c18105). *)
            (1, return Delete_stray); (1, map (fun k -> Delete_some k) (int (Range.constant 0 7))) ] );
      (* A person's reset (5b): whole, stopped before its destroy, or a
         stopped one refused (A1); the fair suffix closes any left open. *)
      (1, map (fun t -> Reset t) idx);
      (1, map (fun t -> Reset_stopped t) idx);
      (1, map (fun t -> Reset_refused t) idx);
      (1, map (fun t -> Forge_push t) idx);
      (1, map (fun t -> Forge_delete t) idx);
      (1, map (fun t -> Forge_replace t) idx);
      (1, map (fun t -> Merge_and_delete t) idx);
      (10, map (fun p -> Pass p) pidx);
      (4, map2' (fun p k -> Stop_after (p, k)) pidx (int (Range.constant 1 8)));
      (14, map2' (fun p j -> Stop_in_export (p, j)) pidx (int (Range.constant 0 1)));
      (2, map2' (fun p (c, o) -> Fail_next (p, c, o)) pidx (pair call_g outcome_g));
      (2, map2' (fun p k -> Forge_away (p, k)) pidx (int (Range.constant 1 4)));
      (1, return Lose_mirror);
      (* F2, an answer late: a comparison's mark writes held back, then
         arriving whatever happened meanwhile (T1). *)
      (3, map (fun p -> Stall p) pidx);
      (0, map (fun p -> Arrive p) pidx);
    ]


let action : action Gen.t =
  Gen.frequency
    [ (12, plain);
      (* What falls between two steps of a pass: a turn starting and
         committing, mostly (R1). *)
      (3, Gen.map (fun ((p, k), l) -> During_pass (p, k, l))
            (Gen.pair (Gen.pair pidx (Gen.int (Range.constant 1 8)))
               (Gen.list (Range.constant 1 6)
                  (Gen.frequency [ (3, Gen.map (fun t -> Turn_start t) idx); (4, map2' (fun r t -> Commit (r, t)) idx idx); (2, plain) ]))));
      (* What falls between a collection's judgement and the collection
         (R3): a turn and its commits, mostly. *)
      (2, Gen.map (fun (p, l) -> During_collection (p, l))
            (Gen.pair pidx
               (Gen.list (Range.constant 1 3)
                  (Gen.frequency [ (3, Gen.map (fun t -> Turn_start t) idx); (4, map2' (fun r t -> Commit (r, t)) idx idx); (1, plain) ])))) ]

(* The topology: 1 to 3 roots, each an owner and 0 to 3 members' owners;
   up to two pins of a task to a root. By today's rule another owner's
   task under a root is its own slot, so a two-owner slot needs a pin. *)
let shape : ((int * int list) list * (int * int) list) Gen.t =
  let open Gen in
  pair (list (Range.constant 1 3) (pair pidx (list (Range.constant 0 3) pidx))) (list (Range.constant 0 2) (pair idx idx))

let case = Gen.pair shape (Gen.list (Range.linear 0 60) action)

(* Questions among them (qvrt4rt7): a case of their own, so that the others
   are drawn as before. *)
let asked_case = Gen.pair shape (Gen.list (Range.linear 0 60) (Gen.frequency [ (1, Gen.map (fun t -> Ask t) idx); (11, action) ]))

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

type outcome_of_run = {
  broke : string option;
  unbuilt : bool;
  collected : int;
  stopped_in_export : int;
  two_owner : int;
  strays : int;  (** tasks P1 excused by a said stray (S2) *)
  provoked : bool;  (** a Stray_commit or Checkout drawn *)
  unexplained : int;  (** of the strays P1 excused with none drawn, those not of an unpinned task's commits outside its pin *)
  strays_said : int;
  strays_taken_back : int;
  copies_collected : int;
  resets : int;
  resets_stopped : int;
  resets_refused : int;
  others_listed : int;
  released_dirty : int;
  handoff : int;
  handoff_unsaid : int;
  remakes : int;
  forge_unknown : int;  (** comparisons judged with the forge branch not known (2a75eef) *)
  pins_stale : int;  (** pin writes stale: another writer first (B5a) *)
  pins_stale_elsewhere : int;  (** of them, to another root than the pin written *)
  p5 : (string * int) list;
  r3 : (string * int) list;
  r4 : int;  (** R-4 judged, a sandbox suspended *)
}

module Run (U : Under_test) = struct
  module W = World (U)

  let none =
    { broke = None; unbuilt = false; collected = 0; stopped_in_export = 0; two_owner = 0; strays = 0; provoked = false; unexplained = 0; strays_said = 0; strays_taken_back = 0; copies_collected = 0; resets = 0; resets_stopped = 0; resets_refused = 0;
      others_listed = 0; released_dirty = 0; handoff = 0; handoff_unsaid = 0; remakes = 0; forge_unknown = 0; pins_stale = 0; pins_stale_elsewhere = 0; p5 = []; r3 = []; r4 = 0 }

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
            (* Questions still waiting (qvrt4rt7): what is the hosts' to
               settle is, and the suspended sandboxes stay so. Then they are
               answered: a slot of two owners waits for that, unsaid today
               (mwm1wetk: a suspended sandbox is its maker's, which the other's host
               cannot read). *)
            if not (Id.Set.is_empty w.asking) then begin
              let q = W.copy w in
              W.fair_suffix q ~rounds:5;
              W.p1 q;
              W.r4 q;
              w.r4 <- q.r4;
              w.asking <- Id.Set.empty
            end;
            (* Five rounds (four before kx0m7ttm's S2): an unpinned task's
               stray, its other volume collected, is pinned by the mark
               and compared a pass later (deep seed 2029946). *)
            W.fair_suffix w ~rounds:5;
            W.p1 w;
            W.r3 w;
            W.p5 w
          with
          | () -> None
          | exception Broken m -> Some m
        in
        {
          broke; unbuilt = false; collected = w.collected; stopped_in_export = w.stopped_in_export; two_owner = w.two_owner_comparisons;
          strays = Id.Set.cardinal w.strays;
          (* Drawn at the top or inside a pass or a collection. *)
          provoked =
            (let rec drawn = function
               | Stray_commit _ | Checkout _ -> true
               | During_pass (_, _, l) | During_collection (_, l) -> List.exists drawn l
               | _ -> false
             in
             List.exists drawn actions);
          (* With none drawn, the one way named (coalesce-e8's ask): an
             unpinned task's commits in a volume that is not its pin's,
             its rule's root moved (a Move, a Reassign) between those
             commits and another volume's, or its first prompt (by the
             rule, before a comparison recorded them). *)
          unexplained =
            Id.Set.cardinal
              (Id.Set.filter
                 (fun id ->
                   let pin = (Coalesce_core.State.get w.state id).hosted.pin in
                   not (List.exists (fun (t, r) -> Id.equal t id && pin <> Some r) w.unpinned_commits))
                 w.strays);
          strays_said = w.strays_said; strays_taken_back = w.strays_taken_back; copies_collected = w.copies_collected; resets = w.resets; resets_stopped = w.resets_stopped; resets_refused = w.resets_refused;
          others_listed = w.others_listed; released_dirty = w.released_dirty; handoff = Id.Set.cardinal w.handoff; handoff_unsaid = Id.Set.cardinal w.handoff_unsaid; remakes = w.remakes; forge_unknown = w.forge_unknown; pins_stale = w.pins_stale; pins_stale_elsewhere = w.pins_stale_elsewhere; p5 = w.p5; r3 = w.r3; r4 = w.r4;
        }
end

module Real_run = Run (Real)

(* ---------- The properties, with the real code ---------- *)

let test_properties () =
  match search case (fun c -> (Real_run.run c).broke <> None) with
  | None -> ()
  | Some (seed, c) -> Alcotest.failf "seed %d (COALESCE_SEED=%d replays it): %s\n  %s" seed seed (Option.get (Real_run.run c).broke) (show_case c)

(* The counts of 7a and 5b's world, beside the others. *)
let extra_counts : (string, int) Hashtbl.t = Hashtbl.create 8

(* P5's classes over the runs (C1 of the review of the world change). *)
let p5_counts : (string, int) Hashtbl.t = Hashtbl.create 8
let p5_runs = ref 0

(* R-3's, the same way (R1 of the review of ae05112). *)
let r3_counts : (string, int) Hashtbl.t = Hashtbl.create 8
let r3_runs = ref 0
let extra k = Option.value (Hashtbl.find_opt extra_counts k) ~default:0

(* The counts: S1 is not passed by never collecting. *)
(* The counts, once, printed on stderr before the tests run (Alcotest
   keeps a test's own output in its log): the suite's log shows them. *)
let counts =
  lazy
    ((* The suite's 300 fixed seeds; in a deep run, the deep run's own
        cases, so that its held ceiling is checked over them. *)
     let n = Option.value deep ~default:300 in
     let collected = ref 0 and stopped = ref 0 and two = ref 0 and unbuilt = ref 0 and held = ref 0 in
     let said = ref 0 and taken_back = ref 0 and copies = ref 0 and with_strays = ref 0 and unexplained = ref 0 and first_undrawn = ref None in
     let reset = ref 0 and stopped_reset = ref 0 and refused_reset = ref 0 and listed = ref 0 and released = ref 0 and handoff = ref 0 and unsaid = ref 0 and remakes = ref 0 and forge_unknown = ref 0 and pins_stale = ref 0 and pins_stale_elsewhere = ref 0 in
     for i = 1 to n do
       match case size (Seed.from (Int64.of_int (if deep = None then i else base + i))) with
       | Some t ->
           let c = Tree.value t in
           let o = Real_run.run c in
           if o.unbuilt then incr unbuilt;
           if o.collected > 0 then incr collected;
           if o.stopped_in_export > 0 then incr stopped;
           if o.two_owner > 0 then incr two;
           (* P1's stray excuse with no stray drawn: what the held ceiling
              bounded before S2. *)
           if o.strays > 0 && not o.provoked then begin
             incr held;
             if o.unexplained > 0 then incr unexplained;
             if !first_undrawn = None then first_undrawn := Some (if deep = None then i else base + i)
           end;
           if o.strays > 0 then incr with_strays;
           said := !said + o.strays_said;
           taken_back := !taken_back + o.strays_taken_back;
           copies := !copies + o.copies_collected;
           if o.resets > 0 then incr reset;
           if o.resets_stopped > 0 then incr stopped_reset;
           if o.resets_refused > 0 then incr refused_reset;
           if o.others_listed > 0 then incr listed;
           if o.released_dirty > 0 then incr released;
           if o.handoff > 0 then incr handoff;
           if o.handoff_unsaid > 0 then incr unsaid;
           remakes := !remakes + o.remakes;
           forge_unknown := !forge_unknown + o.forge_unknown;
           pins_stale := !pins_stale + o.pins_stale;
           pins_stale_elsewhere := !pins_stale_elsewhere + o.pins_stale_elsewhere;
           List.iter (fun (k, c) -> Hashtbl.replace p5_counts k (c + Option.value (Hashtbl.find_opt p5_counts k) ~default:0)) o.p5;
           if List.mem_assoc "judged" o.p5 then incr p5_runs;
           List.iter (fun (k, c) -> Hashtbl.replace r3_counts k (c + Option.value (Hashtbl.find_opt r3_counts k) ~default:0)) o.r3;
           if List.mem_assoc "judged" o.r3 then incr r3_runs
       | None -> ()
     done;
     Hashtbl.replace extra_counts "reset" !reset;
     Hashtbl.replace extra_counts "reset stopped" !stopped_reset;
     Hashtbl.replace extra_counts "reset refused" !refused_reset;
     Hashtbl.replace extra_counts "another principal's listed" !listed;
     Hashtbl.replace extra_counts "released dirty" !released;
     Hashtbl.replace extra_counts "the hand-off gap" !handoff;
     Hashtbl.replace extra_counts "remakes" !remakes;
     Hashtbl.replace extra_counts "forge unknown" !forge_unknown;
     Hashtbl.replace extra_counts "pins stale" !pins_stale;
     Hashtbl.replace extra_counts "pins stale elsewhere" !pins_stale_elsewhere;
     Hashtbl.replace extra_counts "the hand-off gap, unsaid" !unsaid;
     Hashtbl.replace extra_counts "strays said" !said;
     Hashtbl.replace extra_counts "strays taken back" !taken_back;
     Hashtbl.replace extra_counts "copies collected" !copies;
     Hashtbl.replace extra_counts "ending with a stray said" !with_strays;
     Hashtbl.replace extra_counts "undrawn, unexplained" !unexplained;
     Hashtbl.replace extra_counts "first undrawn seed" (Option.value !first_undrawn ~default:(-1));
     (n, !collected, !stopped, !two, !unbuilt, !held))

let print_counts () =
  let n, collected, stopped, two, unbuilt, held = Lazy.force counts in
  let pct x = 100 * x / n in
  Printf.eprintf "counts over %d runs: collect %d%%, stopped in an export %d%%, a two-owner comparison %d%%, not built %d; ending with a stray said %d, of them with none drawn %d (an unpinned task's commits outside its pin; else %d; the first's seed %d)\n%!"
    n (pct collected) (pct stopped) (pct two) unbuilt (extra "ending with a stray said") held (extra "undrawn, unexplained") (extra "first undrawn seed");
  Printf.eprintf "  strays (kx0m7ttm): said %d, taken back %d; volumes collected holding a copy %d; collected holding a stray 0 (S1's stray guard, a failure else)\n%!"
    (extra "strays said") (extra "strays taken back") (extra "copies collected");
  Printf.eprintf "  a reset %d%%, stopped %d%%, refused %d%%; another principal's slot listed %d%%; a sandbox released dirty %d%%; ending in the world's hand-off gap %d (%d.%d%%), of them unsaid %d (%d.%d%%); the sweep's remakes of a slot read before %d (R-2: each after a change); comparisons judged with the forge not known %d; pins stale (another writer first) %d, of them to another root %d\n%!"
    (pct (extra "reset")) (pct (extra "reset stopped")) (pct (extra "reset refused")) (pct (extra "another principal's listed"))
    (pct (extra "released dirty")) (extra "the hand-off gap") (1000 * extra "the hand-off gap" / n / 10) (1000 * extra "the hand-off gap" / n mod 10)
    (extra "the hand-off gap, unsaid") (1000 * extra "the hand-off gap, unsaid" / n / 10) (1000 * extra "the hand-off gap, unsaid" / n mod 10)
    (extra "remakes") (extra "forge unknown") (extra "pins stale") (extra "pins stale elsewhere");
  let classes = Hashtbl.fold (fun k c acc -> (k, c) :: acc) p5_counts [] |> List.sort compare in
  Printf.eprintf "  P5: judged a slot in %d%% of runs; %s\n%!" (pct !p5_runs)
    (String.concat ", " (List.map (fun (k, c) -> Printf.sprintf "%s %d" k c) classes));
  let classes = Hashtbl.fold (fun k c acc -> (k, c) :: acc) r3_counts [] |> List.sort compare in
  Printf.eprintf "  R-3: judged a slot in %d%% of runs; %s\n%!" (pct !r3_runs)
    (String.concat ", " (List.map (fun (k, c) -> Printf.sprintf "%s %d" k c) classes))

(* A count out of its bounds, said on stderr too, so that the log shows
   which one without the test's own output. *)
let count_fails fmt = Printf.ksprintf (fun m -> prerr_endline ("counts: " ^ m); Alcotest.fail m) fmt

let test_counts () =
  let n, collected, stopped, two, unbuilt, held = Lazy.force counts in
  let collected = ref collected and stopped = ref stopped and two = ref two and unbuilt = ref unbuilt in
  let pct x = 100 * x / n in
  (* P1's excuse, a stray said (kx0m7ttm's S2), where none was drawn: by
     its one named way only, an unpinned task's commits outside its pin
     (coalesce-e8's ask: a cause, not a ceiling); any other is a finding. *)
  ignore held;
  if extra "undrawn, unexplained" > 0 then count_fails "runs ending with a stray said, none drawn, not an unpinned task's commits outside its pin: %d" (extra "undrawn, unexplained");
  if !unbuilt * 50 > n then count_fails "shapes the world cannot build: %d of %d runs" !unbuilt n;
  let at_least what x min = if pct x < min then count_fails "%s: %d%% of runs, under %d%%" what (pct x) min in
  at_least "runs that collect a volume" !collected 20;
  (* Few generated runs export before the fault-free suffix; every gap of
     an export is a fixed run besides (test_world, "the export stopped at
     every step"). *)
  (* A floor, not a target: about 2% over 20000 runs, 3% over the suite's
     300, so a minimum of 2 failed deep runs for no fault (the reviews of
     c9861df and 3ba6271). *)
  at_least "runs stopped in the middle of an export" !stopped 1;
  at_least "runs that compare a two-owner slot" !two 10;
  at_least "runs with a reset" (extra "reset") 3;
  at_least "runs with a reset stopped before its destroy" (extra "reset stopped") 3;
  at_least "runs with a stopped reset refused" (extra "reset refused") 1;
  at_least "runs listing another principal's slot" (extra "another principal's listed") 5;
  (* 2a75eef's rule exercised by the runs, not only by test_needs
     (coalesce-e8): a failed fetch (F2) before a comparison judged. *)
  at_least "comparisons judged with the forge not known" (extra "forge unknown") 1;
  (* P5 judges something: a floor (C1 of the review of the world change). *)
  at_least "runs where P5 judges a slot" !p5_runs 20;
  at_least "runs where R-3 judges a slot" !r3_runs 20;
  (* The world's gap (the hand-off not modelled yet), under a ceiling: a
     change that passes P1 by more of it fails here. *)
  (* R-2 allows a remake only after a change; 0 over the suite's runs when
     it came in: at most one a run, so that churn shows. *)
  if extra "remakes" > n then count_fails "the sweep's remakes: %d over %d runs, over one a run" (extra "remakes") n;
  (* What the hand-off leaves: work in a sandbox another principal's host
     still runs, not held by a said hold. 8 to 12% of runs before the
     hand-off; 0.2 to 0.3% with it; 0 to 2 of 20000 with SH-1 by records,
     the two left a held member's slot (seeds 659816251 and 659820068, note
     cf6d7601), the held class, since B2a not counted here when its hold is
     said. Ceiling 0: any run in it fails. *)
  if extra "the hand-off gap" > 0 then count_fails "runs ending in the world's hand-off gap: %d of %d" (extra "the hand-off gap") n;
  (* Where a task waits and nobody was told: 2.7% of the suite's runs and
     3.6 to 4.0% of 20000 before the hand-off; 0 since. Ceiling 0. *)
  if extra "the hand-off gap, unsaid" > 0 then count_fails "runs ending in the world's gap unsaid: %d of %d" (extra "the hand-off gap, unsaid") n

(* ---------- Wrong variants: each must fail (R9) ---------- *)

module Sh4_dropped : Under_test = struct
  include Real
  let strip (s : N.slot_observed) = N.Testing.unchecked ~members:Id.Map.empty ~forges:Id.Map.empty s
  let slot_needs s = N.slot_needs (strip s)
  let collectable s = N.collectable (strip s)
end

(* Parked, not run, and why (coalesce-61's item, the parked variant): a
   missing mark read clean cannot lose a commit any more. No action of the
   world makes a volume with no mark (model.md's A-row); one made by hand
   (test_world's markless fixtures) holds its members' work by SH-4 until
   a comparison of it, which records the volume's occupants first. What
   the missing mark's dirty reading still buys is progress (the
   comparison asked at once), which "a markless volume seen" shows
   settling. *)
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

(* The mark dropped at Collected (as before T1 of the review of c9861df):
   the next turn on that root starts again at 1, and a pass's late write,
   read before the collection, covers a turn it never saw. *)
module Turn_restarts : Under_test = struct
  include Real
  let turn_restarts = true
end

(* The collection decided, then destroyed, with no mark between: a turn
   started meanwhile commits into a volume about to go (model 2.3). *)
module Collects_without_collecting : Under_test = struct
  include Real
  let collect_guarded = false
end

(* A person's reset written the first way (5b's plan before R1 of its
   review): a clean mark with no occupants before the destroy. Stopped
   then refused, the mark is left clean over a volume that still holds
   the work of a task that left the slot: collected with it. *)
module Reset_marks_clean : Under_test = struct
  include Real
  let reset_marks_clean = true
end

(* Another principal's sandbox or volume read as absent (a host's own
   label's listing only, before a0eb41a's fix): SH-3's "lost" said of a
   volume that exists. (Its Collected over one would need a collection on
   a slot shared by two principals, which the listing rule no longer
   lets either collect: the world's hand-off gap.) *)
module Others_absent : Under_test = struct
  include Real
  let others_absent = true
end

(* The sweep's rule (W1): a slot read with only what waits on others
   left unsettled is made again when something it was read from changed.
   Never again: a slot barred for good, though the other's member left it
   or was settled, its volume never collected (P5). Always again: a sandbox remade for nothing (R-2). *)
module Never_swept_again : Under_test = struct
  include Real
  let sweep_again s l = match l with None -> N.sweep_again s None | Some _ -> false
end

module Always_swept_again : Under_test = struct
  include Real
  let sweep_again _ _ = true
end

(* A suspended sandbox (qvrt4rt7). Always started again: as it was, suspended
   and resumed in turn for as long as a question waits (R-4). Never: what is
   due there is never read, so never settled (P1). *)
module Always_woken : Under_test = struct
  include Real
  let wakes _ ~rows:_ ~compared:_ _ = true
end

module Never_woken : Under_test = struct
  include Real
  let wakes _ ~rows:_ ~compared:_ _ = false
end

(* The comparison's list filtered by the told marks, as before R1 of the
   review of ae05112: what holds the slot and what is left to say made
   one. A slot waiting on another's member is released at the comparison
   that first says it, then kept running once told (R-3, a progress
   rule: it loses nothing). *)
module Releasable_reads_said : Under_test = struct
  include Real
  let comparison ~me s = let c = N.comparison ~me s in { c with unsettled = N.to_say s c }
end

(* K-3 on an absent branch, as before L1: a waiting member with no
   branch in the volume read recorded as nothing to push, lost work
   hidden. A progress rule (the commits were lost before; it records
   them falsely): caught by P1's L1 check. *)
module K3_on_absent_branch : Under_test = struct
  include Real
  let comparison ~me (s : N.slot_observed) =
    let c = N.comparison ~me s in
    match s.status with
    | Seen st ->
        let updates =
          List.map
            (fun (id, (u : Hosted.update)) ->
              match u with
              | Set_work { expected = Waiting _ as w; next = Refused { refusal = Lost; _ } }
                when (Option.value (Id.Map.find_opt id st.tips) ~default:N.no_branch).head = None ->
                  (id, Hosted.Set_work { expected = w; next = Nothing_to_push { tip = None } })
              | _ -> (id, u))
            c.updates
        in
        { c with updates }
    | _ -> c
end

(* L1's shape (80f2dfbq, the deep run's seed 659808004, found once in
   four deep bases): one root, an export stopped or its push refused,
   resets, the mirror lost, turns that make a fresh volume after a reset. *)
let lost_case =
  let open Gen in
  let a =
    frequency
      [ (4, return (Turn_start 0)); (5, return (Commit (0, 0))); (4, return (Turn_end 0)); (3, return (Complete 0));
        (6, return (Pass 0)); (2, map (fun j -> Stop_in_export (0, j)) (int (Range.constant 0 3))); (2, return (Fail_next (0, Push, Refused)));
        (2, return (Reset 0)); (2, return Lose_mirror) ]
  in
  pair (return ([ (0, []) ], [])) (list (Range.linear 0 30) a)

(* One host's late answers over a slot's turns, collections and new
   turns (T1 of the review of c9861df): the general generator draws all of
   it but rarely in that order; this one weights a single root's life, so
   that a late mark write after a collection and a new turn is common. *)
let late_case =
  let open Gen in
  let a =
    frequency
      [ (4, map (fun t -> Turn_start t) idx); (5, map2' (fun r t -> Commit (r, t)) idx idx); (3, map (fun r -> Turn_end r) idx);
        (4, map (fun t -> Complete t) idx); (1, map (fun t -> Reopen t) idx); (7, return (Pass 0)); (3, return (Stall 0));
        (2, return (Arrive 0)); (1, map (fun k -> Stop_after (0, k)) (int (Range.constant 1 12))) ]
  in
  pair (return ([ (0, [ 0 ]) ], [])) (list (Range.linear 0 30) a)

(* Strays' own runs (kx0m7ttm, S2; coalesce-e8 on 0c18105): the general
   generator draws a stray, a copy and a deletion of a stray at one low
   weight, and most of its stray commits fall outside a turn or on a
   member (no stray): a deletion after a real stray is about one run in
   20000. This one weights the stray's life on the pinned-elsewhere shape
   (m pinned to R1, R2 another tree): its commits and its push, stray
   commits and checkouts in R2's turns, deletions of strays, resets, the
   forge's deletion, so that strays are said, taken back, reset and
   collected. *)
let stray_case =
  let open Gen in
  let i3 = int (Range.constant 0 2) in
  let a =
    frequency
      [ (4, map (fun t -> Turn_start t) i3); (4, map2' (fun r t -> Commit (r, t)) i3 i3); (3, map (fun r -> Turn_end r) i3);
        (3, map (fun t -> Complete t) i3); (4, map2' (fun r t -> Stray_commit (r, t)) i3 i3); (2, map2' (fun r t -> Checkout (r, t)) i3 i3);
        (3, return Delete_stray); (1, map (fun t -> Reset t) i3); (1, map (fun t -> Forge_delete t) i3); (1, map (fun t -> Reopen t) i3);
        (8, map (fun p -> Pass p) (int (Range.constant 0 0))); (1, map (fun k -> Stop_after (0, k)) (int (Range.constant 1 8))) ]
  in
  pair (return ([ (0, []); (0, [ 0 ]) ], [ (1, 0) ])) (list (Range.linear 0 40) a)

(* One root's collections with turns falling between a collection's
   judgement and its destroy (R3): the race Collecting closes. The
   general generator reaches it in most deep runs but not all (a deep run
   of 80f2dfbq missed it in 20,000), resets and two principals taking
   their share of the runs. *)
let collection_race_case =
  let open Gen in
  let race = list (Range.constant 1 3) (frequency [ (3, return (Turn_start 0)); (4, return (Commit (0, 0))) ]) in
  let a =
    frequency
      [ (4, return (Turn_start 0)); (5, return (Commit (0, 0))); (3, return (Turn_end 0)); (4, return (Complete 0)); (1, return (Reopen 0));
        (6, return (Pass 0)); (3, map (fun l -> During_collection (0, l)) race); (1, map (fun k -> Stop_after (0, k)) (int (Range.constant 1 12))) ]
  in
  pair (return ([ (0, [ 0 ]) ], [])) (list (Range.linear 0 30) a)

let test_late_properties () =
  match search late_case (fun c -> (Real_run.run c).broke <> None) with
  | None -> ()
  | Some (seed, c) -> Alcotest.failf "late answers, seed %d (COALESCE_SEED=%d replays it): %s\n  %s" seed seed (Option.get (Real_run.run c).broke) (show_case c)

(* Strays' own counts, once, over the suite's 3000 seeds or a deep run's
   own: printed with the others before the tests run (print_counts), so
   that a deep run's output shows them (coalesce-e8 on 280b3ab), and read
   by their test's floor. *)
let stray_counts =
  lazy
    (let n = Option.value deep ~default:3000 in
     let said = ref 0 and back = ref 0 and copies = ref 0 and resets = ref 0 in
     for i = 1 to n do
       match stray_case size (Seed.from (Int64.of_int (if deep = None then i else base + i))) with
       | Some t ->
           let o = Real_run.run (Tree.value t) in
           said := !said + o.strays_said;
           back := !back + o.strays_taken_back;
           copies := !copies + o.copies_collected;
           if o.strays_said > 0 && o.resets > 0 then incr resets
       | None -> ()
     done;
     (n, !said, !back, !copies, !resets))

let print_stray_counts () =
  let n, said, back, copies, resets = Lazy.force stray_counts in
  Printf.eprintf "  strays' own runs (kx0m7ttm) over %d: said %d, taken back %d, volumes collected holding a copy %d, runs with a stray said and a reset %d\n%!"
    n said back copies resets

(* Over strays' own runs: S1, P1 and P1's converse, and the take-back
   reached (a floor, not a target). *)
let test_stray_properties () =
  (match search stray_case (fun c -> (Real_run.run c).broke <> None) with
  | None -> ()
  | Some (seed, c) -> Alcotest.failf "strays, seed %d (COALESCE_SEED=%d replays it): %s\n  %s" seed seed (Option.get (Real_run.run c).broke) (show_case c));
  let n, _, back, _, _ = Lazy.force stray_counts in
  if back = 0 then count_fails "strays' own runs: none taken back over %d" n

let test_lost_properties () =
  match search lost_case (fun c -> (Real_run.run c).broke <> None) with
  | None -> ()
  | Some (seed, c) -> Alcotest.failf "lost work, seed %d (COALESCE_SEED=%d replays it): %s\n  %s" seed seed (Option.get (Real_run.run c).broke) (show_case c)

let test_asked_properties () =
  let judged = ref 0 in
  (match
     search asked_case (fun c ->
         let o = Real_run.run c in
         if o.r4 > 0 then incr judged;
         o.broke <> None || o.handoff > 0)
   with
  | None -> ()
  | Some (seed, c) ->
      Alcotest.failf "questions, seed %d (COALESCE_SEED=%d replays it): %s\n  %s" seed seed
        (Option.value (Real_run.run c).broke ~default:"ends in the world's hand-off gap") (show_case c));
  Printf.printf "R-4: judged with a sandbox suspended in %d runs\n" !judged;
  if !judged < 100 then Alcotest.failf "R-4: judged with a sandbox suspended in %d runs only" !judged

let must_fail name ?order ?(gen = case) ?(by = "S1") (module U : Under_test) () =
  let module R = Run (U) in
  (* Caught only by S1 (or the check [by] names): a variant is a way to
     lose work. *)
  (* And on a case the real code passes: else the variant is caught by a
     hole of the real code's, not by its own fault. *)
  let s1 c =
    (match (R.run ?order c).broke with Some m -> String.starts_with ~prefix:by m | None -> false)
    && (Real_run.run c).broke = None
  in
  match search ~count:(max 10000 (Option.value deep ~default:0)) gen s1 with
  | Some _ -> ()
  | None -> Alcotest.failf "the variant %S passed its runs (10000, or a deep run's): the generator is too weak for it" name

(* A progress variant: never caught by S1 over the suite's runs (it loses
   no commit); caught on a case the real code settles fully, by P1, or by
   ending with a stray said (waiting on a person: what P1 excuses, S2)
   where the real code says none. *)
let must_fail_progress name ?(by = "P1") ?(gen = case) (module U : Under_test) () =
  let module R = Run (U) in
  let p1 c =
    let real = Real_run.run c in
    real.broke = None && real.strays = 0
    &&
    let v = R.run c in
    match v.broke with
    | Some m -> String.starts_with ~prefix:by m
    | None -> by = "P1" && v.strays > 0
  in
  (match search case (fun c -> match (R.run c).broke with Some m -> String.starts_with ~prefix:"S1" m | None -> false) with
  | Some (seed, c) -> Alcotest.failf "the variant %S broke S1 (seed %d): %s\n  %s" name seed (Option.get (R.run c).broke) (show_case c)
  | None -> ());
  match search ~count:(max 10000 (Option.value deep ~default:0)) gen p1 with
  | Some _ -> ()
  | None -> Alcotest.failf "the variant %S passed its runs (10000, or a deep run's): the generator is too weak for it" name

(* One slot of two principals' (W1): agent-a's root, agent-a's member and
   agent-b's pinned there, worked, done, then agent-b's member reassigned
   or moved; what the sweep then does with the slot it released. *)
let shared_case =
  let open Gen in
  let a =
    frequency
      [ (4, map (fun t -> Turn_start t) (int (Range.constant 0 1))); (5, map2' (fun r t -> Commit (r, t)) (int (Range.constant 0 1)) (int (Range.constant 0 1)));
        (3, map (fun r -> Turn_end r) (int (Range.constant 0 1))); (4, map (fun t -> Complete t) (int (Range.constant 0 2)));
        (6, map (fun p -> Pass p) pidx); (2, return (Reassign (1, 0))); (1, return (Move (1, None))); (1, return (Forge_push 1)) ]
  in
  pair (return ([ (0, [ 0; 1 ]) ], [ (1, 0) ])) (list (Range.linear 0 40) a)

(* R-2's shape (W1; coalesce-e8's F1 on 0773586): shared_case's slot,
   worked and done by both, then agent-a's passes over it, many in a
   row with nothing it read changing (no reassignment, no move, no forge
   push; agent-b's own passes rare), agent-b's member left unsettled: the
   slot read, released as waiting on others, then swept again or not.
   The general generator reaches it in most deep runs but not all (2 of
   6 missed it in 20,000). *)
let resweep_case =
  let open Gen in
  let a =
    frequency
      [ (4, map (fun t -> Turn_start t) (int (Range.constant 0 1))); (5, map2' (fun r t -> Commit (r, t)) (int (Range.constant 0 1)) (int (Range.constant 0 1)));
        (3, map (fun r -> Turn_end r) (int (Range.constant 0 1))); (4, map (fun t -> Complete t) (int (Range.constant 0 2)));
        (10, return (Pass 0)); (1, return (Pass 1)) ]
  in
  pair (return ([ (0, [ 0; 1 ]) ], [ (1, 0) ])) (list (Range.linear 0 40) a)

let () =
  print_counts ();
  print_stray_counts ();
  Alcotest.run "coalesce.runs"
    [
      ( "properties",
        [ Alcotest.test_case "S1, P1 over generated runs" `Quick test_properties;
          Alcotest.test_case "the runs reach what S1 judges" `Quick test_counts;
          Alcotest.test_case "S1, P1 over late answers (T1)" `Quick test_late_properties;
          Alcotest.test_case "S1, P1 over lost work (L1)" `Quick test_lost_properties;
          Alcotest.test_case "S1, P1, R-4 over questions (qvrt4rt7)" `Quick test_asked_properties;
          Alcotest.test_case "S1, P1 and its converse over strays (S2)" `Quick test_stray_properties ] );
      ( "wrong variants fail",
        [ Alcotest.test_case "SH-4 dropped" `Quick (must_fail "SH-4 dropped" (module Sh4_dropped));
          Alcotest.test_case "Compared while a turn runs" `Quick (must_fail "compared during a turn" (module Compared_during_turn));
          Alcotest.test_case "Compared with the turn read after the status" `Quick
            (must_fail "turn read after the status" ~order:Turn_after_status (module Real));
          Alcotest.test_case "Compared with a member exported" `Quick (must_fail "compared with an export" (module Compared_with_export));
          Alcotest.test_case "collected without Collecting" `Quick (must_fail "collects without collecting" ~gen:collection_race_case (module Collects_without_collecting));
          Alcotest.test_case "the turn restarts at 1 after a collection" `Quick (must_fail "the turn restarts" ~gen:late_case (module Turn_restarts));
          Alcotest.test_case "a reset written as a clean mark" `Quick (must_fail "reset marks clean" (module Reset_marks_clean));
          Alcotest.test_case "never swept again (P5, not S1)" `Quick (must_fail_progress "never swept again" ~by:"P" ~gen:shared_case (module Never_swept_again));
          Alcotest.test_case "releasable reads the said list (R-3, not S1)" `Quick
            (must_fail_progress "releasable reads the said list" ~by:"R-3" ~gen:shared_case (module Releasable_reads_said));
          Alcotest.test_case "K-3 on an absent branch (L1, P1 not S1)" `Quick
            (must_fail_progress "K-3 on an absent branch" ~gen:lost_case (module K3_on_absent_branch));
          Alcotest.test_case "a suspended sandbox always woken (R-4)" `Quick (must_fail "always woken" ~gen:asked_case ~by:"R-4" (module Always_woken));
          Alcotest.test_case "never woken (P1, not S1)" `Quick (must_fail_progress "never woken" ~gen:asked_case (module Never_woken));
          Alcotest.test_case "always swept again (R-2)" `Quick (must_fail "always swept again" ~by:"R-2" ~gen:resweep_case (module Always_swept_again));
          Alcotest.test_case "another principal's slot read as absent" `Quick
            (must_fail "others absent" ~by:"Lost said" (module Others_absent)); ] );
    ]
