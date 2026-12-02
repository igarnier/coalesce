(* The world model's generated runs (sgqj9d7n; plan note 3c7621c8): S1
   at every collection, P1 after a fair suffix; wrong variants of the
   code under test, each required to fail; counts with minimums, so that
   S1 is not passed by never collecting.

   Not checked yet: C1 and C2 over generated runs (the differential with
   and without a wipe, and nothing at the forge exported again): commit 5
   of plan note 7d60cd0f. Wipe (the switch) and Move are drawn. The
   generator does not draw Stray_commit (F4) or Delete_branch (a person's,
   as a reset): fixed runs only.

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

(* [~switch]: whether the switch may be drawn. Not inside a pass or a
   collection: the switch is made with the hosts stopped (model §6 step
   4); a Wipe under a running pass would let its stale compare-and-sets
   on the turn number pass, the counter set back by the Wipe (the review
   of eb6fc4f, D1). *)
let plain ~switch : action Gen.t =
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
      (1, return Lose_mirror);
      (* F2, an answer late: a comparison's mark writes held back, then
         arriving whatever happened meanwhile (T1). *)
      (3, map (fun p -> Stall p) pidx);
      (0, map (fun p -> Arrive p) pidx);
      (* The switch (C1): every value and mark emptied; the volumes'
         occupants and the hold carry the work over (Ilias's 1a, 2a). *)
      ((if switch then 1 else 0), return Wipe);
    ]

let plain_action = plain ~switch:true
let in_pass = plain ~switch:false

let action : action Gen.t =
  Gen.frequency
    [ (12, plain_action);
      (* What falls between two steps of a pass: a turn starting and
         committing, mostly (R1). *)
      (3, Gen.map (fun ((p, k), l) -> During_pass (p, k, l))
            (Gen.pair (Gen.pair pidx (Gen.int (Range.constant 1 8)))
               (Gen.list (Range.constant 1 6)
                  (Gen.frequency [ (3, Gen.map (fun t -> Turn_start t) idx); (4, map2' (fun r t -> Commit (r, t)) idx idx); (2, in_pass) ]))));
      (* What falls between a collection's judgement and the collection
         (R3): a turn and its commits, mostly. *)
      (2, Gen.map (fun (p, l) -> During_collection (p, l))
            (Gen.pair pidx
               (Gen.list (Range.constant 1 3)
                  (Gen.frequency [ (3, Gen.map (fun t -> Turn_start t) idx); (4, map2' (fun r t -> Commit (r, t)) idx idx); (1, in_pass) ])))) ]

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

type outcome_of_run = {
  broke : string option;
  unbuilt : bool;
  collected : int;
  stopped_in_export : int;
  two_owner : int;
  held : int;
  resets : int;
  resets_stopped : int;
  resets_refused : int;
  others_listed : int;
  released_dirty : int;
  handoff : int;
  handoff_unsaid : int;
  remakes : int;
  p5 : (string * int) list;
  r3 : (string * int) list;
}

module Run (U : Under_test) = struct
  module W = World (U)

  let none =
    { broke = None; unbuilt = false; collected = 0; stopped_in_export = 0; two_owner = 0; held = 0; resets = 0; resets_stopped = 0; resets_refused = 0;
      others_listed = 0; released_dirty = 0; handoff = 0; handoff_unsaid = 0; remakes = 0; p5 = []; r3 = [] }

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
            W.p1 w;
            W.r3 w;
            W.p5 w
          with
          | () -> None
          | exception Broken m -> Some m
        in
        {
          broke; unbuilt = false; collected = w.collected; stopped_in_export = w.stopped_in_export; two_owner = w.two_owner_comparisons;
          held = Id.Set.cardinal w.held; resets = w.resets; resets_stopped = w.resets_stopped; resets_refused = w.resets_refused;
          others_listed = w.others_listed; released_dirty = w.released_dirty; handoff = Id.Set.cardinal w.handoff; handoff_unsaid = Id.Set.cardinal w.handoff_unsaid; remakes = w.remakes; p5 = w.p5; r3 = w.r3;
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
     let collected = ref 0 and stopped = ref 0 and two = ref 0 and unbuilt = ref 0 and held = ref 0 and held_wiped = ref 0 in
     let reset = ref 0 and stopped_reset = ref 0 and refused_reset = ref 0 and listed = ref 0 and released = ref 0 and handoff = ref 0 and unsaid = ref 0 and remakes = ref 0 in
     for i = 1 to n do
       match case size (Seed.from (Int64.of_int (if deep = None then i else base + i))) with
       | Some t ->
           let c = Tree.value t in
           let o = Real_run.run c in
           if o.unbuilt then incr unbuilt;
           if o.collected > 0 then incr collected;
           if o.stopped_in_export > 0 then incr stopped;
           if o.two_owner > 0 then incr two;
           if o.held > 0 then begin
             incr held;
             if List.mem Wipe (snd c) then incr held_wiped
           end;
           if o.resets > 0 then incr reset;
           if o.resets_stopped > 0 then incr stopped_reset;
           if o.resets_refused > 0 then incr refused_reset;
           if o.others_listed > 0 then incr listed;
           if o.released_dirty > 0 then incr released;
           if o.handoff > 0 then incr handoff;
           if o.handoff_unsaid > 0 then incr unsaid;
           remakes := !remakes + o.remakes;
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
     Hashtbl.replace extra_counts "the hand-off gap, unsaid" !unsaid;
     (n, !collected, !stopped, !two, !unbuilt, !held, !held_wiped))

let print_counts () =
  let n, collected, stopped, two, unbuilt, held, held_wiped = Lazy.force counts in
  let pct x = 100 * x / n in
  Printf.eprintf "counts over %d runs: collect %d%%, stopped in an export %d%%, a two-owner comparison %d%%, not built %d; ending with a task held %d (%d with a switch)\n%!"
    n (pct collected) (pct stopped) (pct two) unbuilt held held_wiped;
  Printf.eprintf "  a reset %d%%, stopped %d%%, refused %d%%; another principal's slot listed %d%%; a sandbox released dirty %d%%; ending in the world's hand-off gap %d (%d.%d%%), of them unsaid %d (%d.%d%%); the sweep's remakes of a slot read before %d (R-2: each after a change)\n%!"
    (pct (extra "reset")) (pct (extra "reset stopped")) (pct (extra "reset refused")) (pct (extra "another principal's listed"))
    (pct (extra "released dirty")) (extra "the hand-off gap") (1000 * extra "the hand-off gap" / n / 10) (1000 * extra "the hand-off gap" / n mod 10)
    (extra "the hand-off gap, unsaid") (1000 * extra "the hand-off gap, unsaid" / n / 10) (1000 * extra "the hand-off gap, unsaid" / n mod 10)
    (extra "remakes");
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
  let n, collected, stopped, two, unbuilt, held, _ = Lazy.force counts in
  let collected = ref collected and stopped = ref stopped and two = ref two and unbuilt = ref unbuilt in
  let pct x = 100 * x / n in
  (* P1's excuse, a held occupant said (1.4), bounded: a change that
     passed P1 by holding more fails here. *)
  if held * 50 > n then count_fails "runs ending with a task held: %d of %d, over 2%%" held n;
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
  (* P5 judges something: a floor (C1 of the review of the world change). *)
  at_least "runs where P5 judges a slot" !p5_runs 20;
  at_least "runs where R-3 judges a slot" !r3_runs 20;
  (* The world's gap (the hand-off not modelled yet), under a ceiling: a
     change that passes P1 by more of it fails here. *)
  (* R-2 allows a remake only after a change; 0 over the suite's runs when
     it came in: at most one a run, so that churn shows. *)
  if extra "remakes" > n then count_fails "the sweep's remakes: %d over %d runs, over one a run" (extra "remakes") n;
  (* A regression guard only: 8% of the suite's 300 runs when it came in,
     9.7 to 10.5% of 20000 in the deep runs (80f2dfbq); it follows how
     often the generator makes two principals share a slot, so the count
     to watch is the unsaid one, below. Both go with the hand-off (3.1). *)
  if extra "the hand-off gap" * 100 > n * 12 then count_fails "runs ending in the world's hand-off gap: %d of %d, over 12%%" (extra "the hand-off gap") n;
  (* Where a task waits and nobody was told: 2.7% of the suite's runs and
     3.6 to 3.8% of 20000 in the deep runs (80f2dfbq), mostly after a
     switch, its maker's host no longer looking. *)
  if extra "the hand-off gap, unsaid" * 100 > n * 5 then count_fails "runs ending in the world's gap unsaid: %d of %d, over 5%%" (extra "the hand-off gap, unsaid") n

(* ---------- C1 and C2: the switch at the end, against no switch ---------- *)

(* Forked at the end (R6 of the review of ba335cde): the case's actions
   (Wipes inside included), then (a) the fair suffix, (b) a Wipe then the
   fair suffix. Each task's work in (b) is (a)'s; or Unknown with no
   evidence (C2: no volume, no sandbox); or not re-derived (a refusal, a
   round the sandbox moved past); or a held occupant, said (1.4's way in
   after a switch). Anything else fails, with both. And (b) pushes again
   nothing (a)'s prefix pushed, nor a head a person took off the forge. *)
module CW = World (Real)

type c_class = Equal | No_evidence | Forge_only | Not_rederived | Held | Handoff | Repushed | Noop_push

let no_evidence (b : CW.t) id =
  let r = CW.root_of b id in
  (not (Id.Map.mem r b.volumes)) && match Id.Map.find_opt r b.sandbox with None | Some CW.Absent -> true | Some _ -> false

let classify (a : CW.t) (b : CW.t) id =
  let wa = (State.get a.state id).hosted.work and wb = (State.get b.state id).hosted.work in
  let name w = (Hosted.to_flat (Hosted.with_work w Hosted.empty)).f_work in
  if wa = wb then Ok Equal
  else
    match (wa, wb) with
    | _, Unknown when no_evidence b id -> Ok No_evidence
    (* (a) has no evidence (its pinned slot's volume gone); (b), its pin
       gone, reads its rule's slot, where it has no branch: nothing to
       push at no tip. Both say there is no work. *)
    | Unknown, Nothing_to_push { tip = None } when no_evidence a id -> Ok No_evidence
    (* Pushed and collected before the switch: (b) finds no branch of it in
       any volume and records nothing to push at no tip (K-3), a settled
       value other than (a)'s. The forge has the work; but F-2 (its pull
       request) and F-3, F-4 (the forge watched) fire for At_forge only, so
       its pull request must exist before the switch (model 1.5, C1; the
       switch's preconditions). Its own class (the review of 85c33bf, R1). *)
    | At_forge _, Nothing_to_push { tip = None } when not (Id.Map.exists (fun _ (v : CW.volume) -> Id.Map.mem id v.branches) b.volumes) ->
        Ok Forge_only
    | Refused _, _ -> Ok Not_rederived
    | At_forge { head = h; _ }, At_forge { head = h'; _ } when h = h' -> Ok Not_rederived
    (* A person merged it by hand (its head in the base): (a) keeps what it
       pushed, said; (b) reads the volume, nothing over the base. *)
    (* At whatever head it was merged: another's push over it first, then
       the merge (seed 639489287, the review of 3ba6271's D1). *)
    | At_forge _, Nothing_to_push _ when Id.Map.mem id b.merged -> Ok Not_rederived
    | _ when Id.Set.mem id a.held || Id.Set.mem id b.held -> Ok Held
    (* The world's gap, the hand-off not modelled yet (coalesce-61 on
       97c4e3b1): counted, under a ceiling. *)
    | _ when Id.Set.mem id a.handoff || Id.Set.mem id b.handoff -> Ok Handoff
    | _ -> Error (Printf.sprintf "%s: %s in (a), %s in (b)" (Id.to_string id) (name wa) (name wb))

let settled x =
  match
    CW.fair_suffix x ~rounds:5;
    CW.p1 x
  with
  | () -> Ok ()
  | exception Broken m -> Error m

let c1_case ((shape, pins), actions) =
  if shape = [] then None
  else
  match CW.make ~pins shape with
  | exception _ -> None
  | w -> (
      match CW.run w actions with
      | exception Broken _ -> None
      | () -> (
          let prefix = w.pushes and gone = w.gone and forge_then = w.forge in
          let a = CW.copy w and b = CW.copy w in
          match settled a with
          | Error _ -> None
          | Ok () -> (
              CW.wipe b;
              match settled b with
              | Error m -> Some (Error ("(b) broke: " ^ m))
              | Ok () -> (
                  let since = List.filteri (fun i _ -> i < List.length b.pushes - List.length prefix) b.pushes in
                  (* A head a person took off the forge, pushed back after the
                     switch: its F-3/F-4 mark is not re-derived. Accepted,
                     and counted before the switch (Ilias's (a) of question
                     5eb22795 on g028244k): counted here. Any other head
                     pushed before, pushed again: fails. *)
                  let repushed = List.filter (fun p -> List.mem p gone) since in
                  (* A head the forge still had at the switch, pushed again:
                     changes nothing there; counted. K-4 adopts the forge's
                     head only from Unknown, so the order is: the task's rule
                     slot judged first, with no branch of it (K-3, nothing to
                     push at no tip: its volume another owner's, outside the
                     scope); then that volume's record pins it there, and
                     its tip there is judged against "nothing to push": K-5,
                     an export of the head the forge has. Seen at seed
                     279515077 under 85c33bf; not in 20000 runs since the
                     first prompt by occupancy and the late answers. *)
                  let at_forge_then (id, h) =
                    match Id.Map.find_opt id forge_then with Some (c :: _) -> Hosted.head_to_string h = Hosted.head_to_string (head_of c) | _ -> false
                  in
                  let noop = List.filter (fun p -> List.mem p prefix && (not (List.mem p gone)) && at_forge_then p) since in
                  match List.find_opt (fun p -> List.mem p prefix && (not (List.mem p gone)) && not (at_forge_then p)) since with
                  | Some (id, h) -> Some (Error (Printf.sprintf "(b) pushed %s at %s again" (Id.to_string id) (Hosted.head_to_string h)))
                  | None ->
                      (* The tasks with export work (done, in review): what
                         C1 is about; an open task's value is its own
                         session's business (A1). *)
                      let judged = Array.to_list w.tasks |> List.filter (fun id -> N.has_export_work (CW.view b id)) in
                      Some
                        (List.fold_left
                           (fun acc id -> match (acc, classify a b id) with Error e, _ | _, Error e -> Error e | Ok l, Ok c -> Ok (c :: l))
                           (Ok (List.map (fun _ -> Repushed) repushed @ List.map (fun _ -> Noop_push) noop)) judged)))))

(* The classes over the suite's 300 runs, or a deep run's own; printed on
   stderr before the tests (as the counts), with the runs not judged. *)
let c1_counts =
  lazy
    (let n = Option.value deep ~default:300 in
     let count = Hashtbl.create 8 and skipped = ref 0 and first_noop = ref None in
     let failure = ref None in
     for i = 1 to n do
       match case size (Seed.from (Int64.of_int (base + i))) with
       | Some t -> (
           let c = Tree.value t in
           match c1_case c with
           | None -> incr skipped
           | Some (Error e) -> if !failure = None then failure := Some (base + i, e, c)
           | Some (Ok classes) ->
               if List.mem Noop_push classes && !first_noop = None then first_noop := Some (base + i);
               List.iter (fun k -> Hashtbl.replace count k (1 + Option.value (Hashtbl.find_opt count k) ~default:0)) classes)
       | None -> incr skipped
     done;
     (n, count, !skipped, !first_noop, !failure))

let c1_get k = let _, count, _, _, _ = Lazy.force c1_counts in Option.value (Hashtbl.find_opt count k) ~default:0
let c1_total () = c1_get Equal + c1_get No_evidence + c1_get Forge_only + c1_get Not_rederived + c1_get Held + c1_get Handoff

let print_c1 () =
  let n, _, skipped, first_noop, _ = Lazy.force c1_counts in
  Printf.eprintf
    "C1/C2 over %d runs (%d not judged: unbuilt, broken before, or (a) not settled), %d tasks: equal %d, no evidence %d, at the forge only %d, not re-derived %d, held %d, the world's hand-off gap %d; heads a person removed, pushed back %d; heads at the forge pushed again %d%s\n%!"
    n skipped (c1_total ()) (c1_get Equal) (c1_get No_evidence) (c1_get Forge_only) (c1_get Not_rederived) (c1_get Held) (c1_get Handoff) (c1_get Repushed) (c1_get Noop_push)
    (match first_noop with Some sd -> Printf.sprintf " (first at seed %d)" sd | None -> "")

(* The classification's fixed cases. D1 of the review of 3ba6271 (seed
   639489287): pushed, another's push over it, a person's merge and
   delete: (a) at the forge, (b) nothing to push: not re-derived. *)
let test_c1_fixed () =
  match c1_case (([ (0, []) ], []), [ During_pass (1, 1, [ Turn_start 0 ]); Pass 1; Commit (0, 0); Complete 0; Turn_end 0; Pass 0; Forge_push 0; Merge_and_delete 0 ]) with
  | Some (Ok classes) -> Alcotest.(check bool) "merged at another's head: not re-derived" true (List.mem Not_rederived classes)
  | Some (Error e) -> Alcotest.failf "C1: %s" e
  | None -> Alcotest.fail "not judged"

let test_c1_c2 () =
  (match search ~count:(Option.value deep ~default:300) case (fun c -> match c1_case c with Some (Error _) -> true | _ -> false) with
  | Some (seed, c) ->
      Alcotest.failf "C1/C2, seed %d (COALESCE_SEED=%d replays it): %s\n  %s" seed seed
        (match c1_case c with Some (Error e) -> e | _ -> "") (show_case c)
  | None -> ());
  let n, _, skipped, _, _ = Lazy.force c1_counts in
  let total = c1_total () and get = c1_get in
  (* Not judged: an empty shape (never drawn), or the prefix broken or (a)
     unsettled (never, by the properties test on the same cases): 0 in
     practice; the ceiling guards a change that would make it otherwise. *)
  if skipped * 4 > n then Alcotest.failf "C1/C2: %d of %d runs not judged" skipped n;
  if get Noop_push * 20 > total then Alcotest.failf "heads at the forge pushed again over a twentieth (%d of %d)" (get Noop_push) total;
  if get Equal * 2 < total then Alcotest.failf "C1: under half the tasks equal (%d of %d)" (get Equal) total;
  if get No_evidence = 0 then Alcotest.fail "C2: no task left Unknown with no evidence";
  if get Forge_only * 10 > total then Alcotest.failf "at the forge only over a tenth (%d of %d)" (get Forge_only) total;
  if get Not_rederived * 10 > total then Alcotest.failf "not re-derived over a tenth (%d of %d)" (get Not_rederived) total;
  if get Held * 10 > total then Alcotest.failf "held over a tenth (%d of %d)" (get Held) total

(* ---------- Wrong variants: each must fail (R9) ---------- *)

module Sh4_dropped : Under_test = struct
  include Real
  let strip (s : N.slot_observed) = N.Testing.unchecked ~members:Id.Map.empty ~forges:Id.Map.empty s
  let slot_needs s = N.slot_needs (strip s)
  let collectable s = N.collectable (strip s)
end

(* Parked, not run, and why (coalesce-61's item, the parked variant): a
   missing mark read clean cannot lose a commit any more. At the switch
   every value is empty, so every member is Unknown, which holds its slot's
   volume (SH-4) until a comparison of it, and that comparison records
   the volume's occupants first; a task no rule gives the volume any more
   is then an occupant, and holds it too. What the missing mark's dirty
   reading still buys is progress (the comparison asked at once), which
   the fixed run "the switch, a missing mark read dirty" shows settling. *)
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

(* No hold after the switch (model 1.4, "unswept"): a progress rule, so
   it must fail on P1 (or S3), never on S1. *)
module No_hold : Under_test = struct
  include Real
  let first_prompt ~unswept:_ ~views v = match N.first_prompt ~unswept:Id.Set.empty ~views v with `Unswept _ -> `Go | x -> x
  let comparison ~me s = N.comparison ~me (N.Testing.unchecked ~unswept:Id.Set.empty s)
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

let test_lost_properties () =
  match search lost_case (fun c -> (Real_run.run c).broke <> None) with
  | None -> ()
  | Some (seed, c) -> Alcotest.failf "lost work, seed %d (COALESCE_SEED=%d replays it): %s\n  %s" seed seed (Option.get (Real_run.run c).broke) (show_case c)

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
   ending with a task held (a held occupant, waiting on a person: what
   P1 excuses, 1.4) where the real code holds none. *)
let must_fail_progress name ?(by = "P1") ?(gen = case) (module U : Under_test) () =
  let module R = Run (U) in
  let p1 c =
    let real = Real_run.run c in
    real.broke = None && real.held = 0
    &&
    let v = R.run c in
    match v.broke with
    | Some m -> String.starts_with ~prefix:by m
    | None -> by = "P1" && v.held > 0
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
  print_c1 ();
  Alcotest.run "coalesce.runs"
    [
      ( "properties",
        [ Alcotest.test_case "S1, P1 over generated runs" `Quick test_properties;
          Alcotest.test_case "the runs reach what S1 judges" `Quick test_counts;
          Alcotest.test_case "C1, C2: the switch at the end" `Quick test_c1_c2;
          Alcotest.test_case "C1's classes, fixed cases" `Quick test_c1_fixed;
          Alcotest.test_case "S1, P1 over late answers (T1)" `Quick test_late_properties;
          Alcotest.test_case "S1, P1 over lost work (L1)" `Quick test_lost_properties ] );
      ( "wrong variants fail",
        [ Alcotest.test_case "SH-4 dropped" `Quick (must_fail "SH-4 dropped" (module Sh4_dropped));
          Alcotest.test_case "Compared while a turn runs" `Quick (must_fail "compared during a turn" (module Compared_during_turn));
          Alcotest.test_case "Compared with the turn read after the status" `Quick
            (must_fail "turn read after the status" ~order:Turn_after_status (module Real));
          Alcotest.test_case "Compared with a member exported" `Quick (must_fail "compared with an export" (module Compared_with_export));
          Alcotest.test_case "collected without Collecting" `Quick (must_fail "collects without collecting" ~gen:collection_race_case (module Collects_without_collecting));
          Alcotest.test_case "the turn restarts at 1 after a collection" `Quick (must_fail "the turn restarts" ~gen:late_case (module Turn_restarts));
          Alcotest.test_case "no hold after the switch (P1, not S1)" `Quick (must_fail_progress "no hold" (module No_hold));
          Alcotest.test_case "a reset written as a clean mark" `Quick (must_fail "reset marks clean" (module Reset_marks_clean));
          Alcotest.test_case "never swept again (P5, not S1)" `Quick (must_fail_progress "never swept again" ~by:"P" ~gen:shared_case (module Never_swept_again));
          Alcotest.test_case "releasable reads the said list (R-3, not S1)" `Quick
            (must_fail_progress "releasable reads the said list" ~by:"R-3" ~gen:shared_case (module Releasable_reads_said));
          Alcotest.test_case "K-3 on an absent branch (L1, P1 not S1)" `Quick
            (must_fail_progress "K-3 on an absent branch" ~gen:lost_case (module K3_on_absent_branch));
          Alcotest.test_case "always swept again (R-2)" `Quick (must_fail "always swept again" ~by:"R-2" ~gen:resweep_case (module Always_swept_again));
          Alcotest.test_case "another principal's slot read as absent" `Quick
            (must_fail "others absent" ~by:"Lost said" (module Others_absent)); ] );
    ]
