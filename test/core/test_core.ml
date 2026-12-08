open Coalesce_core

(* ---------- Helpers ---------- *)

(* An entry key for tests: [n]'s suffix in a fixed second. *)
let test_key n =
  Result.get_ok (Entry.Key.of_string (Printf.sprintf "20261111T120000Z-000%d" n))

let h = Handle.of_string_exn
let ilias = h "ilias"
let bob = h "bob"
let agent = h "agent-1"
let now = Timestamp.of_string_exn "2026-11-11T12:00:00Z"
let ctx ?(actor = ilias) () = { Op.actor; now; is_member = (fun _ -> true); kind = Human }

(* Readable ids: pad a short name into a valid id, e.g. "a" -> "a0000000". *)
let id s = Id.of_string_exn (s ^ String.make (8 - String.length s) '0')

let ok_or_fail = function
  | Ok x -> x
  | Error e -> Alcotest.failf "unexpected error: %a" Op.pp_error e

let apply ?actor st op = fst (ok_or_fail (Op.apply (ctx ?actor ()) st op))

let expect_error ?actor st op =
  match Op.apply (ctx ?actor ()) st op with
  | Ok _ -> Alcotest.failf "expected %s to fail" (Op.name op)
  | Error e -> e

let create ?owner ?parent ?(deps = []) name =
  Op.Create
    {
      id = id name;
      task =
        Op.create ~title:("Task " ^ name) ~description:"Do it." ?owner ?parent:(Option.map id parent)
          ~depends_on:(Id.Set.of_list (List.map id deps)) ();
    }

let build ops = List.fold_left (fun st op -> apply st op) State.empty ops
let eff_t = Alcotest.testable Eff.pp Eff.equal
let check_eff st name expected = Alcotest.check eff_t ("eff " ^ name) expected (State.eff st (id name))

let readiness_t =
  Alcotest.testable
    (fun ppf r ->
      Format.pp_print_string ppf
        (match r with None -> "none" | Some r -> State.Readiness.to_string r))
    ( = )

let check_ready st name expected =
  Alcotest.check readiness_t ("readiness " ^ name) expected (State.readiness st (id name))

let status st name = (Task.status (State.get st (id name)))
let status_t = Alcotest.testable (fun ppf s -> Format.pp_print_string ppf (Task.status_to_string s)) ( = )
let check_status st name expected = Alcotest.check status_t ("status " ^ name) expected (status st name)

let assert_valid st =
  match Validate.check st with
  | [], _ -> ()
  | vs, _ ->
      Alcotest.failf "invalid state: %a"
        (Format.pp_print_list Validate.pp_violation) vs

(* ---------- Scalars ---------- *)

(* The one prefix resolution (xmtg3j0s): an id among them, a prefix of one,
   of several, of none; not a prefix at all. *)
let test_resolve_prefix () =
  let ids = List.map (fun s -> Result.get_ok (Id.of_string s)) [ "abcd2345"; "abce6789"; "zzzz2345" ] in
  let resolve = Id.resolve_prefix ~mem:(fun i -> List.exists (Id.equal i) ids) (List.to_seq ids) in
  let show = function
    | Ok i -> "ok " ^ Id.to_string i
    | Error `Not_found -> "not found"
    | Error (`Ambiguous l) -> "ambiguous " ^ String.concat "," (List.map Id.to_string l)
  in
  let check what input expected = Alcotest.(check string) what expected (show (resolve input)) in
  check "an id" "abcd2345" "ok abcd2345";
  check "a prefix of one" "z" "ok zzzz2345";
  check "a prefix of several, in order" "abc" "ambiguous abcd2345,abce6789";
  check "a prefix of none" "q" "not found";
  check "not a prefix (a character no id has)" "ab!" "not found";
  check "empty" "" "not found";
  check "an id not among them" "qqqq2345" "not found"

(* Task.link_rels: each rel once, in index order (a new rel gets an index
   by the exhaustive match, and must then be in the list). *)
let test_link_rels () =
  Alcotest.(check (list int)) "in index order" (List.init (List.length Task.link_rels) Fun.id) (List.map Task.link_rel_index Task.link_rels);
  List.iter (fun r -> Alcotest.(check bool) "round trip" true (Task.link_rel_of_string (Task.link_rel_to_string r) = Ok r)) Task.link_rels

(* Eff.all: each effective status once, in index order (a new one, placed
   by Eff.index's exhaustive match, must be listed too). *)
let test_eff_all () =
  Alcotest.(check (list int)) "all, in index order" (List.init (List.length Eff.all) Fun.id) (List.map Eff.index Eff.all);
  Alcotest.(check int) "each once" (List.length Eff.all)
    (List.length (List.sort_uniq compare (List.map Eff.to_string Eff.all)))

let test_ids () =
  Alcotest.(check bool) "valid" true (Result.is_ok (Id.of_string "k3m9x2qa"));
  Alcotest.(check bool) "too short" true (Result.is_error (Id.of_string "k3m9x2q"));
  Alcotest.(check bool) "excluded letter" true (Result.is_error (Id.of_string "k3m9x2qi"));
  Alcotest.(check bool) "uppercase" true (Result.is_error (Id.of_string "K3M9X2QA"));
  let st = Random.State.make [| 42 |] in
  for _ = 1 to 100 do
    let g = Id.generate st in
    Alcotest.(check bool) "generated is valid" true (Result.is_ok (Id.of_string (Id.to_string g)))
  done

let test_handles () =
  List.iter
    (fun (s, ok) -> Alcotest.(check bool) s ok (Result.is_ok (Handle.of_string s)))
    [ ("ilias", true); ("agent-1", true); ("a", false); ("1abc", false); ("Bob", false);
      ("a_b", false); (String.make 32 'a', true); (String.make 33 'a', false) ]

let test_timestamps () =
  List.iter
    (fun (s, ok) -> Alcotest.(check bool) s ok (Result.is_ok (Timestamp.of_string s)))
    [ ("2026-11-11T15:37:00Z", true); ("2026-02-29T00:00:00Z", false);
      ("2024-02-29T00:00:00Z", true); ("2026-11-11T24:00:00Z", false);
      ("2026-11-11 15:37:00Z", false); ("2026-11-11T15:37:00", false) ];
  Alcotest.(check bool) "date" true (Result.is_ok (Date.of_string "2026-12-31"));
  Alcotest.(check bool) "bad date" true (Result.is_error (Date.of_string "2026-13-01"))

(* ---------- Effective status (§3.3) ---------- *)

let test_eff () =
  let st = build [ create "p"; create ~parent:"p" "a"; create ~parent:"p" "b" ] in
  check_status st "p" Open;
  check_eff st "p" Todo;
  let st = apply st (Op.Start (id "a")) in
  check_eff st "p" In_progress;
  let st = apply st (Op.Complete { task = id "a"; force = false; reason = None }) in
  check_eff st "p" In_progress;
  let st = apply st (Op.Cancel { task = id "b"; reason = "not needed" }) in
  check_eff st "p" Done;
  check_status st "p" Open;
  (* All children cancelled: derived cancelled. *)
  let st2 = build [ create "q"; create ~parent:"q" "c" ] in
  let st2 = apply st2 (Op.Cancel { task = id "c"; reason = "no" }) in
  check_eff st2 "q" Cancelled;
  check_status st2 "q" Open

(* ---------- Readiness and inherited dependencies (§3.4) ---------- *)

let test_readiness () =
  let st = build [ create "b"; create "p" ~deps:[ "b" ]; create ~parent:"p" "a" ] in
  (* a inherits p's dependency on b. *)
  check_ready st "a" (Some Blocked);
  check_ready st "p" None;
  let st = apply st (Op.Complete { task = id "b"; force = false; reason = None }) in
  check_ready st "a" (Some Ready);
  let st = apply st (Op.Reopen { task = id "b"; reason = "bug" }) in
  check_ready st "a" (Some Blocked);
  let st = apply st (Op.Cancel { task = id "b"; reason = "dropped" }) in
  check_ready st "a" (Some Broken)

let test_dep_on_internal () =
  let st = build [ create "p"; create ~parent:"p" "x"; create ~parent:"p" "y"; create ~deps:[ "p" ] "d" ] in
  let st = apply st (Op.Complete { task = id "x"; force = false; reason = None }) in
  check_ready st "d" (Some Blocked);
  let st = apply st (Op.Complete { task = id "y"; force = false; reason = None }) in
  check_ready st "d" (Some Ready)

(* ---------- Constraint graph (§3.5, I4) ---------- *)

let is_rejected_with code e =
  match e with
  | Op.Invariant vs -> List.exists (fun v -> Validate.code v = code) vs
  | _ -> false

let test_cycles () =
  let st = build [ create "a"; create "b" ~deps:[ "a" ] ] in
  let e = expect_error st (Op.Dep_add { dependent = id "a"; prereq = id "b" }) in
  Alcotest.(check bool) "direct cycle" true (is_rejected_with "dep_cycle" e);
  (* Ancestor / descendant. *)
  let st = build [ create "p"; create ~parent:"p" "c" ] in
  let e = expect_error st (Op.Dep_add { dependent = id "c"; prereq = id "p" }) in
  Alcotest.(check bool) "child on parent" true (is_rejected_with "dep_ancestry" e);
  let e = expect_error st (Op.Dep_add { dependent = id "p"; prereq = id "c" }) in
  Alcotest.(check bool) "parent on child" true (is_rejected_with "dep_ancestry" e);
  (* SPEC example: a child of p, p depends on b, b depends on a. *)
  let st = build [ create "p"; create ~parent:"p" "a"; create "b" ~deps:[ "a" ] ] in
  let e = expect_error st (Op.Dep_add { dependent = id "p"; prereq = id "b" }) in
  Alcotest.(check bool) "cycle through inheritance" true (is_rejected_with "dep_cycle" e);
  (* A diamond is fine. *)
  let st =
    build [ create "a"; create "b" ~deps:[ "a" ]; create "c" ~deps:[ "a" ]; create "d" ~deps:[ "b"; "c" ] ]
  in
  assert_valid st

(* ---------- Operations (§4) ---------- *)

let test_create_under_leaf () =
  let st = build [ create "p" ] in
  let st = apply st (Op.Start (id "p")) in
  let st = apply st (create ~parent:"p" "c") in
  check_status st "p" Open;
  let st2 = build [ create "q" ] in
  let st2 = apply st2 (Op.Complete { task = id "q"; force = false; reason = None }) in
  ignore (expect_error st2 (create ~parent:"q" "c"));
  let st3 = build [ create "r" ] in
  let st3 = apply st3 (Op.Cancel { task = id "r"; reason = "x" }) in
  ignore (expect_error st3 (create ~parent:"r" "c"))

let test_complete () =
  let st = build [ create "a"; create "b" ~deps:[ "a" ] ] in
  (match expect_error st (Op.Complete { task = id "b"; force = false; reason = None }) with
  | Op.Not_ready _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  (match expect_error st (Op.Complete { task = id "b"; force = true; reason = None }) with
  | Op.Precondition _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  let st = apply st (Op.Complete { task = id "b"; force = true; reason = Some "urgent" }) in
  let b = State.get st (id "b") in
  Alcotest.(check bool) "forced_over" true (Id.Set.equal (Task.forced_over b) (Id.Set.singleton (id "a")));
  Alcotest.(check bool) "closed" true (Option.is_some (Task.closed b));
  (* Internal tasks cannot be completed directly. *)
  let st = build [ create "p"; create ~parent:"p" "c" ] in
  ignore (expect_error st (Op.Complete { task = id "p"; force = false; reason = None }))

let test_ownership () =
  let st = build [ create "a" ] in
  (match expect_error ~actor:bob st (Op.Start (id "a")) with
  | Op.Not_owner _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  let st = apply ~actor:bob st (Op.Assign { task = id "a"; owner = bob; steal = false }) in
  let st = apply ~actor:bob st (Op.Start (id "a")) in
  (* Release (O5c): only the owner, only in progress; back to todo, still bob's. *)
  (match expect_error ~actor:agent st (Op.Release (id "a")) with
  | Op.Not_owner _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  let released = apply ~actor:bob st (Op.Release (id "a")) in
  check_status released "a" Todo;
  ignore (expect_error ~actor:bob released (Op.Release (id "a")));
  (* In progress for bob: the agent must steal. *)
  (match expect_error ~actor:agent st (Op.Assign { task = id "a"; owner = agent; steal = false }) with
  | Op.Steal_required _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  let st = apply ~actor:agent st (Op.Assign { task = id "a"; owner = agent; steal = true }) in
  let st = apply ~actor:agent st (Op.Complete { task = id "a"; force = false; reason = None }) in
  check_status st "a" Done;
  let st2 = build [ create "x" ] in
  match Op.apply { (ctx ()) with is_member = Handle.equal ilias } st2
          (Op.Assign { task = id "x"; owner = bob; steal = false }) with
  | Error (Op.Not_member _) -> ()
  | _ -> Alcotest.fail "expected Not_member"

(* Review (SPEC §3.2, O7 with reviewers, O13): complete submits; a request
   for changes sends it back; done once every reviewer approves, unless a
   pull request is still to merge; the owner withdraws it with start. *)
let test_review () =
  let reviewers l = Op.Edit { task = id "a"; patch = { Op.empty_patch with reviewers = Some (Handle.Set.of_list l) } } in
  let complete = Op.Complete { task = id "a"; force = false; reason = None } in
  let review ?(approve = true) () = Op.Review { task = id "a"; approve; round = None } in
  let st = build [ create ~owner:agent "a"; reviewers [ ilias; bob ] ] in
  let st = apply ~actor:agent st (Op.Start (id "a")) in
  (* Not in review: no verdict. *)
  ignore (expect_error ~actor:ilias st (review ()));
  let st = apply ~actor:agent st complete in
  check_status st "a" In_review;
  check_eff st "a" Eff.In_review;
  Alcotest.(check int) "round 1" 1 (State.get st (id "a")).round;
  assert_valid st;
  (* Only reviewers. *)
  (match expect_error ~actor:agent st (review ()) with
  | Op.Precondition _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  (* One approval: still in review. *)
  let st1 = apply ~actor:ilias st (review ()) in
  check_status st1 "a" In_review;
  (* A request for changes: back to its owner. *)
  let back = apply ~actor:bob st1 (review ~approve:false ()) in
  check_status back "a" In_progress;
  (* Submitted again: a new round, earlier verdicts gone. *)
  let again = apply ~actor:agent back complete in
  Alcotest.(check int) "round 2" 2 (State.get again (id "a")).round;
  Alcotest.(check int) "verdicts cleared" 0 (List.length (State.get again (id "a")).verdicts);
  (* On a round (4dpmaecz): this one's, taken; another's, refused, approved or
     not. *)
  let on round approve = Op.Review { task = id "a"; approve; round = Some round } in
  Alcotest.(check int) "on this round: taken" 1 (List.length (State.get (apply ~actor:ilias again (on 2 true)) (id "a")).verdicts);
  check_status (apply ~actor:ilias again (on 2 false)) "a" In_progress;
  List.iter
    (fun (round, approve) ->
      match expect_error ~actor:ilias again (on round approve) with
      | Op.Precondition { field = Some "round"; _ } -> ()
      | e -> Alcotest.failf "wrong error: %a" Op.pp_error e)
    [ (1, true); (1, false); (3, true) ];
  (* Both approve: done. *)
  let done_ = apply ~actor:bob (apply ~actor:ilias again (review ())) (review ()) in
  check_status done_ "a" Done;
  assert_valid done_;
  (* With a pull request to merge: approved, still in review; its owner
     completes it (after the merge). *)
  let pr = Op.Edit { task = id "a"; patch = { Op.empty_patch with set_fields = [ ("host.pr", "https://x/pull/1") ] } } in
  let withpr = apply ~actor:bob (apply ~actor:ilias (apply ~actor:agent again pr) (review ())) (review ()) in
  check_status withpr "a" In_review;
  Alcotest.(check bool) "approved" true (Task.approved (State.get withpr (id "a")));
  check_status (apply ~actor:agent withpr complete) "a" Done;
  (* Withdrawn by its owner. *)
  check_status (apply ~actor:agent again (Op.Start (id "a"))) "a" In_progress;
  (* Submitted forced past a prerequisite, which is then done: once
     approved, the completion forces past nothing (forced_over empty), and
     the reason given at the submission is kept as the close reason, not
     dropped (7qc1qcd7: a reason given is never lost). *)
  let st = build [ create "p"; create ~owner:agent ~deps:[ "p" ] "f" ] in
  let st = apply st (Op.Edit { task = id "f"; patch = { Op.empty_patch with reviewers = Some (Handle.Set.singleton ilias) } }) in
  let st = apply ~actor:agent st (Op.Edit { task = id "f"; patch = { Op.empty_patch with set_fields = [ ("host.pr", "https://x/pull/2") ] } }) in
  let st = apply ~actor:agent st (Op.Start (id "f")) in
  let st = apply ~actor:agent st (Op.Complete { task = id "f"; force = true; reason = Some "p is late" }) in
  check_status st "f" In_review;
  let st = apply st (Op.Complete { task = id "p"; force = false; reason = None }) in
  let st = apply ~actor:ilias st (Op.Review { task = id "f"; approve = true; round = None }) in
  let st = apply ~actor:agent st (Op.Complete { task = id "f"; force = false; reason = None }) in
  check_status st "f" Done;
  Alcotest.(check (option string)) "the submission's reason kept" (Some "p is late") (Task.close_reason (State.get st (id "f")));
  Alcotest.(check bool) "nothing forced past at the end" true (Id.Set.is_empty (Task.forced_over (State.get st (id "f"))));
  assert_valid st;
  (* Without reviewers, complete completes. *)
  let plain = build [ create "b" ] in
  check_status (apply plain (Op.Complete { task = id "b"; force = false; reason = None })) "b" Done;
  (* A submission asks its reviewers. *)
  let events = Event.diff ~actor:(Some agent) back again in
  Alcotest.(check bool) "review_requested to both" true
    (List.exists
       (fun (e : Event.t) ->
         match e.kind with
         | Event.Review_requested { round = 2; _ } -> Handle.Set.equal e.recipients (Handle.Set.of_list [ ilias; bob ])
         | _ -> false)
       events);
  (* A reviewer added while it is in review is asked too, alone. *)
  let edit_reviewers l = Op.Edit { task = id "a"; patch = { Op.empty_patch with reviewers = Some (Handle.Set.of_list l) } } in
  let only_ilias = apply again (edit_reviewers [ ilias ]) in
  check_status only_ilias "a" In_review;
  let both = apply only_ilias (edit_reviewers [ ilias; bob ]) in
  Alcotest.(check bool) "the added reviewer asked" true
    (List.exists
       (fun (e : Event.t) ->
         match e.kind with Event.Review_requested _ -> Handle.Set.equal e.recipients (Handle.Set.singleton bob) | _ -> false)
       (Event.diff ~actor:(Some ilias) only_ilias both))

(* The review fixes of 84jyqfmf (§1.2, §1.3, §1.4). *)
let test_review_rules () =
  let reviewers name l =
    Op.Edit { task = id name; patch = { Op.empty_patch with reviewers = Some (Handle.Set.of_list l) } }
  in
  let complete ?(force = false) ?reason name = Op.Complete { task = id name; force; reason } in
  let review ?(approve = true) name = Op.Review { task = id name; approve; round = None } in
  (* §1.2: the owner listed among its reviewers is not counted. *)
  let st = build [ create ~owner:ilias "a"; reviewers "a" [ ilias; bob ]; create ~owner:ilias "b"; reviewers "b" [ ilias ] ] in
  let st = apply st (complete "a") in
  check_status st "a" In_review;
  check_status (apply ~actor:bob st (review "a")) "a" Done;
  check_status (apply st (complete "b")) "b" Done;
  (* §1.4: complete again while in review: refused, the verdicts kept. *)
  let st = build [ create ~owner:agent "c"; reviewers "c" [ ilias; bob ] ] in
  let st = apply ~actor:ilias (apply ~actor:agent st (complete "c")) (review "c") in
  (match expect_error ~actor:agent st (complete "c") with
  | Op.Precondition _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  Alcotest.(check int) "verdict kept" 1 (List.length (State.get st (id "c")).verdicts);
  (* Withdrawn, then submitted again: a new round. *)
  let again = apply ~actor:agent (apply ~actor:agent st (Op.Start (id "c"))) (complete "c") in
  Alcotest.(check int) "round 2, no verdict" 0 (List.length (State.get again (id "c")).verdicts);
  (* §1.3: a forced submission keeps its force and reason to the end. *)
  let st = build [ create "p"; create ~owner:agent ~deps:[ "p" ] "d"; reviewers "d" [ ilias ] ] in
  let st = apply ~actor:agent st (complete ~force:true ~reason:"urgent" "d") in
  check_status st "d" In_review;
  assert_valid st;
  let done_ = apply st (review "d") in
  check_status done_ "d" Done;
  let d = State.get done_ (id "d") in
  Alcotest.(check bool) "forced over p" true (Id.Set.mem (id "p") (Task.forced_over d));
  Alcotest.(check (option string)) "its reason" (Some "urgent") (Task.close_reason d);
  assert_valid done_;
  (* With a pull request: approved, then completed by its owner without
     force (after the merge). *)
  let pr = Op.Edit { task = id "d"; patch = { Op.empty_patch with set_fields = [ ("host.pr", "https://x/pull/1") ] } } in
  let st2 = apply ~actor:agent st pr |> fun st -> apply st (review "d") in
  check_status st2 "d" In_review;
  let merged = apply ~actor:agent st2 (complete "d") in
  check_status merged "d" Done;
  Alcotest.(check (option string)) "still its reason" (Some "urgent") (Task.close_reason (State.get merged (id "d")));
  assert_valid merged;
  (* Withdrawing ends the round, force and all. *)
  let w = apply ~actor:agent st (Op.Start (id "d")) in
  Alcotest.(check bool) "force gone" true (Id.Set.is_empty (Task.forced_over (State.get w (id "d"))));
  assert_valid w;
  (* So does a request for changes (the verdict kept). *)
  let st3 = build [ create "q"; create ~owner:agent ~deps:[ "q" ] "e"; reviewers "e" [ ilias ] ] in
  let st3 = apply ~actor:agent st3 (complete ~force:true ~reason:"urgent" "e") in
  let back = apply st3 (review ~approve:false "e") in
  let e = State.get back (id "e") in
  Alcotest.(check bool) "changes: force gone" true (Id.Set.is_empty (Task.forced_over e) && Task.close_reason e = None);
  Alcotest.(check int) "the verdict kept" 1 (List.length e.verdicts);
  (* An owner change settles the review: its only reviewer made owner, it
     has none left, back in progress. *)
  let st4 = build [ create ~owner:agent "f"; reviewers "f" [ bob ] ] in
  let st4 = apply ~actor:agent st4 (complete "f") in
  let reassigned = apply st4 (Op.Assign { task = id "f"; owner = bob; steal = false }) in
  check_status reassigned "f" In_progress;
  (* 84jyqfmf §3.1: an owner change withdraws a submission (its pull
     request's gate with it) and drops the host's fields, whoever the new
     owner; only the owner writes them. *)
  let st5 = build [ create ~owner:agent "g"; reviewers "g" [ ilias; bob ] ] in
  let st5 = apply ~actor:agent st5 (complete "g") in
  let host = Op.Edit { task = id "g"; patch = { Op.empty_patch with set_fields = [ (Task.Host.pr, "https://x/pull/2"); ("mine", "kept") ] } } in
  (match Op.apply (ctx ~actor:ilias ()) st5 host with
  | Error (Op.Not_owner _) -> ()
  | _ -> Alcotest.fail "host.pr written by someone else than the owner");
  let st5 = apply ~actor:agent st5 host in
  let st5 = apply ~actor:bob st5 (review "g") in
  let moved = apply st5 (Op.Assign { task = id "g"; owner = ilias; steal = false }) in
  let g = State.get moved (id "g") in
  check_status moved "g" In_progress;
  Alcotest.(check int) "its verdicts gone" 0 (List.length g.verdicts);
  Alcotest.(check bool) "host fields dropped" false (Task.awaits_merge g);
  Alcotest.(check (option string)) "the user's kept" (Some "kept") (Task.String_map.find_opt "mine" g.fields);
  assert_valid moved;
  (* A steal drops them too. *)
  let st6 = build [ create ~owner:agent "h" ] in
  let st6 = apply ~actor:agent st6 (Op.Claim { task = id "h"; steal = false }) in
  let st6 = apply ~actor:agent st6 (Op.Edit { task = id "h"; patch = { Op.empty_patch with set_fields = [ (Task.Host.acp_session, "s1") ] } }) in
  let stolen = apply ~actor:ilias st6 (Op.Claim { task = id "h"; steal = true }) in
  Alcotest.(check bool) "stolen: host fields dropped" true
    (Task.String_map.is_empty (Task.Host.only (State.get stolen (id "h")).fields))

(* Leaving (SPEC §1.3), in core (Op.leave): who takes what, and the
   notes. *)
let test_leave () =
  let reviewers name l = Op.Edit { task = id name; patch = { Op.empty_patch with reviewers = Some (Handle.Set.of_list l) } } in
  let complete name = Op.Complete { task = id name; force = false; reason = None } in
  let leave ?reassign_to ?(keep_tasks = false) st h = Op.leave (ctx ()) st ?reassign_to ~keep_tasks h in
  let notes_of l name = match List.find_opt (fun ((x : Task.t), _) -> Id.equal x.id (id name)) l with Some (_, n) -> n | None -> [] in
  (* Open tasks and no one named: refused, listing them. *)
  let st = build [ create ~owner:bob "a"; create "b" ] in
  (match leave st bob with
  | Error (`Holds_tasks [ x ]) -> Alcotest.(check string) "its task" (Id.to_string (id "a")) (Id.to_string x)
  | _ -> Alcotest.fail "expected Holds_tasks");
  (* Kept (disabled before anyone was named): its own still, said so. *)
  (match leave ~keep_tasks:true st bob with
  | Ok (st', changed) ->
      Alcotest.(check string) "kept" "bob" (Handle.to_string (State.get st' (id "a")).owner);
      Alcotest.(check bool) "said" true (List.exists (fun n -> n = "its owner can no longer work on it: assign it to someone") (notes_of changed "a"))
  | Error _ -> Alcotest.fail "keep_tasks refused");
  (* Reassigned: a task in review is withdrawn, as by assign. *)
  let st = build [ create ~owner:bob "r"; reviewers "r" [ ilias ] ] in
  let st = apply ~actor:bob st (complete "r") in
  check_status st "r" In_review;
  (match leave ~reassign_to:agent st bob with
  | Ok (st', changed) ->
      Alcotest.(check string) "its new owner" "agent-1" (Handle.to_string (State.get st' (id "r")).owner);
      check_status st' "r" In_progress;
      Alcotest.(check bool) "said" true (List.mem "the task is now in_progress" (notes_of changed "r"))
  | Error _ -> Alcotest.fail "reassignment refused");
  (* A reviewer leaving a task the others approved: done. *)
  let st = build [ create ~owner:agent "v"; reviewers "v" [ ilias; bob ] ] in
  let st = apply ~actor:agent st (complete "v") in
  let st = apply ~actor:ilias st (Op.Review { task = id "v"; approve = true; round = None }) in
  (match leave st bob with
  | Ok (st', _) -> check_status st' "v" Done
  | Error _ -> Alcotest.fail "a reviewer's leaving refused");
  (* jarb2423: the same, with a question open on the task (asked by
     ilias of agent-1): the task ends, so the question is closed, as after
     any operation, and said. *)
  let st = build [ create ~owner:agent "w"; reviewers "w" [ ilias; bob ] ] in
  let st = apply ~actor:agent st (complete "w") in
  let st = apply ~actor:ilias st (Op.Review { task = id "w"; approve = true; round = None }) in
  let w = State.get st (id "w") in
  let st = State.add st { w with waiting = Some { Task.on = Handle.Set.singleton agent; by = ilias; since = now; entry = test_key 1; turn = Task.On; choices = [] } } in
  (match leave st bob with
  | Ok (st', changed) ->
      check_status st' "w" Done;
      Alcotest.(check bool) "its question closed" true ((State.get st' (id "w")).waiting = None);
      Alcotest.(check bool) "said" true (List.mem "its question closed: the task ended" (notes_of changed "w"))
  | Error _ -> Alcotest.fail "leaving refused");
  (* A leave that no post-rule touches: as before (the export half of the
     rules never applies to a leave today: it only settles tasks into
     done, never out of it). *)
  let st = build [ create "x"; create "y" ] in
  let y = State.get st (id "y") in
  let st = State.add st { y with watchers = Handle.Set.singleton bob } in
  (match leave st bob with
  | Ok (st', changed) ->
      Alcotest.(check (list string)) "only its own change" [ "no longer a watcher" ] (notes_of changed "y");
      Alcotest.(check int) "one task changed" 1 (List.length changed);
      Alcotest.(check bool) "x untouched" true (Task.equal (State.get st (id "x")) (State.get st' (id "x")))
  | Error _ -> Alcotest.fail "leaving refused");
  (* A question waiting only on the leaver: back to its asker. *)
  let st = build [ create "q" ] in
  let q = State.get st (id "q") in
  let st = State.add st { q with waiting = Some { Task.on = Handle.Set.singleton bob; by = ilias; since = now; entry = test_key 0; turn = Task.On; choices = [] } } in
  match leave st bob with
  | Ok (st', _) ->
      Alcotest.(check bool) "its asker's turn" true
        (match (State.get st' (id "q")).waiting with Some w -> w.turn = Task.By | None -> false)
  | Error _ -> Alcotest.fail "leaving refused"

let test_claim () =
  let claim ?(steal = false) name = Op.Claim { task = id name; steal } in
  let owner st name = Handle.to_string (State.get st (id name)).owner in
  let st = build [ create "a"; create ~owner:bob "b"; create "p"; create ~parent:"p" "c" ] in
  (* Own todo task: started. *)
  let st = apply st (claim "a") in
  check_status st "a" In_progress;
  (* Already in progress for the actor: no-op. *)
  (match Op.apply (ctx ()) st (claim "a") with
  | Ok (_, c) -> Alcotest.(check bool) "own in progress is a no-op" true (Op.is_noop c)
  | Error e -> Alcotest.failf "unexpected error: %a" Op.pp_error e);
  (* Someone else's todo task: taken and started in one operation, no steal. *)
  let st = apply ~actor:agent st (claim "b") in
  check_status st "b" In_progress;
  Alcotest.(check string) "b owner" "agent-1" (owner st "b");
  (* Someone else's task in progress: steal required. *)
  (match expect_error ~actor:bob st (claim "b") with
  | Op.Steal_required { owner; _ } -> Alcotest.(check string) "holder" "agent-1" (Handle.to_string owner)
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  let st = apply ~actor:bob st (claim ~steal:true "b") in
  check_status st "b" In_progress;
  Alcotest.(check string) "b stolen" "bob" (owner st "b");
  (* Internal and terminal tasks cannot be claimed. *)
  (match expect_error st (claim "p") with
  | Op.Precondition _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  let st = apply st (Op.Complete { task = id "c"; force = false; reason = None }) in
  (match expect_error st (claim ~steal:true "c") with
  | Op.Precondition _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  (match expect_error st (claim "zzz") with
  | Op.Not_found _ -> ()
  | e -> Alcotest.failf "wrong error: %a" Op.pp_error e);
  (* Readiness is not required, as for start. *)
  let st = apply st (create ~deps:[ "a" ] "d") in
  let st = apply ~actor:bob st (claim "d") in
  check_status st "d" In_progress;
  assert_valid st;
  (* The actor must be a member. *)
  let st = apply st (create "e") in
  match Op.apply { (ctx ~actor:agent ()) with is_member = Handle.equal ilias } st (claim "e") with
  | Error (Op.Not_member _) -> ()
  | _ -> Alcotest.fail "expected Not_member"

let test_cancel_subtree () =
  let st =
    build
      [ create "p"; create ~parent:"p" "a"; create ~parent:"p" "q"; create ~parent:"q" "b";
        create ~parent:"q" "c" ]
  in
  let st = apply st (Op.Complete { task = id "a"; force = false; reason = None }) in
  let st = apply st (Op.Complete { task = id "b"; force = false; reason = None }) in
  let st = apply st (Op.Cancel { task = id "p"; reason = "plan changed" }) in
  check_status st "p" Cancelled;
  check_status st "a" Done;
  check_status st "b" Done;
  check_status st "c" Cancelled;
  check_status st "q" Cancelled;
  Alcotest.(check (option string)) "cancelled_via" (Some "p0000000")
    (Option.map Id.to_string (Task.cancelled_via (State.get st (id "c"))));
  check_eff st "p" Cancelled;
  (* Terminal: no reopen below, no new children. *)
  ignore (expect_error st (Op.Reopen { task = id "a"; reason = "x" }));
  ignore (expect_error st (create ~parent:"q" "d"));
  ignore (expect_error st (Op.Cancel { task = id "p"; reason = "again" }));
  assert_valid st

let test_move_and_delete () =
  let st = build [ create "p"; create ~parent:"p" "a"; create "q" ] in
  let st = apply st (Op.Move { task = id "a"; parent = Some (id "q") }) in
  check_status st "p" Todo;
  check_status st "q" Open;
  (* Moving a task under its own descendant is a parent cycle. *)
  let st = apply st (create ~parent:"a" "b") in
  let e = expect_error st (Op.Move { task = id "q"; parent = Some (id "b") }) in
  Alcotest.(check bool) "parent cycle" true (is_rejected_with "parent_cycle" e);
  (* Delete. *)
  let st = apply st (create "d" ~deps:[ "b" ]) in
  ignore (expect_error st (Op.Delete (id "b")));
  ignore (expect_error st (Op.Delete (id "q")));
  let st = apply st (Op.Delete (id "d")) in
  let st = apply st (Op.Delete (id "b")) in
  check_status st "a" Todo;
  Alcotest.(check bool) "deleted" false (State.mem st (id "d"))

let test_noop () =
  let st = build [ create "a" ] in
  match Op.apply (ctx ()) st (Op.Assign { task = id "a"; owner = ilias; steal = false }) with
  | Ok (_, c) -> Alcotest.(check bool) "noop" true (Op.is_noop c)
  | Error e -> Alcotest.failf "%a" Op.pp_error e

(* A time in seconds, UTC, to the second (xmtg3j0s: the one conversion). *)
let test_of_unix_seconds () =
  let s f = Timestamp.to_string (Timestamp.of_unix_seconds f) in
  Alcotest.(check string) "the epoch" "1970-01-01T00:00:00Z" (s 0.);
  Alcotest.(check string) "a fraction, dropped" "2026-11-26T00:30:45Z" (s 1795653045.9);
  Alcotest.(check string) "a leap year's 29 February" "2028-02-29T23:59:59Z" (s 1835481599.);
  (* And back, to the second. *)
  List.iter
    (fun f -> Alcotest.(check (float 0.)) (Printf.sprintf "back from %.0f" f) f (Timestamp.to_unix_seconds (Timestamp.of_unix_seconds f)))
    [ 0.; 1795653045.; 1835481599. ]

(* Token buckets (Rate): full at first; a charge all or none; refilled at
   its rate; more than it ever holds refused for good. *)
let test_rate () =
  let a = Rate.bucket ~now:0. ~capacity:2 ~seconds:10. and b = Rate.bucket ~now:0. ~capacity:5 ~seconds:10. in
  let ask ?(na = 1) ?(nb = 1) () =
    [ { Rate.from = a; n = na; what = "a"; limit = 2; per = "10 s" }; { Rate.from = b; n = nb; what = "b"; limit = 5; per = "10 s" } ]
  in
  let ok name r = Alcotest.(check bool) name true (Result.is_ok r) in
  ok "first" (Rate.charge ~now:0. (ask ()));
  ok "second" (Rate.charge ~now:0. (ask ()));
  (match Rate.charge ~now:0. (ask ()) with
  | Error (Rate.Wait { what = "a"; seconds; _ }) -> Alcotest.(check (float 0.01)) "a's wait: 5 s for one" 5. seconds
  | _ -> Alcotest.fail "a, empty: not a wait");
  (* All or none: b was not taken by the refused charge (3 left, then 3
     more refused by a, b intact). *)
  ok "b alone, its 3 left" (Rate.charge ~now:0. (ask ~na:0 ~nb:3 ()));
  ok "refilled after 5 s" (Rate.charge ~now:5. (ask ~nb:0 ()));
  (match Rate.charge ~now:100. (ask ~na:3 ~nb:0 ()) with
  | Error (Rate.Over { what = "a"; _ }) -> ()
  | _ -> Alcotest.fail "more than its capacity: not over")

(* An agent's rights (qcx8sb59, rule set 2): it changes only the tasks of
   a subtree it owns (a person's task inside one included), with two
   exceptions: watching itself anywhere, and claiming another's task
   nobody has started (todo and ready). A person is unchanged. *)
let test_rights () =
  let as_agent = { (ctx ~actor:agent ()) with kind = Agent { via_host = false } } in
  let run_as c st op = Op.apply c st op in
  let allowed name st op =
    match run_as as_agent st op with
    | Ok (st', _) -> st'
    | Error e -> Alcotest.failf "%s: refused: %a" name Op.pp_error e
  in
  let refused name st op =
    match run_as as_agent st op with
    | Error (Op.Not_yours _) -> ()
    | Error e -> Alcotest.failf "%s: refused, but not as not yours: %a" name Op.pp_error e
    | Ok _ -> Alcotest.failf "%s: allowed" name
  in
  (* ilias's p, with c; the agent's m, with k, which ilias owns; ilias's t
     (todo, ready), b (blocked on x), x; d, ilias's, done. *)
  let st =
    build
      [
        create "p";
        create ~parent:"p" "c";
        create ~owner:agent "m";
        create ~parent:"m" "k";
        create "t";
        create "x";
        create ~deps:[ "x" ] "b";
        create "d";
      ]
  in
  let st = apply st (Op.Complete { task = id "d"; force = false; reason = None }) in
  let edit ?(patch = { Op.empty_patch with title = Some "Renamed" }) name = Op.Edit { task = id name; patch } in
  (* Creating: under its own, or at the root; not under another's. *)
  refused "create under ilias's" st (create ~parent:"c" "n1");
  ignore (allowed "create under its own" st (create ~parent:"m" "n2"));
  ignore (allowed "create at the root" st (create "n3"));
  (* Editing: not another's; a person's task inside its own subtree, yes. *)
  refused "edit ilias's" st (edit "c");
  ignore (allowed "edit ilias's k, inside its own m" st (edit "k"));
  (* Watching itself, on any task; anyone else's watching is an edit. *)
  let watch who = { Op.empty_patch with watchers = Some (Handle.Set.of_list who) } in
  let st' = allowed "watch itself on ilias's" st (edit ~patch:(watch [ agent ]) "c") in
  ignore (allowed "and stop" st' (edit ~patch:(watch []) "c"));
  refused "add another as a watcher" st (edit ~patch:(watch [ agent; bob ]) "c");
  refused "watch itself and set a label" st
    (edit ~patch:{ (watch [ agent ]) with labels = Some (Task.String_set.singleton "mine") } "c");
  (* Moving: its own, to its own or the root; never into another's. *)
  refused "move ilias's" st (Op.Move { task = id "c"; parent = None });
  refused "move its own under ilias's" st (Op.Move { task = id "k"; parent = Some (id "p") });
  ignore (allowed "move its own to the root" st (Op.Move { task = id "k"; parent = None }));
  (* Prerequisites: from its own task, to any. *)
  refused "a prerequisite on ilias's" st (Op.Dep_add { dependent = id "c"; prereq = id "t" });
  ignore (allowed "a prerequisite from its own, on ilias's" st (Op.Dep_add { dependent = id "k"; prereq = id "c" }));
  (* Assigning, reopening, cancelling, deleting: not another's. *)
  refused "assign ilias's" st (Op.Assign { task = id "c"; owner = agent; steal = false });
  refused "reopen ilias's" st (Op.Reopen { task = id "d"; reason = "again" });
  refused "cancel ilias's" st (Op.Cancel { task = id "c"; reason = "no" });
  refused "delete ilias's" st (Op.Delete (id "c"));
  ignore (allowed "cancel ilias's k, inside its own" st (Op.Cancel { task = id "k"; reason = "no" }));
  (* Claiming: another's task nobody has started, ready, yes; then it has
     an owner's rights. Blocked: no. Started by another: steal_required
     without --steal, as for anyone; with it, not yours. *)
  let st' = allowed "claim ilias's t, todo and ready" st (Op.Claim { task = id "t"; steal = false }) in
  ignore (allowed "then edit it, its own" st' (edit "t"));
  refused "claim ilias's b, blocked" st (Op.Claim { task = id "b"; steal = false });
  let started = apply st (Op.Claim { task = id "x"; steal = false }) in
  (match run_as as_agent started (Op.Claim { task = id "x"; steal = false }) with
  | Error (Op.Steal_required _) -> ()
  | _ -> Alcotest.fail "claim of a started task: not steal_required");
  refused "steal ilias's started x" started (Op.Claim { task = id "x"; steal = true });
  (* A missing task: not found, not "not yours". *)
  (match run_as as_agent st (edit "zz") with Error (Op.Not_found _) -> () | _ -> Alcotest.fail "a missing task: not not-found");
  (* A person: as before, on the agent's tasks too. *)
  ignore (apply st (edit "m"));
  ignore (apply st (Op.Cancel { task = id "k"; reason = "no" }))

(* No exit from done keeps the host's export state (22he4gt9): a reopen,
   below too, a new child, a move in; the sandbox's own state stays; an
   owner change drops all; staying done keeps it. W5 reports one left. *)
let test_export_state () =
  let host =
    [
      ("host.export", "0123456789abcdef0123456789abcdef01234567");
      ("host.export_round", "1");
      ("host.export_pending", "since=2026-11-27T10:00:00Z stage=sandbox");
      ("host.pr", "https://github.com/o/r/pull/1");
      ("host.pr_outcome", "merged");
      ("host.sandbox", "running");
      ("host.acp.session", "s1");
      ("host.earlier_work", "0123456789ab");
      ("host.workspace", "r0000000");
    ]
  in
  let set name st = apply st (Op.Edit { task = id name; patch = { Op.empty_patch with set_fields = host } }) in
  let finish name st = apply st (Op.Complete { task = id name; force = false; reason = None }) in
  (* r, internal, with leaves a and b: all done, all exported. *)
  let st = build [ create "r"; create ~parent:"r" "a"; create ~parent:"r" "b"; create "x" ] in
  let st = set "r" (set "a" (set "b" (finish "a" (finish "b" st)))) in
  check_eff st "r" Eff.Done;
  let fields st name = (State.get st (id name)).fields in
  let export_state st name = List.filter (fun k -> Task.String_map.mem k (fields st name)) Task.Host.export_state in
  let kept st name = List.filter (fun k -> Task.String_map.mem k (fields st name)) [ "host.sandbox"; "host.acp.session" ] in
  let all = Task.Host.export_state and sandbox = [ "host.sandbox"; "host.acp.session" ] in
  let l = Alcotest.(list string) in
  (* Staying done: kept. *)
  let st' = apply st (Op.Edit { task = id "a"; patch = { Op.empty_patch with title = Some "Renamed" } }) in
  Alcotest.check l "done, edited: kept" all (export_state st' "a");
  (* A reopen: the task's and its parent's export state dropped, their
     sandbox state kept; the sibling still done keeps its own. *)
  let st' = apply st (Op.Reopen { task = id "a"; reason = "again" }) in
  Alcotest.check l "reopened: dropped" [] (export_state st' "a");
  Alcotest.check l "reopened: its sandbox's kept" sandbox (kept st' "a");
  (* Since 80f2dfbq's B6 the export state is host.pr alone, the merge
     gate; the keys of before, inert, are left as they are. *)
  Alcotest.check l "export state: host.pr" [ "host.pr" ] Task.Host.export_state;
  List.iter
    (fun k -> Alcotest.(check bool) ("reopened: " ^ k ^ " of before, inert, left") true (Task.String_map.mem k (fields st' "a")))
    [ "host.export"; "host.export_round"; "host.export_pending"; "host.pr_outcome"; "host.earlier_work" ];
  (* The pin (twfe5hap, row 7, Ilias's Q1): the sandbox's own state, kept
     when the task leaves done... *)
  Alcotest.(check bool) "reopened: its pin kept" true (Task.String_map.mem "host.workspace" (fields st' "a"));
  Alcotest.check l "its parent, no longer done: dropped" [] (export_state st' "r");
  Alcotest.check l "its parent's sandbox's kept" sandbox (kept st' "r");
  Alcotest.check l "the sibling, still done: kept" all (export_state st' "b");
  (* A new child under the done parent. *)
  let st' = apply st (create ~parent:"r" "c") in
  Alcotest.check l "a new child: the parent's dropped" [] (export_state st' "r");
  Alcotest.check l "its done children's kept" all (export_state st' "a");
  (* A move in. *)
  let st' = apply st (Op.Move { task = id "x"; parent = Some (id "r") }) in
  Alcotest.check l "a move in: the parent's dropped" [] (export_state st' "r");
  (* An owner change (of a task not done: a done one is not assigned): all
     of them, its sandbox's state too. *)
  let reopened = apply st (Op.Reopen { task = id "a"; reason = "again" }) in
  let st' = apply reopened (Op.Assign { task = id "a"; owner = bob; steal = false }) in
  Alcotest.check l "another owner: all dropped" [] (export_state st' "a" @ kept st' "a");
  (* ... and dropped by an owner change. *)
  Alcotest.(check bool) "another owner: its pin dropped" false (Task.String_map.mem "host.workspace" (fields st' "a"));
  (* W5: host.pr, the merge gate, left on a task not done (a store from
     before, or a road not foreseen); not in review, nor done. Since
     80f2dfbq's B6c, host.pr alone: the other export keys are inert. *)
  let t = State.get st (id "a") in
  let w5 t = List.exists (function Validate.Stale_pr _ -> true | _ -> false) (Validate.warnings (State.of_tasks [ t ])) in
  let only keys (t : Task.t) = { t with fields = Task.String_map.filter (fun k _ -> List.mem k keys) t.fields } in
  Alcotest.(check bool) "W5: not done, exported" true (w5 { t with state = Todo; parent = None });
  Alcotest.(check bool) "W5: not done, host.pr alone" true (w5 (only [ "host.pr" ] { t with state = Todo; parent = None }));
  Alcotest.(check bool) "no W5: not done, host.export alone" false
    (w5 (only [ "host.export" ] { t with state = Todo; parent = None }));
  Alcotest.(check bool) "no W5: done" false (w5 { t with parent = None });
  Alcotest.(check bool) "no W5: a review round's" false
    (w5 { t with state = In_progress; parent = None; reviewers = Handle.Set.singleton bob; round = 1 });
  (* What host.pr is for: in review, approved, its merge awaited. *)
  let awaiting =
    only [ "host.pr" ]
      {
        t with
        state = In_review { reason = Plain };
        parent = None;
        reviewers = Handle.Set.singleton bob;
        round = 1;
        verdicts = [ { Task.reviewer = bob; approve = true; at = t.created_at } ];
      }
  in
  Alcotest.(check bool) "approved, awaiting its merge" true (Task.approved awaiting && Task.awaits_merge awaiting);
  Alcotest.(check bool) "no W5: approved, awaiting its merge" false (w5 awaiting)

(* I11 and the host's value (g028244k, model 1.2): its told keys' stored
   form, the visitor's keys, and what it names against the task. *)
(* O14, the host's typed writes (g028244k's model 1.7, 2.2). *)
let test_op_host () =
  let agent2 = h "agent-2" in
  let hd c = Result.get_ok (Hosted.head_of_string (String.make 40 c)) in
  let r n = Result.get_ok (Hosted.round_of_int n) in
  let line s = Result.get_ok (Hosted.line_of_string s) in
  let host ?(via_host = true) actor = { (ctx ~actor ()) with kind = Agent { via_host } } in
  (* The agent's root r with its child c (agent-2's); s, ilias's, reviewed
     by agent-2 in round 1. *)
  let st = build [ create ~owner:agent "r"; create ~owner:agent2 ~parent:"r" "c"; create "s" ] in
  let st = State.add st { (State.get st (id "s")) with reviewers = Handle.Set.singleton agent2; round = 1 } in
  let run c st task updates = Op.apply c st (Op.Host { task = id task; updates }) in
  let ok c st task updates =
    match run c st task updates with Ok (st, _) -> st | Error e -> Alcotest.failf "refused: %a" Op.pp_error e
  in
  let hosted st task = (State.get st (id task)).hosted in
  let err name expect c st task updates =
    match run c st task updates with
    | Ok _ -> Alcotest.failf "%s: allowed" name
    | Error e -> if not (expect e) then Alcotest.failf "%s: refused otherwise: %a" name Op.pp_error e
  in
  let right = function Op.Hosted_right _ -> true | _ -> false in
  let stale = function Op.Hosted_stale _ -> true | _ -> false in
  let pre = function Op.Precondition _ -> true | _ -> false in
  let at c = Hosted.At_forge { head = hd c; round = None } in
  (* The owner's host writes; a compare-and-set read again. *)
  let st1 = ok (host agent) st "r" [ Set_work { expected = Unknown; next = at 'a' } ] in
  Alcotest.(check bool) "written" true ((hosted st1 "r").work = at 'a');
  err "stale" stale (host agent) st1 "r" [ Set_work { expected = Unknown; next = at 'b' } ];
  (* Into Unknown (2a): only on a task without export work, open or
     cancelled, whose branch left its value's head; done or in review it
     is a comparison's export instead. *)
  let st9 = build [ create ~owner:agent "e"; create ~owner:agent "d"; create ~owner:agent "f" ] in
  let st9 = apply ~actor:agent st9 (Op.Complete { task = id "d"; force = true; reason = None }) in
  let st9 = apply ~actor:agent st9 (Op.Cancel { task = id "f"; reason = "no" }) in
  let st9 = List.fold_left (fun st t -> ok (host agent) st t [ Set_work { expected = Unknown; next = at 'a' } ]) st9 [ "e"; "d"; "f" ] in
  let st9' = ok (host agent) st9 "e" [ Set_work { expected = at 'a'; next = Unknown } ] in
  Alcotest.(check bool) "open: into unknown" true ((hosted st9' "e").work = Unknown);
  ignore (ok (host agent) st9 "f" [ Set_work { expected = at 'a'; next = Unknown } ]);
  err "done: not into unknown" pre (host agent) st9 "d" [ Set_work { expected = at 'a'; next = Unknown } ];
  (* Only a host's marked client; never a person, nor another's host. *)
  err "a person" right (ctx ~actor:ilias ()) st "r" [ Add_told (Pushed (hd 'a')) ];
  err "the agent's tools" (function Op.Host_fields_by_host _ -> true | _ -> false) (host ~via_host:false agent) st "r"
    [ Add_told (Pushed (hd 'a')) ];
  err "another's host" right (host agent2) st "r" [ Set_session (Some (line "x")) ];
  (* A reviewer's host: the visitor's keys only. *)
  let st2 = ok (host agent2) st "s" [ Add_told (Push_awaited (r 1)) ] in
  Alcotest.(check bool) "visitor's key" true (Hosted.Told.mem (Push_awaited (r 1)) (hosted st2 "s").told);
  err "a visitor, another key" right (host agent2) st "s" [ Add_told (Pushed (hd 'a')) ];
  err "a visitor, the work" right (host agent2) st "s" [ Set_work { expected = Unknown; next = at 'a' } ];
  (* The sandbox's mark: on the root, by a host owning a task under it. *)
  let st3 = ok (host agent2) st "r" [ Turn { expected = None } ] in
  err "a turn read stale" stale (host agent2) st3 "r" [ Turn { expected = None } ];
  let st3 = ok (host agent2) st3 "r" [ Turn { expected = Some 1 } ] in
  err "compared a stale turn" stale (host agent2) st3 "r" [ Compared { turn = 1 } ];
  err "compared with no occupants: refused" pre (host agent2) st3 "r" [ Compared { turn = 2 } ];
  let st3 = ok (host agent2) st3 "r" [ Occupants { turn = 2; occupants = Id.Set.empty }; Compared { turn = 2 } ] in
  Alcotest.(check bool) "clean" false (Hosted.dirty (Option.get (hosted st3 "r").slot));
  (* The collection (model 2.3): begun on a clean mark at its turn, by
     any slot host, again to finish it; no turn and no comparison while
     it stands; ended by the destroy (no mark) or given up (clean). *)
  err "collecting at another turn" stale (host agent2) st3 "r" [ Collecting { turn = 1 } ];
  err "collecting by a stranger" right (host agent2) st "s" [ Collecting { turn = 0 } ];
  (* A reset (the review of 9b19ad7, R1): any slot host's, as the rest of
     the mark, the root's owner's or not; never a stranger's. *)
  let str = ok (host agent2) st3 "r" [ Resetting { turn = 2 } ] in
  Alcotest.(check bool) "resetting by a slot host not the root's owner" true (Hosted.resetting (Option.get (hosted str "r").slot));
  ignore (ok (host agent2) str "r" [ Not_collected { turn = 2 } ]);
  err "resetting by a stranger" right (host agent2) st "s" [ Resetting { turn = 0 } ];
  (* n: the agent's open child of its open root, where no climb stops. *)
  let stn = build [ create ~owner:agent "r"; create ~owner:agent ~parent:"r" "n" ] in
  err "collecting a non-root" pre (host agent) stn "n" [ Collecting { turn = 0 } ];
  err "collected, not collecting" stale (host agent2) st3 "r" [ Collected { turn = 2 } ];
  let st4 = ok (host agent2) st3 "r" [ Collecting { turn = 2 } ] in
  let st4 = ok (host agent) st4 "r" [ Collecting { turn = 2 } ] in
  Alcotest.(check bool) "collecting" true (Hosted.collecting (Option.get (hosted st4 "r").slot));
  err "a turn while collecting" stale (host agent) st4 "r" [ Turn { expected = Some 2 } ];
  err "compared while collecting" stale (host agent2) st4 "r" [ Compared { turn = 2 } ];
  err "collected at another turn" stale (host agent2) st4 "r" [ Collected { turn = 1 } ];
  let st5 = ok (host agent2) st4 "r" [ Not_collected { turn = 2 } ] in
  let s5 = Option.get (hosted st5 "r").slot in
  Alcotest.(check (pair bool bool)) "not collected: clean again" (false, false) (Hosted.collecting s5, Hosted.dirty s5);
  ignore (ok (host agent) st5 "r" [ Turn { expected = Some 2 } ]);
  let st6 = ok (host agent) st4 "r" [ Collected { turn = 2 } ] in
  Alcotest.(check bool) "collected: the mark kept, clean, its turn moved on" true
    (match (hosted st6 "r").slot with Some s -> s.turn = 3 && (not (Hosted.dirty s)) && not (Hosted.collecting s) | None -> false);
  err "collected twice" stale (host agent) st6 "r" [ Collected { turn = 2 } ];
  (* T1, R1: every write read before the collection is stale after it,
     straight after as after a new turn. *)
  err "a late Occupants straight after" stale (host agent2) st6 "r" [ Occupants { turn = 2; occupants = Id.Set.empty } ];
  err "a late Compared straight after" stale (host agent2) st6 "r" [ Compared { turn = 2 } ];
  err "a turn as on no mark" stale (host agent2) st6 "r" [ Turn { expected = None } ];
  err "a turn read before" stale (host agent2) st6 "r" [ Turn { expected = Some 2 } ];
  let st6 = ok (host agent2) st6 "r" [ Turn { expected = Some 3 } ] in
  Alcotest.(check (option int)) "the turn goes on" (Some 4) (Option.map (fun (s : Hosted.slot) -> s.turn) (hosted st6 "r").slot);
  err "a late comparison at the old turn" stale (host agent2) st6 "r" [ Occupants { turn = 2; occupants = Id.Set.empty } ];
  err "collecting a dirty mark" stale (host agent2) st6 "r" [ Collecting { turn = 4 } ];
  err "a mark on a non-root" pre (host agent) stn "n" [ Turn { expected = None } ];
  (* A volume that exists, its task no slot root (moved, or its pin
     dropped): its occupants, then the rest of its mark, but no turn. *)
  let stn' = ok (host agent) stn "n" [ Occupants { turn = 0; occupants = Id.Set.empty }; Compared { turn = 0 } ] in
  err "  no turn there" pre (host agent) stn' "n" [ Turn { expected = Some 0 } ];
  (* Where today's rule stops a climb (R2 of 7586056's review), the same
     Climb as Workstreams': another's task under a root (c, agent-2's
     under the agent's r), an open task under a closed parent. *)
  let stc = ok (host agent2) st "c" [ Turn { expected = None } ] in
  (* c given to the agent: the climb now goes on to r, so c is no longer a
     root for a turn; its mark still takes the rest (compared, collected:
     a slot whose tree changed stays comparable and collectable). *)
  let stc = apply stc (Op.Assign { task = id "c"; owner = agent; steal = true }) in
  err "a turn on a marked non-root" pre (host agent) stc "c" [ Turn { expected = Some 1 } ];
  let stc = ok (host agent) stc "c" [ Occupants { turn = 1; occupants = Id.Set.empty }; Compared { turn = 1 }; Collecting { turn = 1 } ] in
  ignore (ok (host agent) stc "c" [ Collected { turn = 1 } ]);
  (* The climb itself, one definition (Climb) for core and Workstreams:
     an open start only through open parents, a closed one through any;
     never through another's. *)
  Alcotest.(check (list bool)) "the climb" [ true; false; true; true; false ]
    (List.map
       (fun (start_open, parent_open, same) ->
         Climb.continues ~owner:agent ~start_open ~parent_owner:(if same then agent else agent2) ~parent_open)
       [ (true, true, true); (true, false, true); (false, false, true); (false, true, true); (false, true, false) ]);
  err "a mark by a stranger" right (host agent2) st "s" [ Turn { expected = None } ];
  err "a pin to nothing" pre (host agent) st "r" [ Set_pin { expected = None; next = Some (id "zz") } ];
  (* The merge gate is host.pr, the host's record that a pull request
     exists (80f2dfbq, B6a; coalesce-e8 on eb607deb): an approval with it
     holds the task in review until its host merges it; without it, the
     approval completes the task, whatever the typed value says (the forge
     is host configuration the server can't see). Its owner changed after
     the pull request was recorded: host.pr dropped, so the next approval
     completes it. *)
  let approve st t = match Op.apply (ctx ~actor:ilias ()) st (Op.Review { task = id t; approve = true; round = None }) with Ok (st, _) -> st | Error e -> Alcotest.failf "approve: %a" Op.pp_error e in
  let submit actor st t = match Op.apply (ctx ~actor ()) st (Op.Complete { task = id t; force = false; reason = None }) with Ok (st, _) -> st | Error e -> Alcotest.failf "complete: %a" Op.pp_error e in
  let stm = build [ create ~owner:agent "m"; Op.Edit { task = id "m"; patch = { Op.empty_patch with reviewers = Some (Handle.Set.singleton ilias) } } ] in
  let stm = submit agent stm "m" in
  (* At the forge for its round, typed, no host.pr: completed by the approval. *)
  let stm_typed = ok (host agent) stm "m" [ Set_work { expected = Unknown; next = At_forge { head = hd 'a'; round = Some (r 1) } } ] in
  Alcotest.(check bool) "typed at the forge alone: the approval completes" true (Task.status (State.get (approve stm_typed "m") (id "m")) = Task.Done);
  (* With host.pr: held in review. *)
  let stm_pr = match Op.apply (ctx ~actor:agent ()) stm (Op.Edit { task = id "m"; patch = { Op.empty_patch with set_fields = [ (Task.Host.pr, "https://x/pull/9") ] } }) with Ok (st, _) -> st | Error e -> Alcotest.failf "pr: %a" Op.pp_error e in
  Alcotest.(check bool) "host.pr: the approval holds it in review" true (Task.status (State.get (approve stm_pr "m") (id "m")) = Task.In_review);
  (* Reassigned after: host.pr dropped; submitted again by its new owner,
     the next approval completes it. *)
  let moved = match Op.apply (ctx ()) stm_pr (Op.Assign { task = id "m"; owner = bob; steal = false }) with Ok (st, _) -> st | Error e -> Alcotest.failf "assign: %a" Op.pp_error e in
  Alcotest.(check bool) "  reassigned: host.pr dropped" false (Task.awaits_merge (State.get moved (id "m")));
  let moved = submit bob moved "m" in
  Alcotest.(check bool) "  the next approval completes it" true (Task.status (State.get (approve moved "m") (id "m")) = Task.Done);
  (* The pin, a compare-and-set (80f2dfbq, B5a; coalesce-e8's point 1 on
     1a5cb56f): from none, taken; a second writer from none, stale once
     it is set; from the pin as read, taken. *)
  let stp = build [ create ~owner:agent "pa"; create ~owner:agent "pb"; create ~owner:agent "pt" ] in
  let stp = ok (host agent) stp "pt" [ Set_pin { expected = None; next = Some (id "pa") } ] in
  Alcotest.(check bool) "pinned from none" true ((hosted stp "pt").pin = Some (id "pa"));
  err "a second writer from none: stale" stale (host agent) stp "pt" [ Set_pin { expected = None; next = Some (id "pb") } ];
  err "from another pin than it holds: stale" stale (host agent) stp "pt" [ Set_pin { expected = Some (id "pb"); next = None } ];
  let stp = ok (host agent) stp "pt" [ Set_pin { expected = Some (id "pa"); next = None } ] in
  Alcotest.(check bool) "from the pin as read: taken" true ((hosted stp "pt").pin = None);
  (* A slot's root moved under another task: its pinned members' hosts
     still write its mark (the sandbox's key is still its own). *)
  let st7 = build [ create ~owner:agent "p"; create ~owner:agent2 "m"; create "q" ] in
  let st7 = ok (host agent2) st7 "m" [ Set_pin { expected = None; next = Some (id "p") } ] in
  let st7 = apply st7 (Op.Move { task = id "p"; parent = Some (id "q") }) in
  let st7 = ok (host agent2) st7 "p" [ Turn { expected = None } ] in
  let st7 = ok (host agent2) st7 "p" [ Occupants { turn = 1; occupants = Id.Set.empty }; Compared { turn = 1 } ] in
  Alcotest.(check bool) "a moved slot root: clean" false (Hosted.dirty (Option.get (hosted st7 "p").slot));
  (* An occupant's host (model 1.7): no right on a root it is neither
     under nor pinned to, until an entitled host records its task as an
     occupant on the mark; then the mark's updates, nothing else. *)
  let st10 = build [ create ~owner:agent "g"; create ~owner:agent2 "h" ] in
  err "an occupant's host, before it is recorded" right (host agent2) st10 "g" [ Turn { expected = None } ];
  let st10 = ok (host agent) st10 "g" [ Occupants { turn = 0; occupants = Id.Set.singleton (id "h") } ] in
  let st10 = ok (host agent2) st10 "g" [ Turn { expected = Some 0 } ] in
  ignore (ok (host agent2) st10 "g" [ Occupants { turn = 1; occupants = Id.Set.singleton (id "h") }; Compared { turn = 1 } ]);
  err "  not the root's own fields" right (host agent2) st10 "g" [ Set_session (Some (line "x")) ];
  (* The slot's hosts' narrow right (N1): R the agent's, M agent-2's and N
     agent-3's, both occupants on R's mark. agent-3's host compares R and
     says M unsettled: allowed, once the occupants are on the mark (the
     say comes after Occupants); a stranger, never; no other key. *)
  let agent3 = h "agent-3" and agent4 = h "agent-4" in
  let st11 = build [ create ~owner:agent "r"; create ~owner:agent2 "m"; create ~owner:agent3 "n" ] in
  let said = Hosted.Told.Unsettled_member (Some (hd 'a')) in
  err "unsettled, before the occupants are recorded" right (host agent3) st11 "m" [ Add_told said ];
  let st11 = ok (host agent) st11 "r" [ Occupants { turn = 0; occupants = Id.Set.of_list [ id "m"; id "n" ] } ] in
  let st11 = ok (host agent3) st11 "m" [ Add_told said ] in
  Alcotest.(check bool) "said by another slot host" true (Hosted.Told.mem said (hosted st11 "m").told);
  err "  a stranger" right (host agent4) st11 "m" [ Remove_told said ];
  err "  no other key" right (host agent3) st11 "m" [ Add_told (Pushed (hd 'a')) ];
  let st11 = ok (host agent3) st11 "m" [ Remove_told said ] in
  Alcotest.(check bool) "taken back by it" false (Hosted.Told.mem said (hosted st11 "m").told);
  (* A member by today's rule through its parent's pin (seed 1123): m
     under a, a pinned to b; b's host may say m unsettled. *)
  let st12 = build [ create ~owner:agent "a"; create ~owner:agent ~parent:"a" "m"; create ~owner:agent2 "b" ] in
  let st12 = ok (host agent) st12 "a" [ Set_pin { expected = None; next = Some (id "b") } ] in
  let st12 = ok (host agent2) st12 "b" [ Occupants { turn = 0; occupants = Id.Set.empty } ] in
  ignore (ok (host agent2) st12 "m" [ Add_told said ]);
  (* The climb's root (Climb.root, Workstreams' and core's): the first pin
     met, as it is; else the topmost reached. *)
  let node ?parent ?pin ?(owner = agent) ?(open_ = true) () = { Climb.owner; open_; parent = Option.map id parent; pin = Option.map id pin } in
  let tree = [ ("a", node ~pin:"b" ()); ("m", node ~parent:"a" ()); ("x", node ~parent:"m" ()); ("y", node ~parent:"m" ~owner:agent2 ()) ] in
  let root i = Id.to_string (Climb.root ~find:(fun k -> List.assoc_opt (Id.to_string k) (List.map (fun (n, v) -> (Id.to_string (id n), v)) tree)) (id i)) in
  Alcotest.(check (list string)) "Climb.root" (List.map (fun i -> Id.to_string (id i)) [ "b"; "b"; "b"; "y" ]) (List.map root [ "a"; "m"; "x"; "y" ]);
  (* A condition's mark: taken back when it ends, said again if it comes
     back; the owner's host only. *)
  let held = Hosted.Told.Start_held (Result.get_ok (Hosted.kind_of_string "seed")) in
  let st8 = ok (host agent) st "r" [ Add_told held ] in
  err "another's host takes a mark back" right (host agent2) st8 "r" [ Remove_told held ];
  let st8 = ok (host agent) st8 "r" [ Remove_told held ] in
  Alcotest.(check bool) "taken back" false (Hosted.Told.mem held (hosted st8 "r").told);
  (* All or none. *)
  err "all or none" stale (host agent) st "r"
    [ Set_session (Some (line "x")); Set_work { expected = at 'e'; next = at 'a' } ];
  (* Changing the work prunes the marks of another head. *)
  let st4 = ok (host agent) st1 "r" [ Add_told (Pushed (hd 'a')); Add_told (Sandbox Refused) ] in
  let st4 = ok (host agent) st4 "r" [ Set_work { expected = at 'a'; next = at 'b' } ] in
  Alcotest.(check (list string)) "pruned" [ "sandbox:refused" ]
    (List.map Hosted.Told.key_to_string (Hosted.Told.elements (hosted st4 "r").told));
  (* An owner change: the work unknown, the rest dropped but pin and mark. *)
  let st5 =
    ok (host agent) st3 "r"
      [ Set_work { expected = Unknown; next = at 'a' }; Set_pin { expected = None; next = Some (id "r") }; Add_told (Pushed (hd 'a')) ]
  in
  let st5 = apply st5 (Op.Assign { task = id "r"; owner = bob; steal = true }) in
  let v = hosted st5 "r" in
  Alcotest.(check bool) "owner change: unknown" true (v.work = Unknown);
  Alcotest.(check bool) "owner change: told dropped" true (Hosted.Told.is_empty v.told);
  Alcotest.(check bool) "owner change: pin and mark kept" true (v.pin = Some (id "r") && v.slot <> None);
  (* Leaving done drops nothing of it. *)
  let st6 = build [ create ~owner:agent "d" ] in
  let st6 = ok (host agent) st6 "d" [ Set_work { expected = Unknown; next = at 'a' } ] in
  let st6 = apply ~actor:agent st6 (Op.Start (id "d")) in
  let st6 = apply ~actor:agent st6 (Op.Complete { task = id "d"; force = false; reason = None }) in
  let st6 = apply st6 (Op.Reopen { task = id "d"; reason = "again" }) in
  Alcotest.(check bool) "leaving done keeps it" true ((hosted st6 "d").work = at 'a')

(* The host's edges, every case against every case (model 2.2), from the
   type: [name]'s match has no wildcard, so a case added to [work] does
   not compile here until the table has it. *)
let test_hosted_edges () =
  let hd c = Result.get_ok (Hosted.head_of_string (String.make 40 c)) in
  let line s = Result.get_ok (Hosted.line_of_string s) in
  let name : Hosted.work -> string = function
    | Unknown -> "unknown"
    | Nothing_to_push _ -> "nothing_to_push"
    | Waiting _ -> "waiting"
    | At_forge _ -> "at_forge"
    | Refused { refusal = Ours _; _ } -> "ours"
    | Refused { refusal = Repositorys _; _ } -> "repository"
    | Refused { refusal = Given_up _; _ } -> "given_up"
    | Refused { refusal = Lost; _ } -> "lost"
  in
  let samples : Hosted.work list =
    List.concat_map
      (fun c ->
        [ Hosted.Unknown; Nothing_to_push { tip = None }; Nothing_to_push { tip = Some (hd c) };
          Waiting { head = hd c; round = None; since = now };
          Waiting { head = hd c; round = Some (Result.get_ok (Hosted.round_of_int 1)); since = now };
          At_forge { head = hd c; round = None }; Refused { head = Some (hd c); refusal = Ours (line "x") };
          Refused { head = None; refusal = Repositorys (line "y") }; Refused { head = None; refusal = Given_up bob } ])
      [ 'a'; 'b' ]
  in
  (* Model 2.2: a host's edges go into its own settled cases, from any
     case but a person's give-up. *)
  let host_targets = [ "nothing_to_push"; "waiting"; "at_forge"; "ours"; "repository" ] in
  (* And into unknown from any other case, on a task without export work
     (2a). *)
  let expected ~export_work from next =
    name from <> "given_up"
    && (List.mem (name next) host_targets || (name next = "unknown" && name from <> "unknown" && not export_work))
  in
  List.iter
    (fun from ->
      List.iter
        (fun next ->
          List.iter
            (fun export_work ->
              let v = Hosted.with_work from Hosted.empty in
              let got = Result.is_ok (Hosted.update ~round:1 ~export_work v (Set_work { expected = from; next })) in
              if got <> expected ~export_work from next then
                Alcotest.failf "%s -> %s (export work %b): %b" (name from) (name next) export_work got)
            [ true; false ])
        samples)
    samples

(* O15 and O16 (model 2.2, S6): a person's give-up and lift. Core refuses
   any agent, its own task's included; which person (the owner, an
   agent's sponsor, an admin) is the server's to check. *)
let test_give_up_lift () =
  let agent2 = h "agent-2" in
  let hd = Result.get_ok (Hosted.head_of_string (String.make 40 'a')) in
  let st = build [ create ~owner:agent "g" ] in
  let host = { (ctx ~actor:agent ()) with kind = Agent { via_host = true } } in
  let at = Hosted.At_forge { head = hd; round = None } in
  let st = fst (ok_or_fail (Op.apply host st (Op.Host { task = id "g"; updates = [ Set_work { expected = Unknown; next = at } ] }))) in
  let work st = (State.get st (id "g")).hosted.work in
  let give = Op.Give_up { task = id "g"; reason = "Not worth pushing." } in
  let not_yours name c st op =
    match Op.apply c st op with Error (Op.Not_yours _) -> () | _ -> Alcotest.failf "%s: not yours" name
  in
  not_yours "its own agent" { (ctx ~actor:agent ()) with kind = Agent { via_host = false } } st give;
  not_yours "its own agent's host" host st give;
  not_yours "another agent" { (ctx ~actor:agent2 ()) with kind = Agent { via_host = false } } st give;
  (match Op.apply (ctx ()) st (Op.Give_up { task = id "g"; reason = " " }) with
  | Error (Op.Precondition _) -> ()
  | _ -> Alcotest.fail "a blank reason: refused");
  let given = apply st give in
  Alcotest.(check bool) "given up, at its head" true
    (work given = Refused { head = Some hd; refusal = Given_up ilias });
  (* The host cannot leave it, nor write into it. *)
  (match Op.apply host given (Op.Host { task = id "g"; updates = [ Set_work { expected = work given; next = at } ] }) with
  | Error (Op.Precondition _) -> ()
  | _ -> Alcotest.fail "the host out of a give-up: refused");
  let again = apply given give in
  Alcotest.(check bool) "given up again: unchanged" true (work again = work given);
  not_yours "its own agent lifts" { (ctx ~actor:agent ()) with kind = Agent { via_host = false } } given (Op.Lift (id "g"));
  let lifted = apply given (Op.Lift (id "g")) in
  Alcotest.(check bool) "lifted by a person: unknown" true (work lifted = Unknown);
  (match Op.apply (ctx ()) lifted (Op.Lift (id "g")) with
  | Error (Op.Precondition _) -> ()
  | _ -> Alcotest.fail "nothing to lift: refused")

let test_hosted () =
  let hd c = Result.get_ok (Hosted.head_of_string (String.make 40 c)) in
  let r n = Result.get_ok (Hosted.round_of_int n) and kind s = Result.get_ok (Hosted.kind_of_string s) in
  let keys : Hosted.Told.key list =
    [ Pushed (hd 'a'); Push_waiting (hd 'b'); Pr_failed (hd 'c'); Branch_moved (hd 'd'); Branch_gone (hd 'd'); Earlier_work (hd 'e');
      Start_held (kind "seed"); Lost None; Lost (Some (hd 'f')); Unsettled_member None; Unsettled_member (Some (hd '1'));
      Sandbox Refused; Push_awaited (r 2); Visit_given_up (r 3); Work_lost (hd '2');
      (* B4's: what became of a pull request, the rewrite under a waiting
         head. *)
      Pr_outcome (hd '3', Merged); Pr_outcome (hd '3', Moved); Rewritten_under (hd '4');
      (* S2 (kx0m7ttm): a stray on a root, and the more one past the cap. *)
      Stray (id "abc12345"); Strays_more ]
  in
  List.iter
    (fun k ->
      let s = Hosted.Told.key_to_string k in
      match Hosted.Told.key_of_string s with
      | Ok k' -> Alcotest.(check bool) ("key " ^ s) true (Hosted.Told.compare_key k k' = 0)
      | Error e -> Alcotest.failf "key %s: %s" s e)
    keys;
  List.iter
    (fun s -> Alcotest.(check bool) ("refused: " ^ s) true (Result.is_error (Hosted.Told.key_of_string s)))
    [ "pushed"; "pushed:ABC"; "start_held:Seed"; "start_held:"; "push_awaited:0"; "push_awaited:02"; "lost:x"; "said";
      "pr_outcome"; "pr_outcome:" ^ String.make 40 'a'; "pr_outcome:" ^ String.make 40 'a' ^ ":"; "pr_outcome:xyz:merged"; "rewritten_under";
      (* S2: held_across gone (no store holds one); a stray names a task. *)
      "held_across"; "stray"; "stray:"; "stray:Not-An-Id!"; "strays_more:x";
      (* A pull request's outcome is one of four (coalesce-e8 on cf47207). *)
      "pr_outcome:" ^ String.make 40 'a' ^ ":reopened"; "pr_outcome:" ^ String.make 40 'a' ^ ":Merged";
      (* A sandbox's state said is one of four (coalesce-e8 on 632bdbb). *)
      "sandbox:egress"; "sandbox:running"; "sandbox:Refused"; "sandbox" ];
  Alcotest.(check (option string)) "pr_outcome's spelling" (Some ("pr_outcome:" ^ String.make 40 '3' ^ ":closed"))
    (Some (Hosted.Told.key_to_string (Pr_outcome (hd '3', Closed))));
  (* The told set stays bounded (B4; coalesce-e8's point 1 on 32b24088):
     over many pushes and rounds, the head-keyed marks of other heads
     pruned with the work, the round-keyed ones below the round, and the
     marks of other heads (an earlier work's, a lost one's, an unsettled
     tip's) one of a kind. *)
  let upd ~round t u = match Hosted.update ~round ~export_work:true t u with Ok t -> t | Error _ -> Alcotest.fail "an update refused" in
  let final =
    List.fold_left
      (fun t i ->
        let h = hd (Char.chr (Char.code 'a' + (i mod 6))) and h' = Result.get_ok (Hosted.head_of_string (Printf.sprintf "%040x" i)) in
        let round = i + 1 in
        let t = upd ~round t (Set_work { expected = t.Hosted.work; next = At_forge { head = h'; round = Some (r round) } }) in
        List.fold_left (fun t k -> upd ~round t (Add_told k)) t
          [ Pushed h'; Pr_outcome (h', Moved); Pr_outcome (h', Closed); Pr_failed h'; Branch_moved h'; Branch_gone h';
            Earlier_work h; Lost (Some h); Unsettled_member (Some h); Push_awaited (r round); Visit_given_up (r round); Sandbox Refused ])
      Hosted.empty (List.init 50 Fun.id)
  in
  Alcotest.(check bool) "bounded over 50 pushes and rounds" true (List.length (Hosted.Told.elements final.told) <= 12);
  (* Nor do others' pushes to the branch add up, the work staying where it
     is (coalesce-04 on eb36a38): the last one said is the one kept. *)
  let at = upd ~round:1 Hosted.empty (Set_work { expected = Unknown; next = At_forge { head = hd 'a'; round = None } }) in
  let theirs i = Result.get_ok (Hosted.head_of_string (Printf.sprintf "%040x" i)) in
  let moved = List.fold_left (fun t i -> upd ~round:1 t (Add_told (Branch_moved (theirs i)))) (upd ~round:1 at (Add_told (Pushed (hd 'a')))) (List.init 40 Fun.id) in
  Alcotest.(check bool) "40 pushes by others: the last one's mark" true
    (Hosted.Told.mem (Branch_moved (theirs 39)) moved.told && Hosted.Told.mem (Pushed (hd 'a')) moved.told && List.length (Hosted.Told.elements moved.told) = 2);
  (* A session that changes drops the earlier work's mark (B5b): the
     session running was told nothing; the same session written again
     (a resume) keeps it. *)
  let line s = Result.get_ok (Hosted.line_of_string s) in
  let ew = Hosted.Told.Earlier_work (hd 'e') in
  let s1 = upd ~round:1 (upd ~round:1 Hosted.empty (Set_session (Some (line "s1")))) (Add_told ew) in
  Alcotest.(check bool) "the same session again: kept" true (Hosted.Told.mem ew (upd ~round:1 s1 (Set_session (Some (line "s1")))).told);
  Alcotest.(check bool) "another session: dropped" false (Hosted.Told.mem ew (upd ~round:1 s1 (Set_session (Some (line "s2")))).told);
  Alcotest.(check bool) "no session: dropped" false (Hosted.Told.mem ew (upd ~round:1 s1 (Set_session None)).told);
  let s0 = upd ~round:1 Hosted.empty (Add_told ew) in
  Alcotest.(check bool) "a first session: dropped (told before it, to none)" false (Hosted.Told.mem ew (upd ~round:1 s0 (Set_session (Some (line "s1")))).told);
  (* A sandbox problem's key (B4c-2; coalesce-e8's conditions 1 and 2 on
     f3051c6d): its text, colons and all, round-trips; a blank, an
     overlong one, a newline or a control character refused; at most
     sixteen on a task, the seventeenth refused, one already there taken
     again. *)
  let pk s = Hosted.Told.Sandbox_problem (Result.get_ok (Hosted.Told.problem_of_string s)) in
  List.iter
    (fun s ->
      match Hosted.Told.key_of_string (Hosted.Told.key_to_string (pk s)) with
      | Ok k -> Alcotest.(check bool) ("problem " ^ s) true (Hosted.Told.compare_key k (pk s) = 0)
      | Error e -> Alcotest.failf "problem %s: %s" s e)
    [ "egress-refused:example.com:443"; "root-reassigned:" ^ String.make 8 'a'; "proxy-down" ];
  List.iter
    (fun (what, s) -> Alcotest.(check bool) ("problem refused: " ^ what) true (Result.is_error (Hosted.Told.key_of_string ("sandbox_problem:" ^ s))))
    [ ("blank", " "); ("none", ""); ("overlong", String.make (Hosted.Told.problem_max + 1) 'x'); ("a newline", "egress-refused:a\nb");
      ("a control character", "egress\x07") ];
  Alcotest.(check bool) "problem at the bound: taken" true (Result.is_ok (Hosted.Told.problem_of_string (String.make Hosted.Told.problem_max 'x')));
  let with_problems n = List.fold_left (fun t i -> upd ~round:1 t (Add_told (pk (Printf.sprintf "p%d" i)))) Hosted.empty (List.init n Fun.id) in
  let full = with_problems Hosted.Told.problems_max in
  Alcotest.(check bool) "sixteen problems taken" true (List.length (Hosted.Told.elements full.told) = Hosted.Told.problems_max);
  Alcotest.(check bool) "a seventeenth refused" true
    (match Hosted.update ~round:1 ~export_work:true full (Add_told (pk "one-more")) with Error (`Refused _) -> true | _ -> false);
  Alcotest.(check bool) "  one already there: taken again" true (Result.is_ok (Hosted.update ~round:1 ~export_work:true full (Add_told (pk "p3"))));
  Alcotest.(check bool) "  other marks still taken" true (Result.is_ok (Hosted.update ~round:1 ~export_work:true full (Add_told (Stray (id "abc12345")))));
  (* S2: at most sixteen strays told on a root, the same way; the more
     one past them still taken. *)
  let stray i = Hosted.Told.Stray (id (Printf.sprintf "s%07d" i)) in
  let strays = List.fold_left (fun t i -> upd ~round:1 t (Add_told (stray i))) Hosted.empty (List.init Hosted.Told.strays_max Fun.id) in
  Alcotest.(check bool) "sixteen strays taken" true (List.length (Hosted.Told.elements strays.told) = Hosted.Told.strays_max);
  Alcotest.(check bool) "  a seventeenth refused" true
    (match Hosted.update ~round:1 ~export_work:true strays (Add_told (stray 99)) with Error (`Refused _) -> true | _ -> false);
  Alcotest.(check bool) "  one already there: taken again" true (Result.is_ok (Hosted.update ~round:1 ~export_work:true strays (Add_told (stray 3))));
  Alcotest.(check bool) "  the more one taken" true (Result.is_ok (Hosted.update ~round:1 ~export_work:true strays (Add_told Strays_more)));
  (* A volume collected or reset takes its strays with it (coalesce-e8 on
     0c18105): Collected drops them, and keeps the other marks. *)
  let resetting =
    let t = upd ~round:1 Hosted.empty (Turn { expected = None }) in
    let t = List.fold_left (fun t k -> upd ~round:1 t (Add_told k)) t [ stray 1; Strays_more; Lost None ] in
    upd ~round:1 t (Resetting { turn = (Option.get t.slot).turn })
  in
  let after = upd ~round:1 resetting (Collected { turn = (Option.get resetting.slot).turn }) in
  Alcotest.(check (list string)) "collected: its strays dropped, the rest kept" [ "lost" ]
    (List.map Hosted.Told.key_to_string (Hosted.Told.elements after.told));
  (* A pull request's moved and conflict: once per round pushed at a head
     (B4b; coalesce-e8's point 1 on c5efb575). A resubmission recording
     another round at the same head takes them back; merged and closed
     stay. A push landing (waiting, then at the forge, the same round)
     keeps them all. *)
  let outcomes = [ Hosted.Told.Pr_outcome (hd 'a', Moved); Pr_outcome (hd 'a', Conflict); Pr_outcome (hd 'a', Merged); Pr_outcome (hd 'a', Closed) ] in
  let with_outcomes w = Hosted.with_told (Hosted.Told.of_list outcomes) (Hosted.with_work w Hosted.empty) in
  let kinds t = List.filter_map (function Hosted.Told.Pr_outcome (_, k) -> Some (Hosted.Told.pr_kind_to_string k) | _ -> None) (Hosted.Told.elements t.Hosted.told) in
  let at1 = with_outcomes (At_forge { head = hd 'a'; round = Some (r 1) }) in
  let t = upd ~round:2 at1 (Set_work { expected = at1.work; next = At_forge { head = hd 'a'; round = Some (r 2) } }) in
  Alcotest.(check (list string)) "another round: moved and conflict taken back" [ "closed"; "merged" ] (List.sort compare (kinds t));
  let w1 = with_outcomes (Waiting { head = hd 'a'; round = Some (r 1); since = now }) in
  let t = upd ~round:1 w1 (Set_work { expected = w1.work; next = At_forge { head = hd 'a'; round = Some (r 1) } }) in
  Alcotest.(check (list string)) "a push landing, the same round: all kept" [ "closed"; "conflict"; "merged"; "moved" ] (List.sort compare (kinds t));
  let t = upd ~round:1 at1 (Set_work { expected = at1.work; next = At_forge { head = hd 'b'; round = Some (r 1) } }) in
  Alcotest.(check (list string)) "another head: all pruned" [] (kinds t);
  (* L1's stored forms (L2): the lost refusal and its told key, both ways;
     a lost refusal with a text, or a giver, refused; the old forms read
     as before (the rows above). *)
  let lost = Hosted.with_told (Hosted.Told.of_list [ Work_lost (hd 'a') ]) (Hosted.with_work (Refused { head = Some (hd 'a'); refusal = Lost }) Hosted.empty) in
  let f = Hosted.to_flat lost in
  Alcotest.(check (option string)) "lost: its refusal's name" (Some "lost") f.f_refusal;
  Alcotest.(check bool) "lost: flat and back" true (match Hosted.of_flat f with Ok v -> Hosted.equal v lost | Error _ -> false);
  Alcotest.(check bool) "lost with a text: refused" true (Result.is_error (Hosted.of_flat { f with f_refusal_text = Some "x" }));
  Alcotest.(check bool) "lost with a giver: refused" true (Result.is_error (Hosted.of_flat { f with f_given_up_by = Some ilias }));
  Alcotest.(check bool) "work_lost needs a head" true (Result.is_error (Hosted.Told.key_of_string "work_lost"));
  (* L6: lost always names its head. *)
  Alcotest.(check bool) "lost without a head: refused" true (Result.is_error (Hosted.of_flat { f with f_head = None }));
  let waiting = Hosted.with_work (Waiting { head = hd 'a'; round = None; since = now }) Hosted.empty in
  Alcotest.(check bool) "the host's edge into lost without a head: refused" true
    (Result.is_error
       (Hosted.update ~round:0 ~export_work:true waiting
          (Set_work { expected = waiting.work; next = Refused { head = None; refusal = Lost } })));
  Alcotest.(check bool) "  with its head: taken" true
    (Result.is_ok
       (Hosted.update ~round:0 ~export_work:true waiting
          (Set_work { expected = waiting.work; next = Refused { head = Some (hd 'a'); refusal = Lost } })));
  Alcotest.(check (list bool)) "visitor keys" [ true; true; false ]
    (List.map Hosted.Told.visitor_key [ Push_awaited (r 1); Visit_given_up (r 1); Pushed (hd 'a') ]);
  (* The types' rules, however a value is made. *)
  Alcotest.(check bool) "round 0 refused" true (Result.is_error (Hosted.round_of_int 0));
  Alcotest.(check bool) "a kind with a colon refused" true (Result.is_error (Hosted.kind_of_string "two:words"));
  Alcotest.(check bool) "a blank line refused" true (Result.is_error (Hosted.line_of_string " "));
  Alcotest.(check bool) "two lines refused" true (Result.is_error (Hosted.line_of_string "a\nb"));
  let occ_at at = Some { Hosted.at; tasks = Id.Set.empty } in
  Alcotest.(check bool) "compared past turn refused" true
    (Result.is_error (Hosted.slot_of_ints ~turn:1 ~compared:(Some 2) ~occupants:(occ_at 2)));
  Alcotest.(check bool) "a clean mark without occupants refused" true (Result.is_error (Hosted.slot_of_ints ~turn:2 ~compared:(Some 2) ~occupants:None));
  Alcotest.(check bool) "a clean mark, occupants before its turn: refused" true
    (Result.is_error (Hosted.slot_of_ints ~turn:2 ~compared:(Some 2) ~occupants:(occ_at 1)));
  Alcotest.(check bool) "occupants past the turn refused" true (Result.is_error (Hosted.slot_of_ints ~turn:1 ~compared:None ~occupants:(occ_at 2)));
  Alcotest.(check bool) "a dirty mark, occupants since its comparison" true
    (Result.is_ok (Hosted.slot_of_ints ~turn:3 ~compared:(Some 1) ~occupants:(occ_at 2)));
  let clean = Result.get_ok (Hosted.slot_of_ints ~turn:2 ~compared:(Some 2) ~occupants:(occ_at 2)) in
  Alcotest.(check bool) "occupants at its turn: clean" false (Hosted.dirty clean);
  Alcotest.(check bool) "collecting a dirty mark: none" true
    (Hosted.slot_collecting (Result.get_ok (Hosted.slot_of_ints ~turn:3 ~compared:(Some 2) ~occupants:(occ_at 2))) = None);
  Alcotest.(check bool) "a short head refused" true (Result.is_error (Hosted.head_of_string "abc123"));
  (* I11, through Validate: rounds at most the task's; a slot's compared
     at most its turn. *)
  let codes ?(round = 1) hosted =
    let t = Task.make ~id:(id "a") ~title:"t" ~description:"d" ~owner:ilias ~created_at:now ~created_by:ilias ~round ~hosted () in
    List.map Validate.invariant (fst (Validate.check (State.of_tasks [ t ])))
  in
  let at n = Hosted.with_work (At_forge { head = hd 'a'; round = Some (r n) }) Hosted.empty in
  Alcotest.(check (list string)) "empty" [] (codes Hosted.empty);
  Alcotest.(check (list string)) "its round" [] (codes (at 1));
  Alcotest.(check (list string)) "a round past the task's" [ "I11" ] (codes (at 2));
  Alcotest.(check (list string)) "a verdict past it" [ "I11" ]
    (codes (Hosted.with_verdict (r 3) Hosted.Moved Hosted.empty));
  Alcotest.(check (list string)) "a told round past it" [ "I11" ]
    (codes (Hosted.with_told (Hosted.Told.of_list [ Push_awaited (r 2) ]) Hosted.empty));
  Alcotest.(check (list string)) "strays told (S2)" [] (codes (Hosted.with_told (Hosted.Told.of_list [ Stray (id "b"); Strays_more ]) Hosted.empty));
  (* A first comparison, on no mark (a slot never compared): from turn 0
     only. *)
  Alcotest.(check bool) "compared on no mark, no occupants: refused" true
    (match Hosted.update ~round:0 ~export_work:false Hosted.empty (Compared { turn = 0 }) with Error (`Refused _) -> true | _ -> false);
  Alcotest.(check bool) "compared 1 on no mark: stale" true
    (match Hosted.update ~round:0 ~export_work:false Hosted.empty (Compared { turn = 1 }) with Error (`Stale _) -> true | _ -> false);
  (* Collecting only on a clean mark, in the stored form too. *)
  let flat = Hosted.to_flat Hosted.empty in
  let collecting turn compared =
    Hosted.of_flat { flat with f_turn = turn; f_compared = compared; f_collecting = true; f_occupants = Option.map (fun _ -> []) turn; f_occupants_at = turn } in
  Alcotest.(check bool) "collecting on a dirty mark: refused" true (Result.is_error (collecting (Some 2) (Some 1)));
  Alcotest.(check bool) "collecting on no mark: refused" true (Result.is_error (collecting None None));
  (match collecting (Some 2) (Some 2) with
  | Ok v ->
      Alcotest.(check bool) "collecting on a clean mark" true (Hosted.collecting (Option.get v.slot));
      Alcotest.(check bool) "its flat form again" true ((Hosted.to_flat v).f_collecting)
  | Error e -> Alcotest.failf "collecting on a clean mark: %s" e);
  Alcotest.(check bool) "collecting on a mark never compared: refused" true (Result.is_error (collecting (Some 2) None));
  (* The occupants (model 1.2): recorded apart from the clean mark. *)
  let up v u = Hosted.update ~round:0 ~export_work:false v u in
  let stale = function Error (`Stale _) -> true | _ -> false in
  let get = function Ok v -> v | Error (`Stale e | `Refused e) -> Alcotest.failf "refused: %s" e in
  let occ = Id.Set.of_list [ id "a"; id "b" ] in
  let slot_of v = Option.get (v : Hosted.t).slot in
  let v = get (up Hosted.empty (Occupants { turn = 0; occupants = occ })) in
  Alcotest.(check bool) "occupants on no mark: still dirty" true (Hosted.dirty (slot_of v));
  Alcotest.(check bool) "  never compared" true ((slot_of v).compared = None);
  let tasks_of v = Option.map (fun (o : Hosted.occupants) -> o.tasks) (slot_of v).occupants in
  Alcotest.(check bool) "  recorded" true (Option.equal Id.Set.equal (tasks_of v) (Some occ));
  Alcotest.(check bool) "occupants 1 on no mark: stale" true (stale (up Hosted.empty (Occupants { turn = 1; occupants = occ })));
  Alcotest.(check bool) "collecting a mark never compared: stale" true (stale (up v (Collecting { turn = 0 })));
  let v = get (up v (Compared { turn = 0 })) in
  Alcotest.(check bool) "then compared: clean, occupants kept" true
    ((not (Hosted.dirty (slot_of v))) && Option.equal Id.Set.equal (tasks_of v) (Some occ));
  let t1 = get (up Hosted.empty (Turn { expected = None })) in
  Alcotest.(check bool) "a turn on no mark: dirty, never compared" true (Hosted.dirty (slot_of t1) && (slot_of t1).compared = None);
  let v = get (up v (Turn { expected = Some 0 })) in
  Alcotest.(check bool) "a turn keeps the occupants, read at 0" true
    (Option.equal Id.Set.equal (tasks_of v) (Some occ) && Option.map (fun (o : Hosted.occupants) -> o.at) (slot_of v).occupants = Some 0);
  (* R1: a clean mark only with the occupants read at its turn. *)
  Alcotest.(check bool) "compared after a turn, the occupants older: refused" true
    (match up v (Compared { turn = 1 }) with Error (`Refused _) -> true | _ -> false);
  Alcotest.(check bool) "occupants at a turn past: stale" true (stale (up v (Occupants { turn = 0; occupants = Id.Set.empty })));
  Alcotest.(check bool) "collecting a dirty mark: stale" true (stale (up v (Collecting { turn = 1 })));
  let v = get (up v (Occupants { turn = 1; occupants = Id.Set.empty })) in
  Alcotest.(check bool) "recorded empty, apart from never" true (Option.equal Id.Set.equal (tasks_of v) (Some Id.Set.empty));
  let v = get (up v (Compared { turn = 1 })) in
  let v = get (up v (Collecting { turn = 1 })) in
  Alcotest.(check bool) "occupants while collecting: stale" true (stale (up v (Occupants { turn = 1; occupants = occ })));
  Alcotest.(check bool) "a turn while collecting: stale" true (stale (up v (Turn { expected = Some 1 })));
  let back = get (up v (Not_collected { turn = 1 })) in
  Alcotest.(check bool) "given up: the occupants kept" true (Option.equal Id.Set.equal (tasks_of back) (Some Id.Set.empty));
  Alcotest.(check bool) "collected: the mark kept clean at its turn, no occupants" true
    (match (get (up v (Collected { turn = 1 }))).slot with
    | Some s -> s.turn = 2 && (not (Hosted.dirty s)) && Option.map (fun (o : Hosted.occupants) -> Id.Set.is_empty o.tasks) s.occupants = Some true
    | None -> false);
  (* A person's reset (5b of 80f2dfbq): on a dirty mark, all of it kept;
     given up, exactly as it was. *)
  let d = get (up Hosted.empty (Occupants { turn = 0; occupants = occ })) in
  let d = get (up d (Compared { turn = 0 })) in
  let d = get (up d (Turn { expected = Some 0 })) in
  let dirty_slot = slot_of d in
  Alcotest.(check bool) "resetting at another turn: stale" true (stale (up d (Resetting { turn = 0 })));
  Alcotest.(check bool) "resetting no mark: stale" true (stale (up Hosted.empty (Resetting { turn = 0 })));
  let r = get (up d (Resetting { turn = 1 })) in
  Alcotest.(check bool) "resetting a dirty mark: still dirty, occupants kept" true
    (Hosted.resetting (slot_of r) && Hosted.dirty (slot_of r) && Option.equal Id.Set.equal (tasks_of r) (Some occ));
  List.iter
    (fun (what, u) -> Alcotest.(check bool) (what ^ " while resetting: stale") true (stale (up r u)))
    [
      ("a turn", Hosted.Turn { expected = Some 1 });
      ("occupants", Occupants { turn = 1; occupants = Id.Set.empty });
      ("compared", Compared { turn = 1 });
      ("collecting", Collecting { turn = 1 });
    ];
  Alcotest.(check bool) "given up: exactly as it was" true (Hosted.slot_equal (slot_of (get (up r (Not_collected { turn = 1 })))) dirty_slot);
  (match (get (up r (Collected { turn = 1 }))).slot with
  | Some s -> Alcotest.(check bool) "reset done: clean at 2, no occupants, open" true (s.turn = 2 && (not (Hosted.dirty s)) && s.phase = Open)
  | None -> Alcotest.fail "reset done: no mark");
  let c = get (up v (Resetting { turn = 1 })) in
  Alcotest.(check bool) "resetting a collecting mark: resetting" true (Hosted.resetting (slot_of c) && not (Hosted.collecting (slot_of c)));
  (* Its flat form, both ways; never with collecting. *)
  let f = Hosted.to_flat r in
  Alcotest.(check bool) "flat: resetting" true (f.f_resetting && not f.f_collecting);
  Alcotest.(check bool) "flat and back" true (match Hosted.of_flat f with Ok r' -> Hosted.equal r r' | Error _ -> false);
  Alcotest.(check bool) "flat: both, refused" true (Result.is_error (Hosted.of_flat { f with f_collecting = true }));
  Alcotest.(check bool) "empty is empty" true (Hosted.is_empty Hosted.empty);
  Alcotest.(check bool) "a value is not" false (Hosted.is_empty (at 1))

let test_validate_malformed () =
  let t =
    Task.make ~id:(id "a") ~title:"two\nlines" ~description:" " ~owner:ilias ~created_at:now
      ~created_by:ilias ()
  in
  let vs, _ = Validate.check (State.of_tasks [ t ]) in
  let codes = List.map Validate.code vs in
  (* A closure mismatch (I7) is no longer a state to check but a record
     the decoder refuses (fn442ta6; test_format's flat records). *)
  Alcotest.(check (list string)) "violations" [ "malformed"; "malformed" ] codes

(* I9, I10 (84jyqfmf §3.2): review state and cancelled_via. *)
let test_validate_review () =
  let mk ?(state = Task.Stored.In_progress) ?(reviewers = []) ?(verdicts = []) ?(round = 0) i =
    Task.make ~id:(id i) ~title:"t" ~description:"d" ~owner:ilias ~created_at:now ~created_by:ilias ~state
      ~reviewers:(Handle.Set.of_list reviewers) ~verdicts ~round ()
  in
  let in_review = Task.Stored.In_review { reason = Plain } in
  let codes t = List.map Validate.code (fst (Validate.check (State.of_tasks [ t ]))) in
  let verdict h = { Task.reviewer = h; approve = true; at = now } in
  Alcotest.(check (list string)) "in review without reviewers" [ "review_state" ] (codes (mk "a" ~state:in_review ~round:1));
  Alcotest.(check (list string)) "only its owner reviews" [ "review_state" ]
    (codes (mk "a" ~state:in_review ~round:1 ~reviewers:[ ilias ]));
  Alcotest.(check (list string)) "never submitted" [ "review_state" ] (codes (mk "a" ~state:in_review ~reviewers:[ bob ]));
  Alcotest.(check (list string)) "a verdict by a stranger" [ "review_state" ]
    (codes (mk "a" ~state:in_review ~round:1 ~reviewers:[ bob ] ~verdicts:[ verdict ilias ]));
  Alcotest.(check (list string)) "two verdicts by one" [ "review_state" ]
    (codes (mk "a" ~state:in_review ~round:1 ~reviewers:[ bob ] ~verdicts:[ verdict bob; verdict bob ]));
  Alcotest.(check (list string)) "a sound review" [] (codes (mk "a" ~state:in_review ~round:1 ~reviewers:[ bob ] ~verdicts:[ verdict bob ]));
  (* cancelled_via on a task not cancelled (I10), forced_over or
     close_reason on one not in review, done or cancelled (I1): no longer
     states to check but records the decoder refuses (fn442ta6;
     test_format's flat records). Waiting: on someone, not its asker. *)
  let t = mk "a" in
  let codes' t = List.map Validate.code (fst (Validate.check (State.of_tasks [ t ]))) in
  let w on = Some { Task.on = Handle.Set.of_list on; by = ilias; since = now; entry = test_key 0; turn = Task.On; choices = [] } in
  Alcotest.(check (list string)) "waiting on no one" [ "malformed" ] (codes' { t with waiting = w [] });
  Alcotest.(check (list string)) "waiting on its asker" [ "malformed" ] (codes' { t with waiting = w [ ilias ] });
  Alcotest.(check (list string)) "waiting on bob" [] (codes' { t with waiting = w [ bob ] });
  (* W3: those who act on an open task, members of the project. *)
  let ws = Validate.warnings ~is_member:(fun h -> not (Handle.equal h bob)) (State.of_tasks [ { t with watchers = Handle.Set.singleton bob } ]) in
  Alcotest.(check int) "a watcher not a member" 1
    (List.length (List.filter (function Validate.Not_member { field = "watchers"; _ } -> true | _ -> false) ws));
  (* Whom a question waits on: whatever the task's status (dncsnw0y). *)
  let done_ = State.get (apply ~actor:t.owner (State.of_tasks [ t ]) (Op.Complete { task = t.id; force = false; reason = None })) t.id in
  let ws = Validate.warnings ~is_member:(fun h -> not (Handle.equal h bob)) (State.of_tasks [ { done_ with waiting = w [ bob ] } ]) in
  Alcotest.(check int) "asked on a done task, not a member" 1
    (List.length (List.filter (function Validate.Not_member { field = "waiting_on"; _ } -> true | _ -> false) ws));
  (* W4: an open leaf without its ancestor's reviewers (a7fbb3f9). *)
  let st = build [ create "p"; create ~parent:"p" "c" ] in
  let st = apply st (Op.Edit { task = id "p"; patch = { Op.empty_patch with reviewers = Some (Handle.Set.singleton bob) } }) in
  Alcotest.(check bool) "W4" true
    (List.exists (function Validate.Reviewer_missing { task; _ } -> Id.equal task (id "c") | _ -> false) (Validate.warnings st));
  (* A move under it is no way round: the moved open leaves take its
     reviewers (a7fbb3f9). *)
  let st = apply st (Op.Create { id = id "s"; task = Op.create ~title:"s" ~description:"d" () }) in
  let st = apply st (Op.Move { task = id "s"; parent = Some (id "p") }) in
  Alcotest.(check bool) "moved: takes p's reviewers" true (Handle.Set.mem bob (State.get st (id "s")).reviewers)

let test_w2 () =
  let st = build [ create "a"; create "b" ~deps:[ "a" ] ] in
  let st = apply st (Op.Complete { task = id "a"; force = false; reason = None }) in
  let st = apply st (Op.Complete { task = id "b"; force = false; reason = None }) in
  let st = apply st (Op.Reopen { task = id "a"; reason = "regression" }) in
  match Validate.check st with
  | [], [ Validate.Done_with_unsatisfied { task; _ } ] when Id.equal task (id "b") -> ()
  | _ -> Alcotest.fail "expected exactly W2 on b"

(* ---------- Events (§6) ---------- *)

let event_names evs = List.sort compare (List.map (fun (e : Event.t) -> Event.kind_name e.kind) evs)

let step ?(actor = ilias) st op =
  let st' = apply ~actor st op in
  (st', Event.diff ~actor:(Some actor) st st')

let test_events () =
  let st = build [ create "a"; create ~owner:bob "b" ~deps:[ "a" ] ] in
  let st, evs = step st (Op.Complete { task = id "a"; force = false; reason = None }) in
  Alcotest.(check (list string)) "complete" [ "prereq_done"; "task_ready" ] (event_names evs);
  List.iter
    (fun (e : Event.t) ->
      Alcotest.(check (list string)) "to bob" [ "bob" ]
        (List.map Handle.to_string (Handle.Set.elements e.recipients)))
    evs;
  (* The reopened task is itself ready again: its owner gets task_ready. *)
  let _, evs = step st (Op.Reopen { task = id "a"; reason = "oops" }) in
  Alcotest.(check (list string)) "reopen" [ "prereq_reopened"; "task_ready" ] (event_names evs);
  let _, evs = step st (Op.Assign { task = id "b"; owner = agent; steal = false }) in
  Alcotest.(check (list string)) "assign" [ "owner_changed" ] (event_names evs);
  (* Claiming bob's task notifies bob, the previous owner, not the claimer. *)
  let _, evs = step ~actor:agent st (Op.Claim { task = id "b"; steal = false }) in
  Alcotest.(check (list string)) "claim" [ "owner_changed" ] (event_names evs);
  Alcotest.(check (list string)) "claim recipients" [ "bob" ]
    (List.concat_map
       (fun (e : Event.t) -> List.map Handle.to_string (Handle.Set.elements e.recipients))
       evs);
  (* Creating a task owned by the actor notifies nobody. *)
  let _, evs = step st (create "z") in
  Alcotest.(check (list string)) "create own" [] (event_names evs);
  let _, evs = step st (create ~owner:bob "y") in
  Alcotest.(check (list string)) "create for bob" [ "owner_changed" ] (event_names evs)

let test_events_internal () =
  (* d depends on internal p: notified when p's last child completes. *)
  let st = build [ create "p"; create ~parent:"p" "x"; create ~owner:bob ~deps:[ "p" ] "d" ] in
  let _, evs = step st (Op.Complete { task = id "x"; force = false; reason = None }) in
  Alcotest.(check (list string)) "internal done" [ "prereq_done"; "task_ready" ] (event_names evs);
  let _, evs = step st (Op.Cancel { task = id "p"; reason = "no" }) in
  Alcotest.(check (list string)) "internal cancelled" [ "prereq_cancelled" ] (event_names evs)

let recipients_of kind evs =
  List.concat_map
    (fun (e : Event.t) ->
      if Event.kind_name e.kind = kind then List.map Handle.to_string (Handle.Set.elements e.recipients) else [])
    evs
  |> List.sort compare

(* task_done, task_cancelled, task_edited (SPEC §6.2). *)
(* What its reviewers review against (qcx8sb59): a change of a reviewed
   task's description or acceptance, in review or once a round was
   submitted, tells its reviewers (not the editor); its title does not;
   before any round, nobody. *)
let test_events_review_changed () =
  (* a (agent-1), reviewed by bob and ilias. *)
  let st = build [ create ~owner:agent "a" ] in
  let st = apply st (Op.Edit { task = id "a"; patch = { Op.empty_patch with reviewers = Some (Handle.Set.of_list [ bob; ilias ]) } }) in
  let edit ?(title = None) ?(description = None) ?(acceptance = None) () =
    Op.Edit { task = id "a"; patch = { Op.empty_patch with title; description; acceptance } }
  in
  let _, evs = step st (edit ~description:(Some "Before any round.") ()) in
  Alcotest.(check (list string)) "before any round: nobody" [] (recipients_of "review_task_changed" evs);
  let st = apply ~actor:agent st (Op.Complete { task = id "a"; force = false; reason = None }) in
  let _, evs = step st (edit ~description:(Some "In review.") ()) in
  Alcotest.(check (list string)) "in review: its reviewers but the editor" [ "bob" ] (recipients_of "review_task_changed" evs);
  let _, evs = step st (edit ~acceptance:(Some (Some "Tests pass.")) ()) in
  Alcotest.(check (list string)) "its acceptance too" [ "bob" ] (recipients_of "review_task_changed" evs);
  let _, evs = step st (edit ~title:(Some "Renamed") ()) in
  Alcotest.(check (list string)) "its title: nobody" [] (recipients_of "review_task_changed" evs);
  (* The same text again (but for normalized blanks) is no change. *)
  let st = apply st (edit ~description:(Some "In review.") ()) in
  let _, evs = step st (edit ~description:(Some "In review.  \n") ()) in
  Alcotest.(check (list string)) "the same text again: nobody" [] (recipients_of "review_task_changed" evs);
  (* Changes requested (back in progress, its round submitted): still. *)
  let st = apply ~actor:bob st (Op.Review { task = id "a"; approve = false; round = None }) in
  let _, evs = step ~actor:agent st (edit ~description:(Some "After changes requested.") ()) in
  Alcotest.(check (list string)) "after a round: its reviewers" [ "bob"; "ilias" ] (recipients_of "review_task_changed" evs)

(* Ending closes the question (1berpftx): a task done, or cancelled (an
   ancestor's cancel too), has its open question closed, its asker told
   (not the actor); one asked on a task already done stays open; a reopen
   clears a question a store from before kept (asked before the close),
   not one asked since. *)
let test_ending_closes_question () =
  let ask ?(at = now) ?(by = bob) ?(on = [ ilias ]) name st =
    let t = State.get st (id name) in
    State.add st { t with waiting = Some { Task.on = Handle.Set.of_list on; by; since = at; entry = test_key 0; turn = Task.On; choices = [] } }
  in
  let waiting st name = (State.get st (id name)).waiting <> None in
  let st = build [ create "p"; create ~parent:"p" "a"; create "b" ] in
  (* Done: closed, the asker told, not the actor. *)
  let st1, evs = step (ask "b" st) (Op.Complete { task = id "b"; force = false; reason = None }) in
  Alcotest.(check bool) "done: no question" false (waiting st1 "b");
  Alcotest.(check (list string)) "done: its asker told" [ "bob" ] (recipients_of "closed" evs);
  (* Asked by its own completer: nobody (the actor rule). *)
  let _, evs = step (ask ~by:ilias ~on:[ bob ] "b" st) (Op.Complete { task = id "b"; force = false; reason = None }) in
  Alcotest.(check (list string)) "done by its asker: nobody" [] (recipients_of "closed" evs);
  (* Cancelled through an ancestor. *)
  let st2 = apply (ask "a" st) (Op.Cancel { task = id "p"; reason = "no" }) in
  Alcotest.(check bool) "an ancestor cancelled: no question" false (waiting st2 "a");
  (* A question asked on a task already done stays, whatever else happens. *)
  let st3 = ask ~at:(Timestamp.of_string_exn "2026-11-12T12:00:00Z") "b" st1 in
  let st3 = apply st3 (create "c") in
  Alcotest.(check bool) "asked on a done task: still open" true (waiting st3 "b");
  (* Reopened: a question asked after the close stays; one from before it
     (a store from before 1berpftx) is cleared. *)
  Alcotest.(check bool) "reopened: asked since the close, kept" true (waiting (apply st3 (Op.Reopen { task = id "b"; reason = "again" })) "b");
  let stale = ask ~at:(Timestamp.of_string_exn "2026-11-10T12:00:00Z") "b" st1 in
  Alcotest.(check bool) "reopened: asked before the close, cleared" false (waiting (apply stale (Op.Reopen { task = id "b"; reason = "again" })) "b");
  (* The same second as the close: taken as before it, cleared. *)
  let same = ask ~at:now "b" st1 in
  Alcotest.(check bool) "reopened: asked in the close's second, cleared" false (waiting (apply same (Op.Reopen { task = id "b"; reason = "again" })) "b")

let test_events_close_edit () =
  (* p (bob) > x (agent-1), y (agent-1) > z (bob). *)
  let st =
    build
      [
        create ~owner:bob "p";
        create ~owner:agent ~parent:"p" "x";
        create ~owner:agent ~parent:"p" "y";
        create ~owner:bob ~parent:"y" "z";
      ]
  in
  (* Cancelling p: bob hears about p only (z is below it); agent-1 about x
     and y, the topmost tasks it is interested in. Never the actor. *)
  let _, evs = step st (Op.Cancel { task = id "p"; reason = "no" }) in
  Alcotest.(check (list string)) "cancel subtree" [ "agent-1"; "agent-1"; "bob" ] (recipients_of "task_cancelled" evs);
  (* Cancelling y alone: agent-1 for y; bob for z, since bob does not
     follow y. *)
  let _, evs = step st (Op.Cancel { task = id "y"; reason = "no" }) in
  Alcotest.(check (list string)) "cancel y" [ "agent-1"; "bob" ] (recipients_of "task_cancelled" evs);
  (* Completing x (by its owner) notifies nobody: no watchers yet. The
     parent p is not done yet (y is open). *)
  let _, evs = step ~actor:agent st (Op.Complete { task = id "x"; force = false; reason = None }) in
  Alcotest.(check (list string)) "done, unwatched" [] (recipients_of "task_done" evs);
  (* With ilias watching x, ilias hears. *)
  let watch = { Op.empty_patch with watchers = Some (Handle.Set.singleton ilias) } in
  let st = apply st (Op.Edit { task = id "x"; patch = watch }) in
  let _, evs = step ~actor:agent st (Op.Complete { task = id "x"; force = false; reason = None }) in
  Alcotest.(check (list string)) "done, watched" [ "ilias" ] (recipients_of "task_done" evs);
  (* bob completes z, the last open leaf: y and p are done too. agent-1
     hears about y; bob made the change, so nobody about p or z. *)
  let st = apply ~actor:agent st (Op.Complete { task = id "x"; force = false; reason = None }) in
  let _, evs = step ~actor:bob st (Op.Complete { task = id "z"; force = false; reason = None }) in
  Alcotest.(check (list string)) "internal done" [ "agent-1" ] (recipients_of "task_done" evs);
  (* The sponsor of an agent owner hears too: bob, as agent-1's sponsor,
     besides ilias, who watches x. *)
  let st' = apply ~actor:agent st (Op.Reopen { task = id "x"; reason = "again" }) in
  let st'' = apply ~actor:agent st' (Op.Complete { task = id "x"; force = false; reason = None }) in
  let sponsor h = if Handle.equal h agent then Some bob else None in
  let evs = Event.diff ~sponsor ~actor:(Some agent) st' st'' in
  Alcotest.(check (list string)) "sponsor" [ "bob"; "ilias" ] (recipients_of "task_done" evs);
  (* Edits: the owner and watchers hear, with the changed fields; a
     watchers-only change is not an edit. *)
  let st = build [ create ~owner:agent "e" ] in
  let patch = { Op.empty_patch with title = Some "New title"; priority = Some Task.P0 } in
  let _, evs = step st (Op.Edit { task = id "e"; patch }) in
  Alcotest.(check (list string)) "edited" [ "agent-1" ] (recipients_of "task_edited" evs);
  (match List.find_opt (fun (e : Event.t) -> Event.kind_name e.kind = "task_edited") evs with
  | Some { kind = Task_edited { fields; _ }; _ } -> Alcotest.(check (list string)) "fields" [ "title"; "priority" ] fields
  | _ -> Alcotest.fail "no task_edited");
  let _, evs = step st (Op.Edit { task = id "e"; patch = watch }) in
  Alcotest.(check (list string)) "watchers only" [] (event_names evs);
  let _, evs = step ~actor:agent st (Op.Edit { task = id "e"; patch }) in
  Alcotest.(check (list string)) "own edit" [] (event_names evs)

(* Questions (§5.1): who a question waits on, how replies pass the turn,
   what closes it, and the answered event. *)
let test_questions () =
  let st = build [ create ~owner:agent "a" ] in
  let task = State.get st (id "a") in
  let entry ?(author = agent) ?(choices = []) ?(resolves = false) kind body =
    Entry.stored ~author ~at:now ~kind ~choices ~resolves body
  in
  let sponsor h = if Handle.equal h agent then Some ilias else None in
  let hs s = List.map Handle.to_string (Handle.Set.elements s) in
  let show = function
    | Ok (Some (w : Task.waiting)) ->
        Printf.sprintf "%s asked %s; turn %s" (Handle.to_string w.by) (String.concat "," (hs w.on)) (String.concat "," (hs (Task.waiting_for w)))
    | Ok None -> "closed"
    | Error (`Bad e) -> "error: " ^ e
    | Error (`Question_open h) -> "open by " ^ Handle.to_string h
  in
  let answerers h = Handle.Set.of_list (Option.to_list (sponsor h)) in
  let ask ?author body = Question.waiting_after ~answerers ~key:(test_key 1) task (entry ?author Question body) in
  let check what expected r = Alcotest.(check string) what expected (show r) in
  check "mentioned" "agent-1 asked bob; turn bob" (ask "@bob which DB?");
  check "agent: its sponsor" "agent-1 asked ilias; turn ilias" (ask "Which DB?");
  check "human: the owner" "bob asked agent-1; turn agent-1" (ask ~author:bob "Status?");
  check "nobody to ask" "error: a question needs someone to answer it: mention them (@handle)"
    (Question.waiting_after ~answerers:(fun _ -> Handle.Set.empty) ~key:(test_key 1) task (entry Question "Hm?"));
  (* A discussion: replies pass the turn; it stays open. *)
  let asked =
    { task with waiting = Some { on = Handle.Set.singleton ilias; by = agent; since = now; entry = test_key 0; turn = On; choices = [ "Postgres"; "SQLite" ] } }
  in
  let after ?(t = asked) ?author ?resolves kind body = Question.waiting_after ~answerers ~key:(test_key 1) t (entry ?author ?resolves kind body) in
  (* The question it is on: kept through replies, the new one's when the
     asker asks again (m734h6yy). *)
  let entry_of r = match r with Ok (Some (w : Task.waiting)) -> Some (Entry.Key.to_string w.entry) | _ -> None in
  Alcotest.(check (option string)) "a reply keeps its question" (Some (Entry.Key.to_string (test_key 0)))
    (entry_of (after ~author:ilias Message "Which is lighter?"));
  Alcotest.(check (option string)) "replaced: the new question" (Some (Entry.Key.to_string (test_key 1)))
    (entry_of (after Question "@bob then?"));
  check "a reply: the asker's turn" "agent-1 asked ilias; turn agent-1" (after ~author:ilias Message "Which is lighter?");
  check "a follow-up question: the same" "agent-1 asked ilias; turn agent-1" (after ~author:ilias Question "Why ask?");
  let replied = { asked with waiting = Option.map (fun w -> { w with Task.turn = Task.By }) asked.waiting } in
  check "the asker replies: their turn" "agent-1 asked ilias; turn ilias" (after ~t:replied Message "SQLite is.");
  check "a choice closes it" "closed" (after ~author:ilias Message " postgres ");
  (* Only a message closes with a choice (85c6z24k, A D9): a question by the
     one asked, its body a choice, asks back: the turn passes, still open. *)
  check "a question whose body is a choice passes the turn and leaves the question open" "agent-1 asked ilias; turn agent-1" (after ~author:ilias Question "Postgres");
  check "someone else's message: unchanged" "agent-1 asked ilias; turn ilias" (after ~author:bob Message "Hi");
  check "a note: unchanged" "agent-1 asked ilias; turn ilias" (after ~author:ilias Note "thinking");
  check "someone else's question: refused" "open by agent-1" (after ~author:bob Question "@ilias and mine?");
  check "the asker asks again: replaced" "agent-1 asked bob; turn bob" (after Question "@bob then?");
  (* Closing. *)
  check "by the asker" "closed" (after ~resolves:true Decision "SQLite.");
  let owned = { asked with owner = bob } in
  check "by the task's owner" "closed" (after ~t:owned ~author:bob ~resolves:true Message "Settled: SQLite.");
  check "by the one asked, in their own words" "closed" (after ~t:owned ~author:ilias ~resolves:true Message "SQLite, and 3 too.");
  check "not by anyone else" "error: only the asker, those it waits on, or the task's owner can close its question"
    (after ~author:bob ~resolves:true Message "SQLite.");
  check "nothing to close" "error: there is no open question to close" (after ~t:task ~resolves:true Note "x");
  (* The asker hears when the turn comes back (replied: still open), and
     when someone else closes it (closed, with the choice picked); not of
     its own moves. *)
  let st_asked = State.add st asked in
  let events ?entries ~actor after = Event.diff ?entries ~actor:(Some actor) st_asked (State.add st after) in
  let names evs = List.map (fun (e : Event.t) -> Event.kind_name e.kind) evs in
  Alcotest.(check (list string)) "replied" [ "agent-1" ] (recipients_of "replied" (events ~actor:ilias replied));
  Alcotest.(check (list string)) "a reply does not close" [] (recipients_of "closed" (events ~actor:ilias replied));
  let closed_by ?entries actor =
    List.filter_map
      (fun (e : Event.t) -> match e.kind with Event.Closed { by; choice; _ } -> Some (Option.map Handle.to_string by, choice) | _ -> None)
      (events ?entries ~actor task)
  in
  Alcotest.(check (list (pair (option string) (option string))))
    "closed by a choice" [ (Some "ilias", Some "SQLite") ]
    (closed_by ~entries:[ (Entry.Task (id "a"), { key = test_key 1; entry = entry ~author:ilias Message " sqlite " }) ] ilias);
  Alcotest.(check (list (pair (option string) (option string))))
    "closed in their own words" [ (Some "ilias", None) ]
    (closed_by ~entries:[ (Entry.Task (id "a"), { key = test_key 1; entry = entry ~author:ilias ~resolves:true Message "Both." }) ] ilias);
  Alcotest.(check (list string)) "withdrawn" [] (names (events ~actor:agent task));
  (* The entry each is about (shmahnv3), by its key. *)
  let about after l =
    let entries = List.mapi (fun i (task, entry) -> (Entry.Task (id task), { Entry.key = test_key (i + 1); entry })) l in
    List.filter_map
      (fun (e : Event.t) ->
        match e.kind with
        | Event.Closed { entry; _ } | Replied { entry; _ } -> Some (Option.fold ~none:"none" ~some:Entry.Key.to_string entry)
        | _ -> None)
      (events ~entries ~actor:ilias after)
  in
  let key n = [ Entry.Key.to_string (test_key n) ] in
  let by ?(author = ilias) ?resolves kind body = ("a", entry ~author ?resolves kind body) in
  let is what expected got = Alcotest.(check (list string)) what expected got in
  is "replied: the reply" (key 1) (about replied [ by Message "Why?" ]);
  is "replied: the last, of any kind" (key 2) (about replied [ by Message "Why?"; by Note "It left." ]);
  is "closed by a decision" (key 1) (about task [ by ~resolves:true Decision "SQLite." ]);
  is "closed: the one that closes, not the last" (key 1) (about task [ by ~resolves:true Decision "SQLite."; by Message "Thanks." ]);
  is "closed: a choice, not the last" (key 1) (about task [ by Message "sqlite"; by Message "Thanks." ]);
  let choice_of l =
    let entries = List.mapi (fun i (task, entry) -> (Entry.Task (id task), { Entry.key = test_key (i + 1); entry })) l in
    List.map snd (closed_by ~entries ilias)
  in
  let both = [ by Message "SQLite"; by ~resolves:true Decision "Both." ] in
  is "closed: a choice, then a decision: the decision" (key 2) (about task both);
  Alcotest.(check (list (option string))) "  and no choice" [ None ] (choice_of both);
  Alcotest.(check (list (option string))) "someone else's choice is not the actor's" [ None ] (choice_of [ by ~author:bob Message "SQLite" ]);
  is "closed by the task's end, a message with it" (key 1) (about { task with state = State.(get (apply st (Op.Cancel { task = id "a"; reason = "no" })) (id "a")).state } [ by Message "Not needed." ]);
  is "closed, nothing said" [ "none" ] (about task []);
  is "not someone else's, nor another task's" [ "none" ] (about task [ by ~author:bob Message "Hi"; ("b", entry ~author:ilias Message "Hi") ])

let test_mentions () =
  let m s = List.map Handle.to_string (Handle.Set.elements (Entry.mentions s)) in
  Alcotest.(check (list string)) "simple" [ "bob"; "ilias" ] (m "hey @bob and @ilias.");
  Alcotest.(check (list string)) "email" [] (m "mail me@example.com");
  Alcotest.(check (list string)) "code" [] (m "see `@types/node` and\n```\n@bob\n```");
  Alcotest.(check (list string)) "path" [] (m "@scope/pkg");
  Alcotest.(check (list string)) "trailing dash" [ "bob" ] (m "@bob- hi");
  (* A permission question's command (pphcte6h: "waiting on runtest"). *)
  Alcotest.(check (list string)) "fenced" [] (m "run:\n\n```\ndune build @runtest\n```\n\nok?");
  Alcotest.(check (list string)) "fenced, longer, with ``` inside" [ "ilias" ]
    (m "````\necho ```\n@bob\n```\n@carol\n````\n@ilias");
  Alcotest.(check (list string)) "tildes" [] (m "~~~\n@bob\n~~~");
  Alcotest.(check (list string)) "indented block" [] (m "run:\n\n    dune build @runtest\n\nok?");
  Alcotest.(check (list string)) "indented continuation is text" [ "bob" ] (m "a line\n    @bob");
  Alcotest.(check (list string)) "double backticks" [ "ilias" ] (m "``a ` @bob`` @ilias");
  Alcotest.(check (list string)) "unmatched backtick" [ "bob" ] (m "a ` b @bob");
  let st = build [ create "a" ] in
  let evs =
    Event.of_entry st (Entry.Task (id "a"))
      { key = test_key 3; entry = Entry.stored ~author:bob ~at:now ~kind:Message ~choices:[] ~resolves:false "@agent-1 please look" }
  in
  Alcotest.(check (list string)) "each names its entry" [ Entry.Key.to_string (test_key 3); Entry.Key.to_string (test_key 3) ]
    (List.filter_map
       (fun (e : Event.t) ->
         match e.kind with Message_posted { entry; _ } | Mentioned { entry; _ } | Asked { entry; _ } -> Some (Entry.Key.to_string entry) | _ -> None)
       evs);
  Alcotest.(check (list string)) "entry events" [ "mentioned"; "message_posted" ] (event_names evs);
  (* An agent's message also goes to its sponsor, unless mentioned. *)
  let sponsor h = if Handle.equal h agent then Some ilias else None in
  let msg body = { Entry.key = test_key 1; entry = Entry.stored ~author:agent ~at:now ~kind:Message ~choices:[] ~resolves:false body } in
  let to_ilias target body =
    Event.of_entry ~sponsor st target (msg body)
    |> List.filter (fun (e : Event.t) -> Handle.Set.mem ilias e.recipients)
    |> event_names
  in
  Alcotest.(check (list string)) "sponsor, task" [ "message_posted" ] (to_ilias (Entry.Task (id "a")) "Question?");
  Alcotest.(check (list string)) "sponsor, project" [ "message_posted" ] (to_ilias Entry.Project "Hello.");
  Alcotest.(check (list string)) "sponsor mentioned" [ "mentioned" ] (to_ilias Entry.Project "@ilias hello.");
  (* Watchers of an ancestor follow messages in its subtree. *)
  let st = build [ create "r"; create ~parent:"r" "c"; create ~parent:"c" "g" ] in
  let watch = { Op.empty_patch with watchers = Some (Handle.Set.singleton bob) } in
  let st = apply st (Op.Edit { task = id "r"; patch = watch }) in
  let evs = Event.of_entry st (Entry.Task (id "g")) (msg "Progress.") in
  Alcotest.(check (list string)) "subtree watcher" [ "bob"; "ilias" ] (recipients_of "message_posted" evs)

(* ---------- Properties ---------- *)

(* Brute-force satisfiability: expand inherited dependencies to the leaf
   level ("leaf L completes after every leaf below each prerequisite of L")
   and look for a cycle by naive DFS. Must agree with Constraint.find_cycle. *)
let brute_force_cyclic st =
  let leaves_under x =
    if State.is_leaf st x then [ x ] else List.filter (State.is_leaf st) (State.descendants st x)
  in
  let leaves = List.filter (State.is_leaf st) (List.map fst (Id.Map.bindings (State.tasks st))) in
  let succ l = List.concat_map (fun (p, _) -> leaves_under p) (State.prereqs st l) in
  let color = Hashtbl.create 16 in
  let rec visit l =
    match Hashtbl.find_opt color l with
    | Some `Done -> false
    | Some `Active -> true
    | None ->
        Hashtbl.replace color l `Active;
        let c = List.exists visit (succ l) in
        Hashtbl.replace color l `Done;
        c
  in
  List.exists visit leaves

let random_forest rs n =
  let ids = Array.init n (fun i -> id (Printf.sprintf "t%d" i)) in
  let tasks =
    Array.to_list
      (Array.mapi
         (fun i tid ->
           let parent = if i > 0 && Random.State.int rs 3 > 0 then Some ids.(Random.State.int rs i) else None in
           let deps =
             List.init (Random.State.int rs 3) (fun _ -> ids.(Random.State.int rs n))
             |> List.filter (fun d -> not (Id.equal d tid))
           in
           Task.make ~id:tid ~title:"t" ~description:"d" ~owner:ilias ~created_at:now ~created_by:ilias
             ?parent ~depends_on:(Id.Set.of_list deps) ())
         ids)
  in
  State.of_tasks tasks

let test_cycle_property () =
  let rs = Random.State.make [| 7 |] in
  let cyclic = ref 0 in
  for _ = 1 to 2000 do
    let st = random_forest rs (2 + Random.State.int rs 8) in
    let expected = brute_force_cyclic st in
    let found = Constraint.find_cycle st in
    if expected then incr cyclic;
    if expected <> Option.is_some found then
      Alcotest.failf "disagreement (brute force says cyclic=%b)" expected;
    (* A reported cycle must consist of real edges. *)
    match found with
    | None -> ()
    | Some nodes ->
        let edge u v =
          match (u, v) with
          | Constraint.End l, Constraint.Gate l' -> Id.equal l l' && State.is_leaf st l
          | End x, End c -> Option.equal Id.equal (State.parent st c) (Some x)
          | Gate c, Gate x -> Option.equal Id.equal (State.parent st c) (Some x)
          | Gate x, End y -> Id.Set.mem y (State.get st x).depends_on
        in
        let arr = Array.of_list nodes in
        let k = Array.length arr in
        Array.iteri
          (fun i u ->
            if not (edge u arr.((i + 1) mod k)) then
              Alcotest.failf "bogus cycle edge %a -> %a" Constraint.pp_node u Constraint.pp_node
                arr.((i + 1) mod k))
          arr
  done;
  (* Make sure both outcomes were exercised. *)
  Alcotest.(check bool) "some cyclic" true (!cyclic > 100);
  Alcotest.(check bool) "some acyclic" true (!cyclic < 1900)

(* Random operation sequences: every accepted operation leaves a valid
   state whose reverse indexes match a from-scratch rebuild. *)
let test_random_ops () =
  let rs = Random.State.make [| 1234 |] in
  let principals = [| ilias; bob; agent |] in
  let total = ref 0 in
  for _ = 1 to 200 do
    let st = ref State.empty and next = ref 0 and accepted = ref 0 in
    for _ = 1 to 60 do
      let ids = Array.of_list (List.map fst (Id.Map.bindings (State.tasks !st))) in
      let pick () = ids.(Random.State.int rs (Array.length ids)) in
      let actor = principals.(Random.State.int rs 3) in
      let op =
        if Array.length ids = 0 || Random.State.int rs 4 = 0 then begin
          incr next;
          let parent = if Array.length ids > 0 && Random.State.bool rs then Some (pick ()) else None in
          Op.Create { id = id (Printf.sprintf "n%04d" !next); task = Op.create ~title:"t" ~description:"d" ?parent () }
        end
        else
          let x = pick () and y = pick () in
          match Random.State.int rs 11 with
          | 0 -> Op.Dep_add { dependent = x; prereq = y }
          | 1 -> Op.Dep_rm { dependent = x; prereq = y }
          | 2 -> Op.Start x
          | 3 -> Op.Complete { task = x; force = Random.State.bool rs; reason = Some "r" }
          | 4 -> Op.Reopen { task = x; reason = "r" }
          | 5 -> Op.Cancel { task = x; reason = "r" }
          | 6 -> Op.Move { task = x; parent = (if Random.State.bool rs then Some y else None) }
          | 7 -> Op.Delete x
          | 8 -> Op.Assign { task = x; owner = actor; steal = Random.State.bool rs }
          | 9 -> Op.Claim { task = x; steal = Random.State.bool rs }
          | _ -> Op.Dep_add { dependent = x; prereq = y }
      in
      match Op.apply (ctx ~actor ()) !st op with
      | Error _ -> ()
      | Ok (st', _) ->
          incr accepted;
          assert_valid st';
          let rebuilt = State.of_tasks (List.map snd (Id.Map.bindings (State.tasks st'))) in
          Id.Map.iter
            (fun i _ ->
              if
                not
                  (Id.Set.equal (State.children st' i) (State.children rebuilt i)
                  && Id.Set.equal (State.dependents st' i) (State.dependents rebuilt i)
                  && Eff.equal (State.eff st' i) (State.eff rebuilt i))
              then Alcotest.failf "index mismatch on %a after %s" Id.pp i (Op.name op))
            (State.tasks st');
          (* Events never crash and never target the actor (except task_ready). *)
          List.iter
            (fun (e : Event.t) ->
              match e.kind with
              | Task_ready _ -> ()
              | _ ->
                  if Handle.Set.mem actor e.recipients then
                    Alcotest.failf "actor notified: %a" Event.pp e)
            (Event.diff ~actor:(Some actor) !st st');
          st := st'
    done;
    total := !total + !accepted
  done;
  (* Many random operations are legitimately rejected (e.g. anything below a
     cancelled task); make sure enough of them went through. *)
  if !total < 4000 then Alcotest.failf "too few accepted operations: %d" !total

(* How much one write may hold (hyvyfy85): checked against what changes,
   so that a task already over a limit still takes other edits. *)
let test_sizes () =
  let mk ?(labels = []) ?(fields = []) ?(description = "d") i =
    Task.make ~id:(id i) ~title:"t" ~description ~owner:ilias ~created_at:now ~created_by:ilias
      ~labels:(Task.String_set.of_list labels) ~fields:(Task.String_map.of_seq (List.to_seq fields)) ()
  in
  let many n = List.init n (Printf.sprintf "l%d") in
  let check name expected got = Alcotest.(check (list string)) name expected got in
  let d = Sizes.default in
  check "a new task within the limits" [] (Sizes.task_changes d ~before:None (mk "a"));
  check "33 labels" [ "labels: more than 32" ] (Sizes.task_changes d ~before:None (mk ~labels:(many 33) "a"));
  check "a long description" [ "description: longer than 64 KiB" ]
    (Sizes.task_changes d ~before:None (mk ~description:(String.make (64 * 1024 + 1) 'x') "a"));
  check "a long field" [ "field \"k\": longer than 4 KiB" ] (Sizes.task_changes d ~before:None (mk ~fields:[ ("k", String.make 4097 'x') ] "a"));
  (* The host's value: its texts as field values, its marks and verdicts
     counted as fields. *)
  let hosted h = { (mk "a") with hosted = h } in
  check "a long session" [ "hosted session: longer than 4 KiB" ]
    (Sizes.task_changes d ~before:None
       (hosted (Hosted.with_session (Some (Result.get_ok (Hosted.line_of_string (String.make 4097 'x')))) Hosted.empty)));
  check "too many marks" [ "hosted marks and verdicts: more than 64" ]
    (Sizes.task_changes d ~before:None
       (hosted
          (Hosted.with_told
             (Hosted.Told.of_list
                (List.init 65 (fun i -> Hosted.Told.Push_awaited (Result.get_ok (Hosted.round_of_int (i + 1))))))
             Hosted.empty)));
  let old = mk ~labels:(many 40) "a" in
  check "over before, unchanged: other edits taken" [] (Sizes.task_changes d ~before:(Some old) { old with title = "new" });
  check "over before, raised: refused" [ "labels: more than 32" ]
    (Sizes.task_changes d ~before:(Some old) { old with labels = Task.String_set.of_list (many 41) });
  check "over before, lowered: taken" [] (Sizes.task_changes d ~before:(Some old) { old with labels = Task.String_set.of_list (many 39) });
  check "a long close reason" [ "the reason: longer than 64 KiB" ]
    (Sizes.task_changes d ~before:None { (mk "a") with state = Cancelled { closure = { at = now; by = ilias }; reason = String.make (64 * 1024 + 1) 'x'; via = None; over = Id.Set.empty } });
  Alcotest.(check bool) "an artifact of 10 MiB" true (Sizes.artifact d (String.make (10 * 1024 * 1024) 'x') = Ok ());
  Alcotest.(check bool) "one byte more" true (Result.is_error (Sizes.artifact d (String.make (10 * 1024 * 1024 + 1) 'x')));
  Alcotest.(check bool) "an entry over 64 KiB, the default's" true (Result.is_error (Sizes.body d (String.make (64 * 1024 + 1) 'x')));
  Alcotest.(check bool) "Entry.make's ceiling: 96 KiB" true
    (Result.is_error (Entry.make ~author:ilias ~at:now ~kind:Note (String.make (96 * 1024 + 1) 'x'))
    && Result.is_ok (Entry.make ~author:ilias ~at:now ~kind:Note (String.make (64 * 1024 + 1) 'x')));
  (* Today's numbers, pinned: a default cannot move by accident. *)
  Alcotest.(check (list (pair string int))) "the defaults"
    [
      ("body", 65536); ("artifact", 10485760); ("request", 16777216); ("labels", 32); ("label", 64); ("fields", 64); ("field-key", 64);
      ("field-value", 4096); ("links", 64); ("link", 2048); ("dependencies", 256);
    ]
    (Sizes.to_assoc d);
  (* Each bound, both ends: in at them, out one past (vebfwbj9). *)
  List.iter
    (fun st ->
      let lo, hi = Sizes.bounds st in
      let ok v = Result.is_ok (Sizes.make [ (st, v) ] |> fun r -> match st with Sizes.Artifact -> Sizes.make [ (st, v); (Request, 128 * 1024 * 1024) ] | _ -> r) in
      let lo = match st with Sizes.Request -> 10 * 1024 * 1024 + (64 * 1024) | _ -> lo in
      Alcotest.(check bool) (Sizes.name st ^ " at its lower bound") true (ok lo);
      Alcotest.(check bool) (Sizes.name st ^ " below it") false (ok (lo - 1));
      Alcotest.(check bool) (Sizes.name st ^ " at its upper bound") true (ok hi);
      Alcotest.(check bool) (Sizes.name st ^ " above it") false (ok (hi + 1)))
    Sizes.all;
  Alcotest.(check bool) "the request below what an artifact needs" true
    (match Sizes.make [ (Artifact, 20 * 1024 * 1024); (Request, 20 * 1024 * 1024) ] with Error m -> String.length m > 0 | Ok _ -> false);
  Alcotest.(check bool) "fields times a value over 1 MiB" true (Result.is_error (Sizes.make [ (Fields, 128); (Field_value, 16 * 1024) ]));
  Alcotest.(check bool) "a setting given twice" true (Result.is_error (Sizes.make [ (Labels, 8); (Labels, 9) ]));
  (* The hook's argument and the names, both ways. *)
  let some = match Sizes.make [ (Labels, 8); (Body, 2048) ] with Ok s -> s | Error e -> Alcotest.fail e in
  Alcotest.(check (list (pair string int))) "to_arg, of_arg" (Sizes.to_assoc some)
    (match Sizes.of_arg (Sizes.to_arg some) with Ok s -> Sizes.to_assoc s | Error e -> Alcotest.fail e);
  Alcotest.(check bool) "an unknown name" true (Result.is_error (Sizes.of_arg "colour=3"));
  (* What changes under a lowered bound (point 2): a size refused only for
     a value written; a count only when raised past the bound. *)
  let low = match Sizes.make [ (Body, 1024); (Labels, 4) ] with Ok s -> s | Error e -> Alcotest.fail e in
  let long = mk ~description:(String.make 2000 'x') ~labels:(many 6) "a" in
  check "an over-long description untouched: taken" [] (Sizes.task_changes low ~before:(Some long) { long with title = "new" });
  check "rewritten, still over: refused" [ "description: longer than 1 KiB" ]
    (Sizes.task_changes low ~before:(Some long) { long with description = String.make 1500 'y' });
  check "a label removed, still over: taken" [] (Sizes.task_changes low ~before:(Some long) { long with labels = Task.String_set.of_list (many 5) });
  check "a label added: refused" [ "labels: more than 4" ]
    (Sizes.task_changes low ~before:(Some long) { long with labels = Task.String_set.of_list (many 7) })

(* Untrusted text, made safe to show (n230e9a9): each class escaped,
   ordinary text kept, invalid bytes shown. *)
let test_shown () =
  let module S = Shown in
  let i s = S.to_string (S.inline s) and b s = S.to_string (S.block s) in
  let check name expected got = Alcotest.(check string) name expected got in
  check "plain, any script" "café 日本語 Ωμέγα" (i "café 日本語 Ωμέγα");
  check "terminal escapes" "⟨U+001B⟩[2J⟨U+001B⟩]0;x⟨U+0007⟩" (i "\027[2J\027]0;x\007");
  check "DEL and C1" "⟨U+007F⟩⟨U+009B⟩" (i "\127\194\155");
  check "inline: newline and tab escaped" "a⟨U+000A⟩b⟨U+0009⟩c" (i "a\nb\tc");
  check "block: newline and tab kept" "a\nb\tc" (b "a\nb\tc");
  check "other line breaks" "⟨U+000D⟩⟨U+000B⟩⟨U+000C⟩⟨U+0085⟩⟨U+2028⟩⟨U+2029⟩" (b "\r\011\012\194\133\226\128\168\226\128\169");
  check "bidi controls" "⟨U+202E⟩⟨U+2066⟩⟨U+200F⟩⟨U+061C⟩" (i "\226\128\174\226\129\166\226\128\143\216\156");
  check "zero-width and joiners" "⟨U+200B⟩⟨U+200C⟩⟨U+200D⟩⟨U+2060⟩⟨U+FEFF⟩⟨U+00AD⟩" (i "\226\128\139\226\128\140\226\128\141\226\129\160\239\187\191\194\173");
  check "variation selectors" "⟨U+FE0F⟩⟨U+E0100⟩" (i "\239\184\143\243\160\132\128");
  check "tag characters" "⟨U+E0001⟩⟨U+E0041⟩⟨U+E007F⟩" (i "\243\160\128\129\243\160\129\129\243\160\129\191");
  check "invalid bytes" "a⟨xFF⟩b⟨xC3⟩" (i "a\255b\195");
  check "framed" "│ one\n│ --- forged\n│ " (S.to_string (S.framed "one\n--- forged\n"));
  check "framed: no other break steps out" "│ a⟨U+2028⟩--- forged" (S.to_string (S.framed "a\226\128\168--- forged"));
  Alcotest.(check bool) "escaped: tags" true (S.escaped (Uchar.of_int 0xE0041));
  Alcotest.(check bool) "escaped: not a letter" false (S.escaped (Uchar.of_int 0x05D0));
  check "annotation and hieroglyph format controls" "⟨U+FFF9⟩⟨U+13430⟩" (i "\239\191\185\240\147\144\176");
  check "a visible format character stays" "\216\128" (i "\216\128");
  (* In JSON: \u escapes, the same value. *)
  check "json" {|"a\u009bb\u202ec\udb40\udc41é"|} (S.json "\"a\194\155b\226\128\174c\243\160\129\129é\"");
  check "json: the value unchanged" "a\194\155b\243\160\129\129"
    (match Yojson.Safe.from_string (S.json (Yojson.Safe.to_string (`String "a\194\155b\243\160\129\129"))) with
    | `String v -> v
    | _ -> "?");
  (* The table, pinned (Unicode 15.1): changing it is deliberate. *)
  Alcotest.(check int) "ranges" 20 (List.length S.escaped_ranges);
  Alcotest.(check (pair int int)) "the first" (0x00AD, 0x00AD) (List.hd S.escaped_ranges);
  Alcotest.(check (pair int int)) "the last" (0x13430, 0x1343F) (List.nth S.escaped_ranges 19)

let () =
  Alcotest.run "coalesce.core"
    [
      ( "scalars",
        [ Alcotest.test_case "ids" `Quick test_ids; Alcotest.test_case "every effective status" `Quick test_eff_all; Alcotest.test_case "every link rel" `Quick test_link_rels; Alcotest.test_case "id prefixes" `Quick test_resolve_prefix; Alcotest.test_case "handles" `Quick test_handles;
          Alcotest.test_case "timestamps" `Quick test_timestamps ] );
      ( "derived",
        [ Alcotest.test_case "effective status" `Quick test_eff;
          Alcotest.test_case "readiness" `Quick test_readiness;
          Alcotest.test_case "dependency on internal task" `Quick test_dep_on_internal;
          Alcotest.test_case "cycles" `Quick test_cycles ] );
      ( "operations",
        [ Alcotest.test_case "create under leaf" `Quick test_create_under_leaf;
          Alcotest.test_case "complete" `Quick test_complete;
          Alcotest.test_case "ownership" `Quick test_ownership;
          Alcotest.test_case "claim" `Quick test_claim;
          Alcotest.test_case "leave" `Quick test_leave;
          Alcotest.test_case "review" `Quick test_review;
          Alcotest.test_case "review rules (84jyqfmf)" `Quick test_review_rules;
          Alcotest.test_case "cancel subtree" `Quick test_cancel_subtree;
          Alcotest.test_case "move and delete" `Quick test_move_and_delete;
          Alcotest.test_case "no-op" `Quick test_noop ] );
      ( "validation",
        [ Alcotest.test_case "malformed" `Quick test_validate_malformed; Alcotest.test_case "review state, cancelled_via" `Quick test_validate_review;
          Alcotest.test_case "W2 after reopen" `Quick test_w2;
          Alcotest.test_case "the host's export state, out of done (22he4gt9)" `Quick test_export_state;
          Alcotest.test_case "the host's value and I11 (g028244k)" `Quick test_hosted;
          Alcotest.test_case "O14: the host's writes, their rights" `Quick test_op_host;
          Alcotest.test_case "O14: the host's edges, every pair" `Quick test_hosted_edges;
          Alcotest.test_case "O15, O16: give up and lift" `Quick test_give_up_lift;
          Alcotest.test_case "an agent's rights (qcx8sb59)" `Quick test_rights;
          Alcotest.test_case "token buckets" `Quick test_rate;
          Alcotest.test_case "a time in seconds, as a timestamp" `Quick test_of_unix_seconds ] );
      ( "events",
        [ Alcotest.test_case "leaf transitions" `Quick test_events;
          Alcotest.test_case "internal transitions" `Quick test_events_internal;
          Alcotest.test_case "close and edit" `Quick test_events_close_edit;
          Alcotest.test_case "what reviewers review against" `Quick test_events_review_changed;
          Alcotest.test_case "ending closes the question" `Quick test_ending_closes_question;
          Alcotest.test_case "questions" `Quick test_questions;
          Alcotest.test_case "mentions" `Quick test_mentions;
          Alcotest.test_case "untrusted text, shown" `Quick test_shown;
          Alcotest.test_case "sizes" `Quick test_sizes ] );
      ( "properties",
        [ Alcotest.test_case "cycle check = brute force" `Quick test_cycle_property;
          Alcotest.test_case "random operations" `Quick test_random_ops ] );
    ]
