(* The model's tables (g028244k, model.md 1.4), one test per row, named by
   it. *)

open Coalesce_core
module N = Coalesce_api.Host_needs

let hd c = Result.get_ok (Hosted.head_of_string (String.make 40 c))
let r n = Result.get_ok (Hosted.round_of_int n)
let line s = Result.get_ok (Hosted.line_of_string s)
let tip ?head ?(copy = false) ahead : N.tip = { head; ahead; copy }
let show = function `Same -> "same" | `Export -> "export" | `Update w -> "update to " ^ (Hosted.to_flat (Hosted.with_work w Hosted.empty)).f_work
let result = Alcotest.testable (fun ppf x -> Format.pp_print_string ppf (show x)) ( = )
let k name expected w ~tip ?forge ?round () = Alcotest.check result name expected (N.compare w ~tip ~forge_branch:forge ~round)

(* Every case of the work, for the rows that apply to any. *)
let given_up = Hosted.Refused { head = Some (hd 'a'); refusal = Given_up (Handle.of_string_exn "ilias") }

let all_cases : Hosted.work list =
  [ Unknown; Nothing_to_push { tip = Some (hd 'a') }; Nothing_to_push { tip = None };
    Waiting { head = hd 'a'; round = None; since = Timestamp.of_string_exn "2026-11-27T12:00:00Z" };
    At_forge { head = hd 'a'; round = Some (r 1) }; Refused { head = Some (hd 'a'); refusal = Ours (line "x") };
    Refused { head = None; refusal = Repositorys (line "y") }; given_up ]

let test_k0 () =
  List.iter (fun t -> k "K-0: given up, any tip" `Same given_up ~tip:t ()) [ tip ~head:(hd 'b') 3; tip 0; tip ~head:(hd 'a') 1 ]

let test_k1 () =
  k "K-1: at the forge, at the tip" `Same (At_forge { head = hd 'a'; round = None }) ~tip:(tip ~head:(hd 'a') 2) ();
  k "K-1: waiting, at the tip" `Same
    (Waiting { head = hd 'a'; round = None; since = Timestamp.of_string_exn "2026-11-27T12:00:00Z" })
    ~tip:(tip ~head:(hd 'a') 2) ();
  k "K-1: refused, at the tip" `Same (Refused { head = Some (hd 'a'); refusal = Ours (line "x") }) ~tip:(tip ~head:(hd 'a') 2) ()

(* K-1 before K-3: at the forge, the tip at its head with nothing over
   the base (the branch merged into it) is the same, not nothing to push. *)
let test_k1_before_k3 () =
  k "K-1 before K-3: merged into the base" `Same (At_forge { head = hd 'a'; round = None }) ~tip:(tip ~head:(hd 'a') 0) ()

let test_k1_round () =
  let at1 = Hosted.At_forge { head = hd 'a'; round = Some (r 1) } in
  k "K-1: a new round with no new commit: recorded for it" (`Update (At_forge { head = hd 'a'; round = Some (r 2) })) at1
    ~tip:(tip ~head:(hd 'a') 2) ~round:(r 2) ();
  k "K-1: its own round: same" `Same at1 ~tip:(tip ~head:(hd 'a') 2) ~round:(r 1) ();
  k "K-1: no round asked (done): same" `Same at1 ~tip:(tip ~head:(hd 'a') 2) ()

let test_k2 () =
  k "K-2: nothing to push, same tip" `Same (Nothing_to_push { tip = Some (hd 'a') }) ~tip:(tip ~head:(hd 'a') 0) ();
  k "K-2: no branch, still none" `Same (Nothing_to_push { tip = None }) ~tip:(tip 0) ()

let test_k3 () =
  (* Any case but a give-up, and but K-1 and K-2's: nothing over the base. *)
  List.iter
    (fun w ->
      if w <> given_up then
        k "K-3: nothing over the base" (`Update (Nothing_to_push { tip = Some (hd 'b') })) w ~tip:(tip ~head:(hd 'b') 0) ())
    all_cases

let test_k4 () =
  k "K-4: unknown, the tip at the forge: adopted for its round"
    (`Update (At_forge { head = hd 'b'; round = Some (r 2) }))
    Unknown ~tip:(tip ~head:(hd 'b') 3) ~forge:(hd 'b') ~round:(r 2) ();
  k "K-4: not when the forge is elsewhere" `Export Unknown ~tip:(tip ~head:(hd 'b') 3) ~forge:(hd 'c') ()

let test_k5 () =
  (* A moved tip, with commits: export, from every case but a give-up. *)
  List.iter (fun w -> if w <> given_up then k "K-5: a moved tip" `Export w ~tip:(tip ~head:(hd 'f') 1) ~forge:(hd 'e') ()) all_cases;
  k "K-5: unknown, no forge branch" `Export Unknown ~tip:(tip ~head:(hd 'b') 1) ()


(* ---------- The task's rows and the slot's (U, W, F, N, R, SH) ---------- *)

let ilias = Handle.of_string_exn "ilias"
let id s = Id.of_string_exn (s ^ String.make (8 - String.length s) '0')
let now = Timestamp.of_string_exn "2026-11-27T12:00:00Z"
let ago m = Timestamp.of_unix_seconds (Timestamp.to_unix_seconds now -. (60. *. m))

let view ?(eff = Eff.Done) ?(round = 0) ?(i = "a") ?(hosted = Hosted.empty) () : Coalesce_api.V1.Task_view.t =
  let state : Task.Stored.t = match eff with Eff.Done -> Done { closure = { at = now; by = ilias }; reason = Plain } | Eff.In_review -> In_review { reason = Plain } | _ -> In_progress in
  {
    task = Task.make ~id:(id i) ~title:"t" ~description:"d" ~owner:ilias ~created_at:now ~created_by:ilias ~state ~round ~hosted ();
    effective_status = eff; readiness = None; leaf = true; prerequisites = []; children = []; dependents = []; etag = "";
  }

let with_work w = Hosted.with_work w Hosted.empty
let told keys h = Hosted.with_told (Hosted.Told.of_list keys) h

let slot ?(sandbox = N.Seen (N.Sandbox_obs.Live { problems = [] })) ?(status = N.Not_asked) ?(root = view ()) ?(members = []) ?(forges = []) () :
    N.slot_observed =
  N.Testing.unchecked_slot ~root ~sandbox ~status
    ~members:(Id.Map.of_list (List.map (fun (v : Coalesce_api.V1.Task_view.t) -> (v.task.id, v)) members))
    ~forges:(Id.Map.of_list (List.map (fun (i, f) -> (id i, f)) forges))
    ()

let obs ?sandbox ?(forge_branch = N.Not_asked) ?(copies_at = N.Not_asked) ?(pr = N.Not_asked) ?(forge = `Answering) ?(has_forge = true) task : N.observed =
  { task; slot = slot ?sandbox (); forge_branch; copies_at; pr; forge; has_forge; now; notice_after = N.push_notice_after }

let show_need : N.need -> string = function
  | Keep_volume -> "keep" | Work_in_sandbox -> "work" | Session _ -> "session" | Compare -> "compare" | Make_sandbox -> "make"
  | Export -> "export" | Push _ -> "push" | Pull_request -> "pr" | Record u -> "record " ^ Hosted.update_name u
  | Say (Pushed _) -> "say pushed" | Say (Push_waiting _) -> "say waiting" | Say (Branch_moved _) -> "say moved" | Say (Branch_gone _) -> "say gone"
  | Say (Lost _) -> "say lost" | Say (Work_lost _) -> "say work lost" | Say (Unsettled_member _) -> "say unsettled" | Say (Stray _) -> "say stray" | Say Strays_more -> "say strays more" | Say (Markless _) -> "say markless"

let check name expected needs = Alcotest.(check (list string)) name expected (List.map show_need needs)
let live = N.Seen (N.Sandbox_obs.Live { problems = [] })
let absent volume = N.Seen (N.Sandbox_obs.Absent { volume })

let test_u () =
  let u = view () in
  check "U-1: unknown, running: compare" [ "compare" ] (N.needs (obs ~sandbox:live u));
  check "U-2: unknown, a kept volume: make, compare" [ "make"; "compare" ] (N.needs (obs ~sandbox:(absent true) u));
  check "U-2: unknown, suspended" [ "make"; "compare" ] (N.needs (obs ~sandbox:(N.Seen (N.Sandbox_obs.Suspended { problems = [] })) u));
  check "U-2: unknown, ended" [ "make"; "compare" ] (N.needs (obs ~sandbox:(N.Seen (N.Sandbox_obs.Ended { problems = [] })) u));
  check "U-3: unknown, no volume: nothing" [] (N.needs (obs ~sandbox:(absent false) u));
  check "U-4: unknown, not known: nothing" [] (N.needs (obs ~sandbox:(N.Not_known "down") u));
  check "no export work: nothing" [] (N.needs (obs ~sandbox:live (view ~eff:Eff.In_progress ())))

let test_w () =
  let w ?(since = now) () = view ~hosted:(with_work (Waiting { head = hd 'a'; round = None; since })) () in
  let at mirror forge = N.Seen { N.mirror; forge } in
  let kept = at true N.Not_there and nowhere = at false N.Not_there in
  check "W-1: in the mirror, the forge answering: push" [ "push" ] (N.needs (obs ~copies_at:kept (w ())));
  (match N.needs (obs ~copies_at:kept ~forge_branch:(N.Seen (Some (hd 'b'))) (w ())) with
  | [ Push h ] -> Alcotest.(check bool) "  at the head waiting" true (h = hd 'a')
  | _ -> Alcotest.fail "  a push");
  check "W-2: overdue: said, with W-1" [ "push"; "say waiting" ] (N.needs (obs ~copies_at:kept (w ~since:(ago 21.) ())));
  check "W-2: said once" [ "push" ]
    (N.needs (obs ~copies_at:kept
       (view ~hosted:(told [ Push_waiting (hd 'a') ] (with_work (Waiting { head = hd 'a'; round = None; since = ago 30. }))) ())));
  check "W-3: the mirror lost it: read, then export" [ "make"; "compare"; "export" ] (N.needs (obs ~copies_at:nowhere (w ())));
  (* W-5: the push landed, its record lost: the forge has it, at its
     branch's tip, under another's push, or merged (wjpjt1p1); recorded,
     no export, in the mirror or not. At its very head and in the mirror:
     pushed again, for its record's link. *)
  let recorded what o =
    match N.needs o with
    | [ Record (Set_work { next = At_forge { head; _ }; _ }) ] -> Alcotest.(check bool) what true (head = hd 'a')
    | l -> check what [ "record at the forge" ] l
  in
  recorded "W-5: not in the mirror, the forge at its head" (obs ~copies_at:(at false N.In_branch) ~forge_branch:(N.Seen (Some (hd 'a'))) (w ()));
  recorded "W-5: the forge past it" (obs ~copies_at:(at false N.In_branch) ~forge_branch:(N.Seen (Some (hd 'b'))) (w ()));
  recorded "W-5: the forge past it, in the mirror too" (obs ~copies_at:(at true N.In_branch) ~forge_branch:(N.Seen (Some (hd 'b'))) (w ()));
  recorded "W-5: merged, the branch gone, no volume" (obs ~sandbox:(absent false) ~copies_at:(at false N.Merged) ~forge_branch:(N.Seen None) (w ()));
  check "  in the mirror, the forge at its very head: pushed again" [ "push" ]
    (N.needs (obs ~copies_at:(at true N.In_branch) ~forge_branch:(N.Seen (Some (hd 'a'))) (w ())));
  check "W-4: the forge waited for" [] (N.needs (obs ~forge:`Waited_for ~copies_at:kept (w ())));
  check "W-4: not known where it is" [] (N.needs (obs ~copies_at:(N.Not_known "fetch failed") (w ())));
  check "W-4: not known, no volume: not lost" [] (N.needs (obs ~sandbox:(absent false) ~copies_at:(N.Not_known "fetch failed") (w ())));
  (* L1, needs' door (W-6): not in the mirror, not at the forge, no
     volume: lost, recorded; a volume there, not read: W-3 reads it. *)
  let gone = obs ~sandbox:(absent false) ~copies_at:nowhere ~forge_branch:(N.Seen None) (w ()) in
  check "W-6: nowhere, no volume: lost, recorded" [ "record set_work" ] (N.needs gone);
  (match N.needs gone with
  | [ Record (Set_work { next = Refused { head = Some h; refusal = Lost }; _ }) ] -> Alcotest.(check bool) "  refused, lost, at its head" true (h = hd 'a')
  | _ -> Alcotest.fail "  refused, lost");
  check "W-6: a volume, not read: W-3 reads it" [ "make"; "compare"; "export" ]
    (N.needs (obs ~sandbox:(absent true) ~copies_at:nowhere ~forge_branch:(N.Seen None) (w ())));
  check "W-6: in the mirror, no volume: pushed" [ "push" ] (N.needs (obs ~sandbox:(absent false) ~copies_at:kept ~forge_branch:(N.Seen None) (w ())));
  (* A merge not known (wjpjt1p1): never lost; pushed or exported as if
     there were none (a task reopened after a squash merge). *)
  check "a merge not known, no volume: nothing" [] (N.needs (obs ~sandbox:(absent false) ~copies_at:(at false N.Merge_not_known) (w ())));
  check "  in the mirror: pushed" [ "push" ] (N.needs (obs ~sandbox:(absent false) ~copies_at:(at true N.Merge_not_known) (w ())));
  check "  a volume: W-3" [ "make"; "compare"; "export" ] (N.needs (obs ~sandbox:(absent true) ~copies_at:(at false N.Merge_not_known) (w ())));
  (* R-2: lost, said once. *)
  let lost = Hosted.Refused { head = Some (hd 'a'); refusal = Lost } in
  check "R-2: lost: said" [ "say work lost" ] (N.needs (obs (view ~hosted:(with_work lost) ())));
  check "R-2: said once" [] (N.needs (obs (view ~hosted:(told [ Work_lost (hd 'a') ] (with_work lost)) ())));
  (* L1, the comparison's door: no branch in the volume read. *)
  let waiting = Hosted.Waiting { head = hd 'a'; round = None; since = now } in
  Alcotest.(check string) "K: waiting, no branch, lost: refused lost" "update to refused"
    (show (N.compare ~lost:true waiting ~tip:(tip 0) ~forge_branch:None ~round:None));
  k "K: waiting, no branch, not lost (the mirror has it): left to W" `Same waiting ~tip:(tip 0) ();
  k "K: lost, no branch: stays" `Same lost ~tip:(tip 0) ();
  k "K-3 needs a branch: one with nothing ahead, nothing to push" (`Update (Nothing_to_push { tip = Some (hd 'b') })) waiting ~tip:(tip ~head:(hd 'b') 0) ()

let test_f () =
  let at ?(eff = Eff.Done) ?(round = 0) ?(rr = None) ?(keys = [ Hosted.Told.Pushed (hd 'a') ]) () =
    view ~eff ~round ~hosted:(told keys (with_work (At_forge { head = hd 'a'; round = rr }))) ()
  in
  check "F-1: pushed, not said: said" [ "say pushed" ] (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen (N.Pr_obs.Open { url = "u"; head = None })) (at ~keys:[] ())));
  check "F-2: at its head, none open: a pull request" [ "pr" ] (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen N.Pr_obs.None_open) (at ())));
  check "F-2: no forge: none" [] (N.needs (obs ~has_forge:false ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen N.Pr_obs.None_open) (at ())));
  (* B3 (coalesce-e8's point 2): closed at this very head, a person's
     decision: not reopened; closed or merged at an older head, new work
     pushed since: a new one, as after each push before. *)
  let change h = { N.Pr_obs.url = "u"; head = Some (hd h) } in
  check "F-2: closed at its head: none" [] (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen (N.Pr_obs.Closed (change 'a'))) (at ())));
  check "F-2: closed at an older head: a new one" [ "pr" ] (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen (N.Pr_obs.Closed (change 'b'))) (at ())));
  check "F-2: merged at an older head: a new one" [ "pr" ] (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen (N.Pr_obs.Merged (change 'b'))) (at ())));
  check "F-2: merged at its head: none" [] (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen (N.Pr_obs.Merged (change 'a'))) (at ())));
  check "F-3: moved by another: said, alone" [ "say moved" ] (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'b'))) ~pr:(N.Seen N.Pr_obs.None_open) (at ~keys:[] ())));
  check "F-3: said once" [] (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'b'))) (at ~keys:[ Branch_moved (hd 'b') ] ())));
  check "F-4: the branch gone, no forge: said" [ "say gone" ] (N.needs (obs ~forge_branch:(N.Seen None) (at ())));
  (* F-4 goes by the pull request read after the branch was seen gone
     (03c21c6, coalesce-e8's point 1): never "not merged" for a merge. *)
  let found forge = N.Seen { N.mirror = false; forge } in
  let gone ?(forge = N.Not_there) pr = N.needs (obs ~forge_branch:(N.Seen None) ~copies_at:(found forge) ~pr (at ())) in
  check "F-4: gone, closed: said" [ "say gone" ] (gone (N.Seen (N.Pr_obs.Closed (change 'a'))));
  check "F-4: gone, none: said" [ "say gone" ] (gone (N.Seen N.Pr_obs.None_open));
  check "F-4: gone, merged at an older head: said" [ "say gone" ] (gone (N.Seen (N.Pr_obs.Merged (change 'b'))));
  check "F-4: gone, still open: nothing yet" [] (gone (N.Seen (N.Pr_obs.Open (change 'a'))));
  check "F-4: gone, not known: nothing yet" [] (gone (N.Not_known "away"));
  check "F-4: gone, merged at a head not read: nothing yet" [] (gone (N.Seen (N.Pr_obs.Merged { url = "u"; head = None })));
  check "F-4: gone, merged at its head: the watch ended" [] (gone ~forge:N.Merged (N.Seen (N.Pr_obs.Merged (change 'a'))));
  (* vysgc915: merged with another's commit on top, the work is merged; at a
     commit the mirror lacks, said, worded with no claim (the exporter's);
     the base not readable, nothing yet. *)
  check "F-4: gone, merged with another's on top: the watch ended" [] (gone ~forge:N.Merged (N.Seen (N.Pr_obs.Merged (change 'b'))));
  check "F-4: gone, in the base, its pull request closed: the watch ended" [] (gone ~forge:N.Merged (N.Seen (N.Pr_obs.Closed (change 'a'))));
  check "F-4: gone, merged at a commit not known here: said" [ "say gone" ] (gone ~forge:N.Merge_not_known (N.Seen (N.Pr_obs.Merged (change 'b'))));
  check "F-4: gone, git can't tell: nothing yet" []
    (N.needs (obs ~forge_branch:(N.Seen None) ~copies_at:(N.Not_known "git") ~pr:(N.Seen (N.Pr_obs.Merged (change 'b'))) (at ())));
  check "merged, its branch still there and moved: nothing" []
    (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'b'))) ~copies_at:(found N.Merged) ~pr:(N.Seen (N.Pr_obs.Merged (change 'b'))) (at ())));
  (* 71mfyedm: the work's head is one another pushed, said so (F-3) and
     then taken in by the agent. That does not end the watch; F-4's does. *)
  let theirs k = at ~keys:[ Pushed (hd 'a'); k ] in
  let taken_in = theirs (Branch_moved (hd 'a')) and gone_said = theirs (Branch_gone (hd 'a')) in
  Alcotest.(check (pair bool bool)) "the watch ended: by F-3's mark, by F-4's" (false, true)
    (N.watch_ended (taken_in ()) ~merged:false, N.watch_ended (gone_said ()) ~merged:false);
  check "  F-3: moved again: said" [ "say moved" ] (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'b'))) (taken_in ())));
  check "  F-4: gone: said" [ "say gone" ] (N.needs (obs ~forge_branch:(N.Seen None) (taken_in ())));
  check "F-5: in review, a round since: compare" [ "compare" ]
    (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen (N.Pr_obs.Open { url = "u"; head = None })) (at ~eff:Eff.In_review ~round:2 ~rr:(Some (r 1)) ())));
  check "F-5: in review, its round: nothing" []
    (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen (N.Pr_obs.Open { url = "u"; head = None })) (at ~eff:Eff.In_review ~round:2 ~rr:(Some (r 2)) ())));
  check "F-6: otherwise: nothing" [] (N.needs (obs ~forge_branch:(N.Not_known "fetch") (at ())));
  (* F-5 on a clean slot, the forge seen at its head (a person's new
     round, no sandbox to compare in): recorded here. *)
  let clean_obs v =
    let o = obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen (N.Pr_obs.Open { url = "u"; head = None })) v in
    let sl = Result.get_ok (Hosted.slot_of_ints ~turn:2 ~compared:(Some 2) ~occupants:(Some { at = 2; tasks = Id.Set.empty })) in
    { o with slot = N.Testing.unchecked ~root:(view ~i:"r" ~hosted:(Hosted.with_slot (Some sl) Hosted.empty) ()) ~sandbox:(N.Seen (N.Sandbox_obs.Absent { volume = false })) o.slot }
  in
  check "F-5: a new round, the slot clean, the forge at its head: recorded" [ "record set_work" ]
    (N.needs (clean_obs (at ~eff:Eff.In_review ~round:2 ~rr:(Some (r 1)) ())));
  (* Merged before its round was recorded (vysgc915): recorded all the same,
     else its review is held for good. Gone and said, it waits on a person. *)
  let merged v = { (clean_obs v) with forge_branch = N.Not_asked; copies_at = found N.Merged } in
  check "F-5: merged, a new round, the slot clean: recorded" [ "record set_work" ] (N.needs (merged (at ~eff:Eff.In_review ~round:2 ~rr:(Some (r 1)) ())));
  check "  its round recorded: nothing" [] (N.needs (merged (at ~eff:Eff.In_review ~round:2 ~rr:(Some (r 2)) ())));
  check "  the slot dirty: compared" [ "compare" ] (N.needs (obs ~copies_at:(found N.Merged) (at ~eff:Eff.In_review ~round:2 ~rr:(Some (r 1)) ())));
  check "  gone and said, not merged: nothing" []
    (N.needs { (clean_obs (at ~eff:Eff.In_review ~round:2 ~rr:(Some (r 1)) ~keys:[ Pushed (hd 'a'); Branch_gone (hd 'a') ] ())) with forge_branch = N.Not_asked });
  check "F-5: the slot dirty: compared instead" [ "compare" ]
    (N.needs (obs ~forge_branch:(N.Seen (Some (hd 'a'))) ~pr:(N.Seen (N.Pr_obs.Open { url = "u"; head = None })) (at ~eff:Eff.In_review ~round:2 ~rr:(Some (r 1)) ())))

let test_n_r () =
  check "N: nothing to push: nothing" [] (N.needs (obs (view ~hosted:(with_work (Nothing_to_push { tip = None })) ())));
  check "R-1: refused: nothing" [] (N.needs (obs (view ~hosted:(with_work (Refused { head = None; refusal = Ours (line "x") })) ())))

let test_sh () =
  let sl turn compared = Result.get_ok (Hosted.slot_of_ints ~turn ~compared:(Some compared) ~occupants:(Some { at = turn; tasks = Id.Set.empty })) in
  let root ?mark () = view ~i:"r" ~hosted:(Hosted.with_slot mark Hosted.empty) () in
  let dirty = root ~mark:(sl 2 1) () and clean = root ~mark:(sl 2 2) () in
  let at i = view ~i ~hosted:(with_work (At_forge { head = hd 'a'; round = None })) () in
  let seen_at = { N.branch = N.Seen (Some (hd 'a')); merged = None; copies = N.Not_asked } in
  let status running = N.Seen { N.tips = Id.Map.empty; turn_running = running } in
  check "SH-1: dirty, running: hold, compare" [ "keep"; "compare" ] (N.slot_needs (slot ~root:dirty ()));
  check "SH-1: dirty, a turn running: hold only" [ "keep" ] (N.slot_needs (slot ~root:dirty ~status:(status true) ()));
  check "SH-1: dirty, no turn: compare" [ "keep"; "compare" ] (N.slot_needs (slot ~root:dirty ~status:(status false) ()));
  check "SH-2: dirty, a kept volume: hold, make, compare" [ "keep"; "make"; "compare" ] (N.slot_needs (slot ~root:dirty ~sandbox:(absent true) ()));
  check "SH-3: dirty, its volume gone: said" [ "say lost" ] (N.slot_needs (slot ~root:dirty ~sandbox:(absent false) ()));
  check "no mark, a sandbox: dirty" [ "keep"; "compare" ] (N.slot_needs (slot ~root:(root ()) ()));
  check "no mark, neither sandbox nor volume: clean" [] (N.slot_needs (slot ~root:(root ()) ~sandbox:(absent false) ()));
  check "SH-4: a member unsettled: hold" [ "keep" ]
    (N.slot_needs (slot ~root:clean ~members:[ view ~i:"m" () ] ~forges:[ ("m", seen_at) ] ()));
  check "SH-4: a member at the forge seen elsewhere: hold" [ "keep" ]
    (N.slot_needs (slot ~root:clean ~members:[ at "m" ] ~forges:[ ("m", { N.branch = N.Seen (Some (hd 'b')); merged = None; copies = N.Not_asked }) ] ()));
  check "SH-5: a forge branch not known: hold" [ "keep" ]
    (N.slot_needs (slot ~root:clean ~members:[ at "m" ] ~forges:[ ("m", { N.branch = N.Not_known "fetch"; merged = None; copies = N.Not_asked }) ] ()));
  check "SH-5: the sandbox not known: hold" [ "keep" ] (N.slot_needs (slot ~root:clean ~sandbox:(N.Not_known "listing") ()));
  (* Held without its member's forge, done and at the forge, which would
     decide nothing (3czxy4ty). *)
  (let views = Id.Map.of_list (List.map (fun (v : Coalesce_api.V1.Task_view.t) -> (v.task.id, v)) [ at "m" ]) in
   let so ~sandbox ~forge = N.slot_of ~markless:N.no_markless ~root:clean ~by_rule:views ~views ~sandbox ~status:N.Not_asked ~forge () in
   List.iter
     (fun (what, sandbox) ->
       check ("SH-5: " ^ what ^ ": no forge read") [ "keep" ] (N.slot_needs (so ~sandbox ~forge:(fun _ -> Alcotest.fail (what ^ ": the forge read")))))
     [ ("the sandbox not known", N.Not_known "another principal's"); ("the sandbox not asked", N.Not_asked) ];
   let read = ref false in
   check "  seen, with a volume: read" [] (N.slot_needs (so ~sandbox:(absent true) ~forge:(fun _ -> read := true; seen_at)));
   Alcotest.(check bool) "  (read)" true !read);
  check "SH-4: an open member at the forge (reopened): hold" [ "keep" ]
    (N.slot_needs
       (slot ~root:clean
          ~members:[ view ~eff:Eff.In_progress ~i:"m" ~hosted:(with_work (At_forge { head = hd 'a'; round = None })) () ]
          ~forges:[ ("m", seen_at) ] ()));
  check "SH-6: settled: nothing" [] (N.slot_needs (slot ~root:clean ~members:[ at "m" ] ~forges:[ ("m", seen_at) ] ()));
  (* vysgc915: its head in the branch, under another's push, or merged. *)
  List.iter
    (fun (what, branch, forge, held) ->
      check ("SH-4: " ^ what) held
        (N.slot_needs
           (slot ~root:clean ~members:[ at "m" ]
              ~forges:[ ("m", { N.branch = N.Seen branch; merged = Some (hd 'b'); copies = N.Seen { N.mirror = false; forge } }) ]
              ())))
    [
      ("another's push on top: let go", Some (hd 'b'), N.In_branch, []);
      ("merged with another's on top: let go", None, N.Merged, []);
      ("merged without it: hold", None, N.Not_there, [ "keep" ]);
      ("a merge not known: hold", None, N.Merge_not_known, [ "keep" ]);
    ];
  check "SH-4: merged at another head: hold" [ "keep" ]
    (N.slot_needs (slot ~root:clean ~members:[ at "m" ] ~forges:[ ("m", { N.branch = N.Seen None; merged = Some (hd 'b'); copies = N.Not_asked }) ] ()));
  check "SH-6: merged: nothing" []
    (N.slot_needs (slot ~root:clean ~members:[ at "m" ] ~forges:[ ("m", { N.branch = N.Seen None; merged = Some (hd 'a'); copies = N.Not_asked }) ] ()))


(* The collection (model 2.3, SH-0): on a collecting mark, never dirty, so
   SH-1 to SH-3 do not fire; the re-read is SH-4 and SH-5. *)
let test_sh0 () =
  let collecting = Option.get (Hosted.slot_collecting (Result.get_ok (Hosted.slot_of_ints ~turn:2 ~compared:(Some 2) ~occupants:(Some { at = 2; tasks = Id.Set.empty })))) in
  let root = view ~i:"r" ~hosted:(Hosted.with_slot (Some collecting) Hosted.empty) () in
  let at = view ~i:"m" ~hosted:(with_work (At_forge { head = hd 'a'; round = None })) () in
  let seen_at = { N.branch = N.Seen (Some (hd 'a')); merged = None; copies = N.Not_asked } in
  let settled ?sandbox ?status () = slot ?sandbox ?status ~root ~members:[ at ] ~forges:[ ("m", seen_at) ] () in
  Alcotest.(check (option int)) "collecting at its turn" (Some 2) (N.collecting_at (settled ()));
  Alcotest.(check bool) "collecting: not dirty" false (N.dirty (settled ()));
  check "SH-0a: settled: nothing, collectable" [] (N.slot_needs (settled ()));
  Alcotest.(check bool) "SH-0a: settled: collectable" true (N.collectable (settled ()));
  check "SH-0a: a member unsettled: hold, given up" [ "keep"; "record not_collected" ]
    (N.slot_needs (slot ~root ~members:[ view ~i:"m" () ] ~forges:[ ("m", seen_at) ] ()));
  check "SH-0a: reopened since: hold, given up" [ "keep"; "record not_collected" ]
    (N.slot_needs (slot ~root ~members:[ { at with effective_status = Eff.In_progress } ] ~forges:[ ("m", seen_at) ] ()));
  check "SH-0a: a fetch not known: the hold alone, not given up" [ "keep" ]
    (N.slot_needs (slot ~root ~members:[ at ] ~forges:[ ("m", { N.branch = N.Not_known "fetch"; merged = None; copies = N.Not_asked }) ] ()));
  Alcotest.(check bool) "SH-0a: a fetch not known: not collectable" false
    (N.collectable (slot ~root ~members:[ at ] ~forges:[ ("m", { N.branch = N.Not_known "fetch"; merged = None; copies = N.Not_asked }) ] ()));
  check "SH-0a: the sandbox not known: the hold alone" [ "keep" ] (N.slot_needs (settled ~sandbox:(N.Not_known "listing") ()));
  check "SH-0b: neither volume nor sandbox: recorded collected, not lost" [ "record collected" ]
    (N.slot_needs (settled ~sandbox:(absent false) ()));
  check "SH-2 never: a kept volume, nothing made" [] (N.slot_needs (settled ~sandbox:(absent true) ()));
  check "SH-1 never: running, no turn: nothing compared" []
    (N.slot_needs (settled ~status:(N.Seen { N.tips = Id.Map.empty; turn_running = false }) ()));
  (* A task's U-2 on it: no sandbox made on a volume about to go. *)
  let o = obs ~sandbox:(absent true) (view ()) in
  check "U-2 while collecting: nothing" [] (N.needs { o with slot = N.Testing.unchecked ~root o.slot });
  let o = obs ~sandbox:live (view ()) in
  check "U-1 while collecting: nothing" [] (N.needs { o with slot = N.Testing.unchecked ~root o.slot });
  (* W-3 while collecting: no export with no sandbox asked. *)
  let o = obs ~copies_at:(N.Seen { N.mirror = false; forge = N.Not_there }) (view ~hosted:(with_work (Waiting { head = hd 'a'; round = None; since = now })) ()) in
  check "W-3 while collecting: nothing" [] (N.needs { o with slot = N.Testing.unchecked ~root o.slot })

(* ---------- The comparison as a whole, and collectable ---------- *)

let test_comparison () =
  let me = ilias and other = Handle.of_string_exn "bob" in
  let sl turn compared = Result.get_ok (Hosted.slot_of_ints ~turn ~compared:(Some compared) ~occupants:(Some { at = turn; tasks = Id.Set.empty })) in
  let root = view ~i:"r" ~hosted:(Hosted.with_slot (Some (sl 3 2)) Hosted.empty) () in
  let member ?(owner = me) ?(work = Hosted.Unknown) i : Coalesce_api.V1.Task_view.t =
    let v = view ~i ~hosted:(with_work work) () in
    { v with task = { v.task with owner } }
  in
  let status ?(running = false) tips = N.Seen { N.tips = Id.Map.of_list (List.map (fun (i, t) -> (id i, t)) tips); turn_running = running } in
  let at_a (v : Coalesce_api.V1.Task_view.t) = (String.sub (Id.to_string v.task.id) 0 1, { N.branch = N.Seen (Some (hd 'a')); merged = None; copies = N.Not_asked }) in
  let run ?(members = []) ?forges st =
    let forges = match forges with Some f -> f | None -> List.map at_a members in
    N.comparison ~me (slot ~root ~members ~forges ~status:st ())
  in
  let mark (c : N.comparison) = match c.mark with `Compared n -> "compared " ^ string_of_int n | `Stays_dirty -> "dirty" in
  let at = Hosted.At_forge { head = hd 'a'; round = None } in
  Alcotest.(check string) "a turn running: nothing, dirty" "dirty" (mark (run ~members:[ member "m" ] (status ~running:true [])));
  Alcotest.(check string) "the status not read: dirty" "dirty" (mark (run ~members:[ member "m" ] N.Not_asked));
  (* A member absent from the status has no branch there: K-3. *)
  let c = run ~members:[ member "m" ] (status []) in
  Alcotest.(check bool) "absent from the status: no branch, nothing to push" true
    (c.updates = [ (id "m", Hosted.Set_work { expected = Unknown; next = Nothing_to_push { tip = None } }) ]);
  (* Its forge branch not known (the repository away; coalesce-e8 on
     B2b-1): judged all the same, with no forge branch. Unknown, commits
     ahead: exported (K-4's adoption does not apply), dirty. *)
  let unknown_forge = [ ("m", { N.branch = N.Not_known "fetch failed"; merged = None; copies = N.Not_known "fetch failed" }) ] in
  let c = run ~members:[ member "m" ] ~forges:unknown_forge (status [ ("m", tip ~head:(hd 'a') 2) ]) in
  Alcotest.(check (triple string int int)) "its forge branch not known: exported, no adoption, dirty" ("dirty", 1, 0)
    (mark c, List.length c.exports, List.length c.updates);
  (* At the forge at the tip read: settled (K-1), clean, whatever the forge. *)
  let c = run ~members:[ member ~work:at "m" ] ~forges:unknown_forge (status [ ("m", tip ~head:(hd 'a') 2) ]) in
  Alcotest.(check (pair string int)) "  at the forge at its tip: compared, nothing to do" ("compared 3", 0) (mark c, List.length c.exports + List.length c.updates);
  (* Waiting at a head with no branch here, the forge not known: L1 shut
     (Same), never lost on a forge not seen. *)
  let waiting = Hosted.Waiting { head = hd 'a'; round = None; since = Timestamp.of_string_exn "2026-11-27T12:00:00Z" } in
  let c = run ~members:[ member ~work:waiting "m" ] ~forges:unknown_forge (status []) in
  Alcotest.(check (pair string int)) "  waiting, no branch here: not lost (L1 wants both seen)" ("compared 3", 0) (mark c, List.length c.exports + List.length c.updates);
  let c = run ~members:[ member "m" ] (status [ ("m", tip ~head:(hd 'a') 2) ]) in
  Alcotest.(check (pair string int)) "own, adopted (K-4): written, clean at the turn read" ("compared 3", 1) (mark c, List.length c.updates);
  let c = run ~members:[ member ~work:at "m" ] (status [ ("m", tip ~head:(hd 'b') 2) ]) in
  Alcotest.(check (pair string int)) "own, moved: exported, dirty" ("dirty", 1) (mark c, List.length c.exports);
  let c = run ~members:[ member ~owner:other ~work:at "m" ] (status [ ("m", tip ~head:(hd 'b') 2) ]) in
  Alcotest.(check (triple string int int)) "another's, moved: unsettled, said, dirty" ("dirty", 0, 1)
    (mark c, List.length c.exports, List.length c.unsettled);
  let c = run ~members:[ member ~owner:other ~work:at "m" ] (status [ ("m", tip ~head:(hd 'a') 2) ]) in
  Alcotest.(check string) "another's, unmoved: clean" "compared 3" (mark c);
  let c = run ~members:[ member ~work:at "m"; { (member "p") with effective_status = Eff.In_progress } ] (status [ ("m", tip ~head:(hd 'a') 2) ]) in
  Alcotest.(check string) "an open member, unknown: not judged" "compared 3" (mark c);
  (* 2a: a member without export work held to the head its value names. *)
  let opened ?(eff = Eff.In_progress) ?owner ?(work = at) i = { (member ?owner ~work i) with effective_status = eff } in
  let to_unknown (c : N.comparison) =
    List.map (fun (_, u) -> match u with Hosted.Set_work { next = Unknown; _ } -> "unknown" | u -> Hosted.update_name u) c.updates
  in
  let c = run ~members:[ opened "p" ] (status [ ("p", tip ~head:(hd 'b') 2) ]) in
  Alcotest.(check (pair string (list string))) "own, open, moved: unknown, clean" ("compared 3", [ "unknown" ]) (mark c, to_unknown c);
  let c = run ~members:[ opened ~eff:Eff.Cancelled "p" ] (status [ ("p", tip ~head:(hd 'b') 2) ]) in
  Alcotest.(check (pair string (list string))) "own, cancelled, moved: unknown, clean" ("compared 3", [ "unknown" ]) (mark c, to_unknown c);
  let c = run ~members:[ opened "p" ] (status [ ("p", tip ~head:(hd 'a') 2) ]) in
  Alcotest.(check (pair string int)) "own, open, unmoved: nothing" ("compared 3", 0) (mark c, List.length c.updates);
  let c = run ~members:[ opened ~work:(Nothing_to_push { tip = Some (hd 'a') }) "p" ] (status [ ("p", tip ~head:(hd 'a') 1) ]) in
  Alcotest.(check (list string)) "own, open, nothing to push, now ahead: unknown" [ "unknown" ] (to_unknown c);
  let c = run ~members:[ opened ~owner:other "p" ] (status [ ("p", tip ~head:(hd 'b') 2) ]) in
  Alcotest.(check (triple string int int)) "another's, open, moved: unsettled, dirty" ("dirty", 0, 1)
    (mark c, List.length c.updates, List.length c.unsettled);
  (* Absent from the status: no branch there, so it left its head. *)
  let c = run ~members:[ opened "p" ] (status []) in
  Alcotest.(check bool) "open, absent from the status: left, unknown" true
    (c.updates = [ (id "p", Hosted.Set_work { expected = at; next = Unknown }) ]);
  List.iter
    (fun (name, work) ->
      let c = run ~members:[ opened ~work "p" ] (status []) in
      Alcotest.(check (pair string int)) ("open, " ^ name ^ ": not held, no tip needed") ("compared 3", 0) (mark c, List.length c.updates))
    [ ("given up", given_up); ("refused at no head", Refused { head = None; refusal = Ours (line "x") }) ];
  let root0 = view ~i:"r" () in
  let m = member ~work:at "m" in
  let c = N.comparison ~me (slot ~root:root0 ~members:[ m ] ~forges:[ at_a m ] ~status:(status [ ("m", tip ~head:(hd 'a') 2) ]) ()) in
  Alcotest.(check string) "no mark yet: compared from 0" "compared 0" (mark c)

(* SH-1's release (7a, H1): when a running sandbox may go. *)
let test_releasable () =
  let me = ilias and other = Handle.of_string_exn "bob" in
  let sl turn compared = Result.get_ok (Hosted.slot_of_ints ~turn ~compared:(Some compared) ~occupants:(Some { at = turn; tasks = Id.Set.empty })) in
  let root t c = view ~i:"r" ~hosted:(Hosted.with_slot (Some (sl t c)) Hosted.empty) () in
  let member ?(owner = me) ?(work = Hosted.Unknown) i : Coalesce_api.V1.Task_view.t =
    let v = view ~i ~hosted:(with_work work) () in
    { v with task = { v.task with owner } }
  in
  let status ?(running = false) tips = N.Seen { N.tips = Id.Map.of_list (List.map (fun (i, t) -> (id i, t)) tips); turn_running = running } in
  let at_a i = (i, { N.branch = N.Seen (Some (hd 'a')); merged = None; copies = N.Not_asked }) in
  let at = Hosted.At_forge { head = hd 'a'; round = None } in
  let rel ?(root = root 3 2) ~members ?forges st =
    let forges = match forges with Some f -> f | None -> List.map (fun (v : Coalesce_api.V1.Task_view.t) -> at_a (String.sub (Id.to_string v.task.id) 0 1)) members in
    let so = slot ~root ~members ~forges ~status:st () in
    N.releasable so (N.comparison ~me so)
  in
  Alcotest.(check bool) "read clean: released" true (rel ~root:(root 3 3) ~members:[ member ~work:at "m" ] (status [ ("m", tip ~head:(hd 'a') 2) ]));
  Alcotest.(check bool) "a turn running: held" false (rel ~root:(root 3 3) ~members:[ member ~work:at "m" ] (status ~running:true []));
  Alcotest.(check bool) "the status not read: held" false (rel ~members:[ member ~work:at "m" ] N.Not_asked);
  Alcotest.(check bool) "marked clean by this comparison: released" true (rel ~members:[ member ~work:at "m" ] (status [ ("m", tip ~head:(hd 'a') 2) ]));
  Alcotest.(check bool) "  with an update written first (K-4): released" true (rel ~members:[ member "m" ] (status [ ("m", tip ~head:(hd 'a') 2) ]));
  Alcotest.(check bool) "an export of its own due (K-5): held" false (rel ~members:[ member ~work:at "m" ] (status [ ("m", tip ~head:(hd 'b') 2) ]));
  (let so = slot ~root:(root 3 2) ~members:[ member ~work:at "m" ] ~forges:[ at_a "m" ] ~status:(status [ ("m", tip ~head:(hd 'b') 2) ]) () in
   Alcotest.(check bool) "  an export the caller won't make: released" true (N.releasable ~due:(fun _ -> false) so (N.comparison ~me so)));
  Alcotest.(check bool) "only another's member unsettled: released" true
    (rel ~members:[ member ~owner:other ~work:at "m" ] (status [ ("m", tip ~head:(hd 'b') 2) ]));
  Alcotest.(check bool) "another's unsettled, and an export of its own: held" false
    (rel ~members:[ member ~owner:other ~work:at "m"; member ~work:at "n" ] (status [ ("m", tip ~head:(hd 'b') 2); ("n", tip ~head:(hd 'c') 2) ]));
  (* A forge branch not known: judged as any other (coalesce-e8 on B2b-1).
     Settled at its tip: released; Unknown with commits: its export due,
     held. *)
  Alcotest.(check bool) "a forge branch not known, settled: released" true
    (rel ~members:[ member ~work:at "m" ] ~forges:[ ("m", { N.branch = N.Not_known "fetch failed"; merged = None; copies = N.Not_asked }) ] (status [ ("m", tip ~head:(hd 'a') 2) ]));
  Alcotest.(check bool) "  Unknown with commits: its export due, held" false
    (rel ~members:[ member "m" ] ~forges:[ ("m", { N.branch = N.Not_known "fetch failed"; merged = None; copies = N.Not_asked }) ] (status [ ("m", tip ~head:(hd 'a') 2) ]));
  (* W1 (seed 39): the markless guard on its own member is not what waits
     on others: held. *)
  let members l = Id.Map.of_list (List.map (fun (v : Coalesce_api.V1.Task_view.t) -> (v.task.id, v)) l) in
  let live = N.Seen (N.Sandbox_obs.Live { problems = [] }) in
  let so = N.Testing.unchecked_slot ~markless:(N.Testing.markless ~maybe:(Id.Set.singleton (id "q")) ~seen:Id.Set.empty) ~root:(root 3 2) ~members:(members [ member "m" ]) ~sandbox:live ~status:(status [])
      ~forges:(Id.Map.of_list [ (id "m", { N.branch = N.Seen None; merged = None; copies = N.Not_asked }) ]) () in
  let c = N.comparison ~me so in
  Alcotest.(check bool) "an own member under the markless guard: something unsettled" true (c.unsettled <> []);
  Alcotest.(check bool) "  not released" false (N.releasable so c);
  (* The sweep's rule (W1): another owner's member left unsettled, read;
     swept again only once something it was read from changed. *)
  let others_m = member ~owner:other ~work:at "m" in
  let read ?(root = root 3 2) ?(m = others_m) ?(forge = N.Seen (Some (hd 'a'))) () =
    N.Testing.unchecked_slot ~root ~members:(members [ m ]) ~sandbox:live ~status:(status [ ("m", tip ~head:(hd 'b') 2) ])
      ~forges:(Id.Map.of_list [ (id "m", { N.branch = forge; merged = None; copies = N.Not_asked }) ]) ()
  in
  let so = read () in
  let lr = N.last_read so (N.comparison ~me so) in
  Alcotest.(check bool) "read: a record" true (lr <> None);
  Alcotest.(check bool) "  nothing changed: not again" false (N.sweep_again so lr);
  Alcotest.(check bool) "  a turn since: again" true (N.sweep_again (read ~root:(root 4 2) ()) lr);
  Alcotest.(check bool) "  its typed work changed: again" true (N.sweep_again (read ~m:(member ~owner:other "m") ()) lr);
  Alcotest.(check bool) "  its forge branch moved: again" true (N.sweep_again (read ~forge:(N.Seen (Some (hd 'c'))) ()) lr);
  Alcotest.(check bool) "  its forge branch not known now: not again" false (N.sweep_again (read ~forge:(N.Not_known "fetch failed") ()) lr);
  Alcotest.(check bool) "  no longer a member: again" true
    (N.sweep_again (N.Testing.unchecked_slot ~root:(root 3 2) ~members:Id.Map.empty ~sandbox:live ~status:(status []) ~forges:Id.Map.empty ()) lr);
  Alcotest.(check bool) "no record: again" true (N.sweep_again so None);
  (* An own member open at the read, done since: judged, so again (the
     deep run's seed 326627177). *)
  let mine_open = { (member "n") with effective_status = Eff.In_progress } in
  let with_n n = N.Testing.unchecked_slot ~root:(root 3 2) ~members:(members [ others_m; n ]) ~sandbox:live ~status:(status [ ("m", tip ~head:(hd 'b') 2) ])
      ~forges:(Id.Map.of_list [ (id "m", { N.branch = N.Seen (Some (hd 'a')); merged = None; copies = N.Not_asked }); (id "n", { N.branch = N.Seen None; merged = None; copies = N.Not_asked }) ]) () in
  let so2 = with_n mine_open in
  let lr2 = N.last_read so2 (N.comparison ~me so2) in
  Alcotest.(check bool) "  an own member open: nothing changed, not again" false (N.sweep_again so2 lr2);
  Alcotest.(check bool) "  then done: again" true (N.sweep_again (with_n (member "n")) lr2);
  (* A member added since the read (a task moved in, an occupant
     recorded): again. *)
  (* A markless guard stands: not released (it says nothing here, and
     lifts); its set changed since the read: again. *)
  let with_markless u = N.Testing.unchecked_slot ~markless:(N.Testing.markless ~maybe:u ~seen:Id.Set.empty) ~root:(root 3 2) ~members:(members [ others_m ]) ~sandbox:live ~status:(status [ ("m", tip ~head:(hd 'b') 2) ])
      ~forges:(Id.Map.of_list [ (id "m", { N.branch = N.Seen (Some (hd 'a')); merged = None; copies = N.Not_asked }) ]) () in
  let su = with_markless (Id.Set.singleton (id "q")) in
  Alcotest.(check bool) "  another's unsettled, a markless guard standing: kept" false (N.releasable su (N.comparison ~me su));
  let s0 = with_markless Id.Set.empty in
  let lr0 = N.last_read s0 (N.comparison ~me s0) in
  Alcotest.(check bool) "  the markless slots changed since the read: again" true (N.sweep_again su lr0);
  Alcotest.(check bool) "  a member added since: again" true
    (N.sweep_again (N.Testing.unchecked_slot ~root:(root 3 2) ~members:(members [ others_m; mine_open; member "p" ]) ~sandbox:live ~status:(status [])
       ~forges:(Id.Map.of_list [ (id "m", { N.branch = N.Seen (Some (hd 'a')); merged = None; copies = N.Not_asked }); (id "n", { N.branch = N.Seen None; merged = None; copies = N.Not_asked }) ]) ()) lr2)

(* A sandbox that is down, started again to be read or not (qvrt4rt7). *)
let test_wakes () =
  let other = Handle.of_string_exn "bob" in
  let sl turn compared = Result.get_ok (Hosted.slot_of_ints ~turn ~compared:(Some compared) ~occupants:(Some { at = turn; tasks = Id.Set.empty })) in
  let m =
    let v = view ~i:"m" ~hosted:(with_work (Hosted.At_forge { head = hd 'a'; round = None })) () in
    { v with task = { v.task with owner = other } }
  in
  let mk ?(branch = hd 'a') ?(status = N.Not_asked) ?(sandbox = N.Seen (N.Sandbox_obs.Ended { problems = [] })) mark =
    N.Testing.unchecked_slot ~root:(view ~i:"r" ~hosted:(Hosted.with_slot (Some mark) Hosted.empty) ()) ~members:(Id.Map.singleton m.task.id m) ~sandbox ~status
      ~forges:(Id.Map.singleton m.task.id { N.branch = N.Seen (Some branch); merged = None; copies = N.Not_asked }) ()
  in
  let clean = mk (sl 3 3) and dirty = mk (sl 3 2) in
  let wakes ?(rows = []) ?(compared = false) ?last s = N.wakes s ~rows ~compared last in
  let check what expected got = Alcotest.(check bool) what expected got in
  check "clean: not" false (wakes clean);
  check "clean, an export: yes" true (wakes ~rows:[ N.Make_sandbox; N.Compare; N.Export ] ~compared:true clean);
  check "clean, a comparison: yes" true (wakes ~rows:[ N.Make_sandbox; N.Compare ] clean);
  check "  made with these values: not" false (wakes ~rows:[ N.Make_sandbox; N.Compare ] ~compared:true clean);
  check "clean, a push from the mirror: not" false (wakes ~rows:[ N.Push (hd 'a') ] clean);
  (* Dirty: by the last verdict, its read having left another's member. *)
  let read = mk ~sandbox:live ~status:(N.Seen { N.tips = Id.Map.singleton (id "m") (tip ~head:(hd 'b') 2); turn_running = false }) (sl 3 2) in
  let seen = N.last_read read (N.comparison ~me:ilias read) in
  check "a record" true (seen <> None);
  let last = { N.at = 3; releasable = true; read = true; seen } in
  check "dirty, no verdict: yes" true (wakes dirty);
  check "dirty, released by a read, nothing changed: not" false (wakes ~last dirty);
  check "  at another turn: yes" true (wakes ~last:{ last with at = 2 } dirty);
  check "  not released: yes" true (wakes ~last:{ last with releasable = false } dirty);
  check "  by no read: yes" true (wakes ~last:{ last with read = false } dirty);
  check "  nothing recorded: yes" true (wakes ~last:{ last with seen = None } dirty);
  check "  the other's branch moved: yes" true (wakes ~last (mk ~branch:(hd 'c') (sl 3 2)));
  (* Collected or reset: nothing that needs the sandbox. *)
  let resetting =
    match Hosted.update ~round:0 ~export_work:false (Hosted.with_slot (Some (sl 3 2)) Hosted.empty) (Resetting { turn = 3 }) with
    | Ok { slot = Some s; _ } -> s
    | _ -> Alcotest.fail "no resetting mark"
  in
  check "being collected: not" false (wakes ~rows:[ N.Export ] (mk (Option.get (Hosted.slot_collecting (sl 3 3)))));
  check "being reset: not, though dirty" false (wakes (mk resetting))

(* C2 of the review of the world change: the sweep's record is what the
   comparison reads; changing any of it makes the sweep again. *)
let test_sweep_inputs () =
  let me = ilias and other = Handle.of_string_exn "bob" in
  let sl turn compared = Result.get_ok (Hosted.slot_of_ints ~turn ~compared:(Some compared) ~occupants:(Some { at = turn; tasks = Id.Set.empty })) in
  let at = Hosted.At_forge { head = hd 'a'; round = None } in
  let member ?(owner = other) ?(work = at) ?pin ?(round = 0) ?(eff = Eff.Done) i : Coalesce_api.V1.Task_view.t =
    let h = Hosted.with_pin pin (with_work work) in
    let v = view ~i ~round ~hosted:h ~eff () in
    { v with task = { v.task with owner } }
  in
  let live = N.Seen (N.Sandbox_obs.Live { problems = [] }) in
  let mk ?(mark = sl 3 2) ?(m = member "m") ?(extra = []) ?(branch = N.Seen (Some (hd 'a'))) ?merged ?(strays = Id.Set.empty) ?(markless = N.no_markless) () =
    let ms = m :: extra in
    N.Testing.unchecked_slot ~strays ~markless ~root:(view ~i:"r" ~hosted:(Hosted.with_slot (Some mark) Hosted.empty) ())
      ~members:(Id.Map.of_list (List.map (fun (v : Coalesce_api.V1.Task_view.t) -> (v.task.id, v)) ms))
      ~sandbox:live ~status:(N.Seen { N.tips = Id.Map.singleton (id "m") (tip ~head:(hd 'b') 2); turn_running = false })
      ~forges:(Id.Map.of_list (List.map (fun (v : Coalesce_api.V1.Task_view.t) -> (v.task.id, { N.branch; merged; copies = N.Not_asked })) ms)) ()
  in
  let base = mk () in
  let lr = N.last_read base (N.comparison ~me base) in
  Alcotest.(check bool) "a record (another's member moved: waits on others)" true (lr <> None);
  Alcotest.(check bool) "nothing changed: not again" false (N.sweep_again base lr);
  List.iter
    (fun (what, so) -> Alcotest.(check bool) (what ^ ": again") true (N.sweep_again so lr))
    [
      ("the mark's turn", mk ~mark:(sl 4 2) ());
      ("the mark compared", mk ~mark:(sl 3 3) ());
      ("a member's owner", mk ~m:(member ~owner:me "m") ());
      ("a member's typed work", mk ~m:(member ~work:Unknown "m") ());
      ("a member's pin", mk ~m:(member ~pin:(id "z") "m") ());
      ("a member's round", mk ~m:(member ~round:2 "m") ());
      ("a member's status", mk ~m:(member ~eff:Eff.In_progress "m") ());
      ("a member's forge branch", mk ~branch:(N.Seen (Some (hd 'c'))) ());
      ("a member merged", mk ~merged:(hd 'a') ());
      ("a member added", mk ~extra:[ member "n" ] ());
      ("the strays", mk ~strays:(Id.Set.singleton (id "s")) ());
      ("the markless slots", mk ~markless:(N.Testing.markless ~maybe:(Id.Set.singleton (id "q")) ~seen:Id.Set.empty) ());
    ];
  Alcotest.(check bool) "a forge branch not known now: not again" false (N.sweep_again (mk ~branch:(N.Not_known "fetch failed") ()) lr)

let test_collectable () =
  let sl turn compared = Result.get_ok (Hosted.slot_of_ints ~turn ~compared:(Some compared) ~occupants:(Some { at = turn; tasks = Id.Set.empty })) in
  let clean = view ~i:"r" ~hosted:(Hosted.with_slot (Some (sl 2 2)) Hosted.empty) () in
  let at = view ~i:"m" ~hosted:(with_work (At_forge { head = hd 'a'; round = None })) () in
  let seen_at = { N.branch = N.Seen (Some (hd 'a')); merged = None; copies = N.Not_asked } in
  Alcotest.(check bool) "clean, settled: collectable" true (N.collectable (slot ~root:clean ~members:[ at ] ~forges:[ ("m", seen_at) ] ()));
  Alcotest.(check bool) "dirty: not" false
    (N.collectable (slot ~root:(view ~i:"r" ~hosted:(Hosted.with_slot (Some (sl 3 2)) Hosted.empty) ()) ~members:[ at ] ~forges:[ ("m", seen_at) ] ()));
  Alcotest.(check bool) "a member unsettled: not" false
    (N.collectable (slot ~root:clean ~members:[ view ~i:"m" () ] ~forges:[ ("m", seen_at) ] ()));
  Alcotest.(check bool) "not known: not" false
    (N.collectable (slot ~root:clean ~members:[ at ] ~forges:[ ("m", { N.branch = N.Not_known "x"; merged = None; copies = N.Not_asked }) ] ()));
  (* 7b2: a sandbox made for a ready task (its Turn first, A11), compared
     clean before its first prompt (an empty volume, nothing recorded):
     its open member holds it (SH-4: no export work, never settled), so
     it is not collected and made again in a loop. *)
  let ready = view ~i:"m" ~eff:Eff.In_progress () in
  Alcotest.(check bool) "a ready task's fresh sandbox, compared clean: not" false
    (N.collectable (slot ~root:clean ~members:[ ready ] ~forges:[ ("m", { N.branch = N.Seen None; merged = None; copies = N.Not_asked }) ] ()))

(* The occupants (model 1.2, 1.3): recorded by every comparison that read
   the status with no turn running, the slot clean or not; members made by
   [slot_of] from the rule, the mark and the status. *)
let test_occupants () =
  let me = ilias and other = Handle.of_string_exn "bob" in
  let sl turn compared = Result.get_ok (Hosted.slot_of_ints ~turn ~compared:(Some compared) ~occupants:(Some { at = turn; tasks = Id.Set.empty })) in
  let root = view ~i:"r" ~eff:Eff.In_progress ~hosted:(Hosted.with_slot (Some (sl 3 2)) Hosted.empty) () in
  let views l = Id.Map.of_list (List.map (fun (v : Coalesce_api.V1.Task_view.t) -> (v.task.id, v)) l) in
  let tips l = N.Seen { N.tips = Id.Map.of_list (List.map (fun (i, t) -> (id i, t)) l); turn_running = false } in
  let seen_a _ = { N.branch = N.Seen (Some (hd 'a')); merged = None; copies = N.Not_asked } in
  let theirs = let v = view ~i:"c" () in { v with task = { v.task with owner = other } } in
  let sh = N.slot_of ~markless:N.no_markless ~root ~views:(views [ root; theirs ]) ~sandbox:(N.Seen (N.Sandbox_obs.Live { problems = [] })) ~forge:seen_a in
  (* Another owner's task, not a member by the rule, with commits in the
     volume: a member through the status, unsettled, and recorded. *)
  let so = sh ~by_rule:(views [ root ]) ~status:(tips [ ("c", tip ~head:(hd 'b') 2); ("e", tip ~head:(hd 'e') 0) ]) () in
  Alcotest.(check bool) "the status's occupant: a member" true (Id.Map.mem (id "c") so.members);
  Alcotest.(check bool) "a branch with nothing ahead: not one" false (Id.Map.mem (id "e") so.members);
  let c = N.comparison ~me so in
  Alcotest.(check bool) "recorded on a slot that stays dirty" true
    (c.mark = `Stays_dirty && (match c.occupants with Some (3, o) -> Id.Set.equal o (Id.Set.singleton (id "c")) | _ -> false));
  Alcotest.(check bool) "a turn running: nothing recorded" true
    ((N.comparison ~me (sh ~by_rule:(views [ root ]) ~status:(N.Seen { N.tips = Id.Map.empty; turn_running = true }) ())).occupants = None);
  (* Recorded on the mark, read back as a member, the sandbox down: it
     holds the volume (SH-4) on a clean mark. *)
  let marked =
    Hosted.with_slot (Some (Result.get_ok (Hosted.slot_of_ints ~turn:3 ~compared:(Some 3) ~occupants:(Some { at = 3; tasks = Id.Set.of_list [ id "c"; id "z" ] })))) Hosted.empty
  in
  let root' = { root with task = { root.task with hosted = marked } } in
  (* The root itself left out of the members: open, it would hold the
     volume by itself. *)
  let so = N.slot_of ~markless:N.no_markless ~root:root' ~by_rule:Id.Map.empty ~views:(views [ root'; theirs ]) ~sandbox:(N.Seen (N.Sandbox_obs.Absent { volume = true })) ~status:N.Not_asked ~forge:seen_a () in
  Alcotest.(check bool) "the mark's occupant: a member" true (Id.Map.mem (id "c") so.members);
  Alcotest.(check bool) "a deleted occupant: dropped" false (Id.Map.mem (id "z") so.members);
  Alcotest.(check bool) "unsettled: the volume held" false (N.collectable so);
  Alcotest.(check bool) "settled: collectable" true
    (N.collectable (N.Testing.unchecked so ~members:(Id.Map.map (fun (v : Coalesce_api.V1.Task_view.t) -> if Id.equal v.task.id (id "c") then { v with task = { v.task with hosted = with_work (At_forge { head = hd 'a'; round = None }) } } else v) so.members)));
  (* No mark, occupants recorded: dirty, compared again (SH-2). *)
  let never = Hosted.with_slot (Some (Result.get_ok (Hosted.slot_of_ints ~turn:0 ~compared:None ~occupants:(Some { at = 0; tasks = Id.Set.empty })))) Hosted.empty in
  let root'' = { root with task = { root.task with hosted = never } } in
  let so = N.slot_of ~markless:N.no_markless ~root:root'' ~by_rule:(views [ root'' ]) ~views:(views [ root'' ]) ~sandbox:(N.Seen (N.Sandbox_obs.Absent { volume = true })) ~status:N.Not_asked ~forge:seen_a () in
  Alcotest.(check bool) "never compared, occupants recorded: dirty" true (N.dirty so);
  Alcotest.(check bool) "  made and compared (SH-2)" true (List.mem N.Compare (N.slot_needs so) && List.mem N.Make_sandbox (N.slot_needs so))

(* Commit 3 (plan notes 7d60cd0f, 62b43fa6, 4cd23d2d): occupancy over the
   tree, the pins from the marks; since S2 (kx0m7ttm), strays in place of
   the held occupants. *)
let test_occupancy () =
  let me = ilias and other = Handle.of_string_exn "bob" in
  let mark ?(compared = true) occ =
    let tasks = Id.Set.of_list (List.map id occ) in
    Hosted.with_slot (Some (Result.get_ok (Hosted.slot_of_ints ~turn:2 ~compared:(if compared then Some 2 else None) ~occupants:(Some { at = 2; tasks })))) Hosted.empty
  in
  let root i hosted = view ~i ~eff:Eff.In_progress ~hosted () in
  let task ?pin ?(owner = me) ?(work = Hosted.Unknown) i =
    let v = view ~i ~hosted:(Hosted.with_pin (Option.map id pin) (with_work work)) () in
    { v with task = { v.task with owner } }
  in
  let views l = Id.Map.of_list (List.map (fun (v : Coalesce_api.V1.Task_view.t) -> (v.task.id, v)) l) in
  let tips l = N.Seen { N.tips = Id.Map.of_list (List.map (fun (i, t) -> (id i, t)) l); turn_running = false } in
  let seen_none _ = { N.branch = N.Seen None; merged = None; copies = N.Not_asked } in
  let live = N.Seen (N.Sandbox_obs.Live { problems = [] }) in
  let slot ?(markless = N.no_markless) ~root ~by_rule ~all status = N.slot_of ~markless ~root ~by_rule:(views by_rule) ~views:(views all) ~sandbox:live ~status ~forge:seen_none () in
  (* P3: C under R2 by the rule, unpinned, recorded on R1's mark: R1's. *)
  let c = task "c" in
  let r1 = root "r1" (mark [ "c" ]) and r2 = root "r2" Hosted.empty in
  let all = [ r1; r2; c ] in
  let s2 = slot ~root:r2 ~by_rule:[ c ] ~all (tips []) in
  Alcotest.(check bool) "recorded on another mark: not this slot's by the rule" false (Id.Map.mem (id "c") s2.members);
  Alcotest.(check bool) "  so not judged here (no K-3)" true ((N.comparison ~me s2).updates = []);
  let s1 = slot ~root:r1 ~by_rule:[] ~all (tips [ ("c", tip ~head:(hd 'c') 1) ]) in
  Alcotest.(check bool) "  that slot's member, judged there" true (Id.Map.mem (id "c") s1.members && not (Id.Set.mem (id "c") s1.strays));
  (* Two volumes, no pin (S2): its rule's root's member, judged there; in
     the other volume a stray, said on that root, the volume kept (SH-4);
     an unpinned task's, so the slot kept dirty and its sandbox running,
     read again each pass (its other volume collected, it becomes this
     slot's member by the mark alone). *)
  let r2' = root "r2" (mark [ "c" ]) in
  let all2 = [ r1; r2'; c ] in
  let s = slot ~root:r2' ~by_rule:[ c ] ~all:all2 (tips [ ("c", tip ~head:(hd 'c') 1) ]) in
  Alcotest.(check bool) "two marks: its rule's root's member, no stray" true (Id.Map.mem (id "c") s.members && Id.Set.is_empty s.strays);
  let s = slot ~root:r1 ~by_rule:[] ~all:all2 (tips [ ("c", tip ~head:(hd 'c') 1) ]) in
  let cmp = N.comparison ~me s in
  Alcotest.(check bool) "  in the other: a stray, not a member" true (Id.Set.mem (id "c") s.strays && not (Id.Map.mem (id "c") s.members));
  Alcotest.(check bool) "  said on the root, the slot dirty (unpinned)" true
    (List.mem (id "r1", N.Stray (id "c")) cmp.unsettled && cmp.mark = `Stays_dirty && List.mem (id "r1", N.Stray (id "c")) (N.to_say s cmp));
  (* Read dirty (a turn made it), it stays so: not released. *)
  let r1d = root "r1" (mark ~compared:false [ "c" ]) in
  let sd = slot ~root:r1d ~by_rule:[] ~all:[ r1d; r2'; c ] (tips [ ("c", tip ~head:(hd 'c') 1) ]) in
  Alcotest.(check bool) "  read dirty: not releasable (unpinned)" false (N.releasable sd (N.comparison ~me sd));
  let kept = N.Testing.unchecked ~sandbox:(N.Seen (N.Sandbox_obs.Absent { volume = true })) ~status:N.Not_asked s in
  Alcotest.(check bool) "  the volume kept (SH-4)" false (N.collectable kept);
  (* R4: pinned elsewhere, commits here: a stray; nothing ahead: nothing. *)
  let p = task ~pin:"r1" ~owner:other "p" in
  let s = slot ~root:r2 ~by_rule:[] ~all:[ r1; r2; p ] (tips [ ("p", tip ~head:(hd 'f') 2) ]) in
  Alcotest.(check bool) "pinned elsewhere, commits here: a stray, whoever owns it" true (Id.Set.mem (id "p") s.strays && not (Id.Map.mem (id "p") s.members));
  let s = slot ~root:r2 ~by_rule:[] ~all:[ r1; r2; p ] (tips [ ("p", tip ~head:(hd 'f') 0) ]) in
  Alcotest.(check bool) "pinned elsewhere, nothing ahead: nothing" true ((not (Id.Map.mem (id "p") s.members)) && Id.Set.is_empty s.strays);
  (* Taken back on a read that no longer finds it; told again past the
     cap as [Strays_more]. *)
  let told keys v = { v with Coalesce_api.V1.Task_view.task = { v.Coalesce_api.V1.Task_view.task with hosted = Hosted.with_told (List.fold_left (fun t k -> Hosted.Told.add k t) Hosted.Told.empty keys) v.task.hosted } } in
  let r2_told = told [ Stray (id "p"); Strays_more ] r2 in
  let s = slot ~root:r2_told ~by_rule:[] ~all:[ r1; r2_told; p ] (tips []) in
  Alcotest.(check (list string)) "gone: its mark and the more one taken back" [ "remove_told"; "remove_told" ]
    (List.map (fun (_, u) -> Hosted.update_name u) (N.comparison ~me s).updates);
  let names = List.init 17 (fun i -> Printf.sprintf "q%07d" i) in
  let many = List.map (fun n -> task ~pin:"r1" n) names in
  let r2m = root "r2" (mark names) in
  let s = slot ~root:r2m ~by_rule:[] ~all:(r1 :: r2m :: many) (tips (List.init 17 (fun i -> (Printf.sprintf "q%07d" i, tip ~head:(hd 'f') 1)))) in
  let said = (N.comparison ~me s).unsettled in
  Alcotest.(check (pair int bool)) "seventeen: fifteen told one by one, and the more one" (Hosted.Told.strays_max - 1, true)
    (List.length (List.filter (function _, N.Stray _ -> true | _ -> false) said), List.mem (id "r2", N.Strays_more) said);
  (* S1 (kx0m7ttm): a copy of its pushed work there, commits ahead and
     all: no occupant, not held, not a member, not recorded. *)
  let s = slot ~root:r2 ~by_rule:[] ~all:[ r1; r2; p ] (tips [ ("p", tip ~head:(hd 'f') ~copy:true 2) ]) in
  Alcotest.(check bool) "pinned elsewhere, a copy here: no stray, not a member" true
    ((not (Id.Set.mem (id "p") s.strays)) && not (Id.Map.mem (id "p") s.members));
  Alcotest.(check bool) "  not recorded as an occupant" true
    (match (N.comparison ~me s).occupants with Some (_, o) -> not (Id.Set.mem (id "p") o) | None -> false);
  (* The ref a copy is read against: by its typed work, pinned elsewhere. *)
  let since = Timestamp.of_string_exn "2026-11-27T12:00:00Z" in
  let show = function Some N.Pending -> "pending" | Some N.Pushed -> "pushed" | None -> "none" in
  let ref_of name expected ~root v = Alcotest.(check string) name expected (show (N.copy_ref ~root:(id root) v)) in
  ref_of "copy ref: at the forge, pinned elsewhere" "pushed" ~root:"r2" (task ~pin:"r1" ~work:(At_forge { head = hd 'f'; round = None }) "p");
  ref_of "  waiting: the pending ref" "pending" ~root:"r2" (task ~pin:"r1" ~work:(Waiting { head = hd 'f'; round = Some (r 1); since }) "p");
  ref_of "  unpinned: none (occupancy places it)" "none" ~root:"r2" (task ~work:(At_forge { head = hd 'f'; round = Some (r 1) }) "p");
  ref_of "  in its pin: none" "none" ~root:"r1" (task ~pin:"r1" ~work:(At_forge { head = hd 'f'; round = None }) "p");
  ref_of "  nothing pushed: none" "none" ~root:"r2" (task ~pin:"r1" ~work:(Nothing_to_push { tip = Some (hd 'f') }) "p");
  ref_of "  refused: none" "none" ~root:"r2" (task ~pin:"r1" ~work:(Refused { head = Some (hd 'f'); refusal = Ours (line "x") }) "p");
  (* (b): one mark, a pin; two, none; pinned or another's, none. *)
  let pins vs = List.map (fun (i, u) -> (Id.to_string i, Hosted.update_name u)) (N.pins ~me (views vs)) in
  Alcotest.(check (list (pair string string))) "pins: one mark" [ (Id.to_string (id "c"), "set_pin") ] (pins all);
  Alcotest.(check (list (pair string string))) "pins: two marks, none" [] (pins all2);
  Alcotest.(check (list (pair string string))) "pins: pinned, none" [] (pins [ r1; task ~pin:"r2" "c" ]);
  Alcotest.(check (list (pair string string))) "pins: another's, none" [] (pins [ r1; task ~owner:other "c" ]);
  (* Markless (the A-row's check): no mark beside a volume, maybe or seen. *)
  let markless_of sb hosted = N.markless [ N.slot_of ~markless:N.no_markless ~root:(root "r" hosted) ~by_rule:Id.Map.empty ~views:Id.Map.empty ~sandbox:sb ~status:N.Not_asked ~forge:seen_none () ] in
  let is_maybe sb h = Id.Set.mem (id "r") (markless_of sb h).maybe and is_seen sb h = Id.Set.mem (id "r") (markless_of sb h).seen in
  let kept = N.Seen (N.Sandbox_obs.Absent { volume = true }) in
  Alcotest.(check (pair bool bool)) "a volume, no mark: maybe and seen" (true, true) (is_maybe kept Hosted.empty, is_seen kept Hosted.empty);
  Alcotest.(check (pair bool bool)) "the listing failed, no mark: maybe, not seen" (true, false)
    (is_maybe (N.Not_known "listing failed") Hosted.empty, is_seen (N.Not_known "listing failed") Hosted.empty);
  Alcotest.(check (pair bool bool)) "occupants recorded, never compared: neither" (false, false)
    (is_maybe kept (mark ~compared:false []), is_seen kept (mark ~compared:false []));
  let fresh = Hosted.with_slot (Some (Result.get_ok (Hosted.slot_of_ints ~turn:1 ~compared:None ~occupants:None))) Hosted.empty in
  Alcotest.(check bool) "a fresh slot's first turn, nothing recorded: not markless" false (is_maybe (N.Seen (N.Sandbox_obs.Live { problems = [] })) fresh);
  (* A mark on a task with no volume (its volume gone, or a mark left on
     a task that moved): clean, nothing; dirty, the volume said lost. *)
  let clean_mark = Hosted.with_slot (Some (Result.get_ok (Hosted.slot_of_ints ~turn:1 ~compared:(Some 1) ~occupants:(Some { at = 1; tasks = Id.Set.empty })))) Hosted.empty in
  let none_sb = N.Seen (N.Sandbox_obs.Absent { volume = false }) in
  let lone h = N.slot_of ~markless:N.no_markless ~root:(root "r" h) ~by_rule:Id.Map.empty ~views:Id.Map.empty ~sandbox:none_sb ~status:N.Not_asked ~forge:seen_none () in
  Alcotest.(check bool) "a clean mark, no volume: nothing" true (N.slot_needs (lone clean_mark) = [] && Id.Set.is_empty (N.markless [ lone clean_mark ]).maybe);
  Alcotest.(check bool) "  dirty: the volume said lost (SH-3)" true
    (List.exists (function N.Say (N.Lost _) -> true | _ -> false) (N.slot_needs (lone fresh)));
  Alcotest.(check (pair bool bool)) "no volume, no sandbox: neither" (false, false)
    (is_maybe (N.Seen (N.Sandbox_obs.Absent { volume = false })) Hosted.empty, is_seen (N.Seen (N.Sandbox_obs.Absent { volume = false })) Hosted.empty);
  Alcotest.(check bool) "first prompt, unpinned, on no mark: go" true (N.first_prompt ~views:Id.Map.empty c = `Go);
  Alcotest.(check bool) "  pinned: nothing to write" true (N.first_prompt ~views:Id.Map.empty (task ~pin:"r2" "c") = `Pinned);
  Alcotest.(check bool) "  recorded on one mark: pinned there first" true (N.first_prompt ~views:(views all) c = `Pin (id "r1"));
  Alcotest.(check bool) "  on two: its root by the rule (S2)" true (N.first_prompt ~views:(views all2) c = `Go);
  (* R2, the markless guard: K-3 held for an unpinned unknown member with
     no branch here; said only when the markless volume was seen. *)
  let maybe = N.Testing.markless ~maybe:(Id.Set.singleton (id "r1")) ~seen:Id.Set.empty in
  let seen = N.Testing.markless ~maybe:Id.Set.empty ~seen:(Id.Set.singleton (id "r1")) in
  let markless_entry = List.exists (function _, N.Markless _ -> true | _ -> false) in
  let d = task "d" in
  let s = slot ~markless:maybe ~root:r2 ~by_rule:[ d ] ~all:[ r2; d ] (tips []) in
  let cmp = N.comparison ~me s in
  Alcotest.(check bool) "maybe markless: no K-3, held, dirty" true (cmp.updates = [] && cmp.mark = `Stays_dirty && markless_entry cmp.unsettled);
  Alcotest.(check bool) "  said: nothing" false (markless_entry (N.to_say s cmp));
  let s = slot ~markless:seen ~root:r2 ~by_rule:[ d ] ~all:[ r2; d ] (tips []) in
  let cmp = N.comparison ~me s in
  Alcotest.(check bool) "seen markless: no K-3, held, dirty" true (cmp.updates = [] && cmp.mark = `Stays_dirty && markless_entry cmp.unsettled);
  Alcotest.(check bool) "  said" true (markless_entry (N.to_say s cmp));
  let s = slot ~markless:seen ~root:r2 ~by_rule:[ task ~pin:"r2" "d" ] ~all:[ r2; task ~pin:"r2" "d" ] (tips []) in
  Alcotest.(check int) "  pinned: K-3" 1 (List.length (N.comparison ~me s).updates);
  let s = slot ~root:r2 ~by_rule:[ d ] ~all:[ r2; d ] (tips []) in
  Alcotest.(check int) "  nothing markless: K-3" 1 (List.length (N.comparison ~me s).updates);
  (* Another's member: outside this host's guard, judged, unsettled. *)
  let d' = task ~owner:other "d" in
  let cmp = N.comparison ~me (slot ~markless:seen ~root:r2 ~by_rule:[ d' ] ~all:[ r2; d' ] (tips [])) in
  Alcotest.(check bool) "  another's: not held here, unsettled" true
    (List.exists (function _, N.Unsettled_member _ -> true | _ -> false) cmp.unsettled && not (markless_entry cmp.unsettled));
  (* R1 of the review of ae05112: one list, two readers. Another's
     unsettled member, told or not, is in the comparison's list and waits
     on others (released, the sweep's record kept); told, it leaves only
     what is left to say. *)
  let others ~told =
    let v = task ~owner:other "d" in
    let h = if told then Hosted.with_told (Hosted.Told.add (Unsettled_member None) Hosted.Told.empty) v.task.hosted else v.task.hosted in
    let v = { v with task = { v.task with hosted = h } } in
    slot ~root:r2 ~by_rule:[ v ] ~all:[ r2; v ] (tips [])
  in
  List.iter
    (fun told ->
      let s = others ~told in
      let cmp = N.comparison ~me s in
      let name = if told then "told" else "not told" in
      Alcotest.(check bool) (name ^ ": in the list") true (List.exists (function _, N.Unsettled_member _ -> true | _ -> false) cmp.unsettled);
      Alcotest.(check int) (name ^ ": left to say") (if told then 0 else 1) (List.length (N.to_say s cmp));
      Alcotest.(check bool) (name ^ ": releasable") true (N.releasable s cmp);
      Alcotest.(check bool) (name ^ ": the sweep's record kept") true (N.last_read s cmp <> None))
    [ false; true ];
  (* A stray holds the volume, not the sandbox (S2): said once its mark
     records it, released, no sweep record (nothing waits on others). *)
  let r2p = root "r2" (mark [ "p" ]) in
  let s = slot ~root:r2p ~by_rule:[] ~all:[ r1; r2p; p ] (tips [ ("p", tip ~head:(hd 'f') 2) ]) in
  let cmp = N.comparison ~me s in
  Alcotest.(check bool) "a stray: said, releasable, no record" true
    (cmp.unsettled = [ (id "r2", N.Stray (id "p")) ] && N.releasable s cmp && N.last_read s cmp = None)

let () =
  Alcotest.run "coalesce.model"
    [
      ( "compare",
        [ Alcotest.test_case "K-0" `Quick test_k0; Alcotest.test_case "K-1" `Quick test_k1;
          Alcotest.test_case "K-1: a new round with no new commit" `Quick test_k1_round;
          Alcotest.test_case "K-1 before K-3" `Quick test_k1_before_k3;
          Alcotest.test_case "K-2" `Quick test_k2; Alcotest.test_case "K-3" `Quick test_k3;
          Alcotest.test_case "K-4" `Quick test_k4; Alcotest.test_case "K-5" `Quick test_k5 ] );
      ( "needs",
        [ Alcotest.test_case "U rows" `Quick test_u; Alcotest.test_case "W rows" `Quick test_w;
          Alcotest.test_case "F rows" `Quick test_f; Alcotest.test_case "N and R rows" `Quick test_n_r ] );
      ("slot_needs", [ Alcotest.test_case "SH rows" `Quick test_sh; Alcotest.test_case "SH-0: the collection" `Quick test_sh0 ]);
      ( "comparison",
        [ Alcotest.test_case "the comparison as a whole" `Quick test_comparison;
          Alcotest.test_case "releasable (7a)" `Quick test_releasable;
          Alcotest.test_case "a sandbox that is down, started again" `Quick test_wakes;
          Alcotest.test_case "the sweep's record: what the comparison reads (C2)" `Quick test_sweep_inputs;
          Alcotest.test_case "collectable" `Quick test_collectable;
          Alcotest.test_case "the occupants" `Quick test_occupants;
          Alcotest.test_case "occupancy, strays, pins" `Quick test_occupancy ] );
    ]
