open Coalesce_core
open Coalesce_format
open Coalesce_store

let h = Handle.of_string_exn
let ilias = h "ilias"
let bob = h "bob"
let id = Id.of_string_exn
let now = Timestamp.of_string_exn "2026-11-11T12:00:00Z"
let ctx ?(actor = ilias) () = { Op.actor; now; is_member = (fun _ -> true); kind = Human }
let mgr = ref None
let get_mgr () = Option.get !mgr

let rec rm_rf path =
  match Sys.is_directory path with
  | true ->
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Sys.rmdir path
  | false -> Sys.remove path
  | exception Sys_error _ -> ()

(* The coalesce executable, run by pre-receive hooks (see dune). *)
let coalesce_exe () =
  match Sys.getenv_opt "COALESCE_EXE" with
  | Some e when Filename.is_relative e -> Filename.concat (Sys.getcwd ()) e
  | Some e -> e
  | None -> Alcotest.fail "COALESCE_EXE is not set"

(* The repository of each store a test made (Store does not hand it out:
   its branch is the store's). *)
let gits : (Store.t * Git.t) list ref = ref []

let store_git store = List.assq store !gits

(* Another handle on the same store, as a second server process would
   have. *)
let reopen store =
  let g = store_git store in
  let s = Store.open_ ~sizes:Sizes.default ~principals:Store.anyone g ~branch:"coalesce" in
  gits := (s, g) :: !gits;
  s

let with_store ?hook_exe f =
  let dir = Filename.temp_dir "coalesce-test" "" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let git_dir = Filename.concat dir "store.git" in
      let store =
        Store.init ?hook_exe ~sizes:Sizes.default ~principals:Store.anyone (get_mgr ()) ~git_dir ~branch:"coalesce"
          { Project_file.id = "demo"; name = "Demo"; repository = None; reviewers = []; max_artifacts = None } ~actor:ilias
      in
      gits := (store, Git.v (get_mgr ()) ~git_dir) :: !gits;
      f store)

let ok = function
  | Ok x -> x
  | Error e -> Alcotest.failf "unexpected error: %a" Store.pp_error e

let apply ?actor ?if_match store op = ok (Store.apply store ~ctx:(ctx ?actor ()) ?if_match op)

let create ?parent ?(deps = []) ?owner store i title =
  apply store
    (Op.Create
       {
         id = id i;
         task =
           Op.create ~title ~description:("About " ^ title) ?owner ?parent:(Option.map id parent)
             ~depends_on:(Id.Set.of_list (List.map id deps)) ();
       })

let head store = (Store.snapshot store).commit
let names (r : Store.revision option) =
  match r with
  | None -> []
  | Some r -> List.sort compare (List.map (fun (e : Event.t) -> Event.kind_name e.kind) r.events)

let git_out store args =
  let code, out = Git.For_tests.call (store_git store) ~ok:[ 0; 1; 128 ] args in
  if code <> 0 then "" else String.trim out

(* ---------- Tests ---------- *)

let test_init () =
  with_store @@ fun store ->
  let snap = Store.snapshot store in
  Alcotest.(check string) "project" "demo" snap.project.id;
  Alcotest.(check int) "empty" 0 (State.size snap.state);
  Alcotest.(check (list string)) "no problems" [] (Store.problems snap);
  Alcotest.(check string) "message" "init: demo" (git_out store [ "log"; "-1"; "--format=%s"; (head store :> string) ])

let test_ops_and_reload () =
  with_store @@ fun store ->
  let c0 = head store in
  let _, r = create store "aaaaaaaa" "First" in
  Alcotest.(check (list string)) "create own task: no events" [] (names r);
  let _ = create store "bbbbbbbb" "Second" ~deps:[ "aaaaaaaa" ] ~owner:bob in
  let _ = create store "pppppppp" "Parent" in
  let _ = create store "cccccccc" "Child" ~parent:"pppppppp" in
  let _, r = apply store (Op.Complete { task = id "aaaaaaaa"; force = false; reason = None }) in
  Alcotest.(check (list string)) "complete events" [ "prereq_done"; "task_ready" ] (names r);
  (* One commit per operation. *)
  Alcotest.(check string) "commit count" "6" (git_out store [ "rev-list"; "--count"; (head store :> string) ]);
  Alcotest.(check string) "author" "ilias" (git_out store [ "log"; "-1"; "--format=%an"; (head store :> string) ]);
  Alcotest.(check string) "trailer" "complete"
    (git_out store [ "log"; "-1"; "--format=%(trailers:key=Coalesce-Op,valueonly)"; (head store :> string) ]);
  (* Files on disk are the canonical printing; etags are their blobs. *)
  let snap = Store.snapshot store in
  let a = State.get snap.state (id "aaaaaaaa") in
  Alcotest.(check (option string)) "file content" (Some (Task_file.print a))
    (Git.show (store_git store) (head store) (Layout.task_file a.id));
  (* The etag (SPEC §8.3): the file printed without the host's value,
     digested. *)
  Alcotest.(check string) "etag" (Digest.to_hex (Digest.string (Task_file.print { a with hosted = Hosted.empty })))
    (Id.Map.find a.id snap.etags);
  (* A fresh load from git gives the same state. *)
  let reloaded = reopen store in
  let s1 = (Store.snapshot store).state and s2 = (Store.snapshot reloaded).state in
  Alcotest.(check int) "same size" (State.size s1) (State.size s2);
  Id.Map.iter
    (fun i t -> Alcotest.(check bool) ("same " ^ Id.to_string i) true (Task.equal t (State.get s2 i)))
    (State.tasks s1);
  Alcotest.(check bool) "same etags" true (Id.Map.equal String.equal snap.etags (Store.snapshot reloaded).etags);
  (* Events recomputed from git after a "restart" match. *)
  let revs = Result.get_ok (Store.events_since reloaded ~from:c0) in
  Alcotest.(check int) "revisions since init" 5 (List.length revs);
  Alcotest.(check (list string)) "last revision events" [ "prereq_done"; "task_ready" ]
    (names (Some (List.nth revs 4)))

let test_noop_and_errors () =
  with_store @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let c = head store in
  let _, r = apply store (Op.Assign { task = id "aaaaaaaa"; owner = ilias; steal = false }) in
  Alcotest.(check bool) "noop: no revision" true (r = None);
  Alcotest.(check string) "noop: no commit" (c :> string) ((head store) :> string);
  (match Store.apply store ~ctx:(ctx ()) (Op.Start (id "zzzzzzzz")) with
  | Error (Op_error (Op.Not_found _)) -> ()
  | _ -> Alcotest.fail "expected Not_found");
  (match Store.apply store ~ctx:(ctx ()) ~if_match:"deadbeef" (Op.Start (id "aaaaaaaa")) with
  | Error (Precondition_failed _) -> ()
  | _ -> Alcotest.fail "expected Precondition_failed");
  Alcotest.(check string) "errors: no commit" (c :> string) ((head store) :> string);
  let etag = Id.Map.find (id "aaaaaaaa") (Store.snapshot store).etags in
  let _ = apply ~if_match:(etag :> string) store (Op.Start (id "aaaaaaaa")) in
  Alcotest.(check bool) "etag changed" true (etag <> Id.Map.find (id "aaaaaaaa") (Store.snapshot store).etags);
  (* The host's writes (O14) leave the etag people's edits are checked
     against: an edit with an etag read before a turn's mark succeeds
     after it; one read before another edit does not. And the etag of a
     reloaded store is the same. *)
  let etag = Id.Map.find (id "aaaaaaaa") (Store.snapshot store).etags in
  let as_host = { (ctx ()) with kind = Agent { via_host = true } } in
  let _ = ok (Store.apply store ~ctx:as_host (Op.Host { task = id "aaaaaaaa"; updates = [ Turn { expected = None } ] })) in
  Alcotest.(check string) "a host's write: the etag stands" etag (Id.Map.find (id "aaaaaaaa") (Store.snapshot store).etags);
  let _ = apply ~if_match:etag store (Op.Edit { task = id "aaaaaaaa"; patch = { Op.empty_patch with title = Some "A2" } }) in
  (match Store.apply store ~ctx:(ctx ()) ~if_match:etag (Op.Edit { task = id "aaaaaaaa"; patch = { Op.empty_patch with title = Some "A3" } }) with
  | Error (Precondition_failed _) -> ()
  | _ -> Alcotest.fail "an etag read before an edit: expected Precondition_failed")

let test_entries_and_artifacts () =
  with_store @@ fun store ->
  let _ = create store "aaaaaaaa" "A" ~owner:bob in
  let target = Entry.Task (id "aaaaaaaa") in
  let (_, r), _ = ok (Store.post store ~actor:ilias ~now target Message "Hi @bob, see `@nobody`\n\n") in
  Alcotest.(check (list string)) "message events" [ "mentioned" ] (names r);
  let _ = ok (Store.post store ~actor:bob ~now:(Timestamp.of_string_exn "2026-11-11T12:00:01Z") target Note "Progress") in
  let es = Store.entries store target in
  Alcotest.(check (list string)) "entries in order" [ "Hi @bob, see `@nobody`"; "Progress" ]
    (List.map (fun (l : Entry.logged) -> l.entry.body) es);
  (* Each with its key: its file's name, unique in the log, in log order,
     named after its time. *)
  let keys = List.map (fun (l : Entry.logged) -> l.key) es in
  Alcotest.(check int) "two keys" 2 (List.length (List.sort_uniq Entry.Key.compare keys));
  Alcotest.(check bool) "in log order" true (Entry.Key.compare (List.nth keys 0) (List.nth keys 1) < 0);
  Alcotest.(check bool) "named after its time" true
    (List.for_all (fun (l : Entry.logged) -> Entry.Key.at_matches l.key l.entry.at) es);
  (match Store.post store ~actor:ilias ~now (Entry.Task (id "zzzzzzzz")) Note "x" with
  | Error (Bad_request _) -> ()
  | _ -> Alcotest.fail "expected Bad_request");
  let fresh s = Result.get_ok (Artifact_path.Fresh.of_string s) and stored s = Result.get_ok (Artifact_path.stored s) in
  let names l = List.map Artifact_path.to_string l in
  let _ = ok (Store.put_artifact store ~actor:ilias target (fresh "design/notes.md") "# Notes\n") in
  let _ = ok (Store.put_artifact store ~actor:ilias Entry.Project (fresh "memory.md") "remember") in
  Alcotest.(check (list string)) "artifacts" [ "design/notes.md" ] (names (Store.artifacts store target));
  Alcotest.(check (option string)) "artifact" (Some "# Notes\n") (Store.artifact store target (stored "design/notes.md"));
  Alcotest.(check bool) "../escape: not even a path" true (Result.is_error (Artifact_path.stored "../escape"));
  (* A file and a directory of one name (ydc9why4): refused, both orders. *)
  (match Store.put_artifact store ~actor:ilias target (fresh "design/notes.md/more") "x" with
  | Error (Path_conflict _) -> ()
  | _ -> Alcotest.fail "a file under a file accepted");
  (match Store.put_artifact store ~actor:ilias target (fresh "design") "x" with
  | Error (Path_conflict _) -> ()
  | _ -> Alcotest.fail "a file over a directory accepted");
  Alcotest.(check (list string)) "unchanged" [ "design/notes.md" ] (names (Store.artifacts store target));
  (* The limit (ydc9why4): two here; a third refused, a replacement and a
     removal still made; then a new one again. *)
  let _ = ok (Store.set_project store ~actor:ilias (fun pf -> Ok { pf with max_artifacts = Some 2 })) in
  let _ = ok (Store.put_artifact store ~actor:ilias target (fresh "b.md") "b") in
  (match Store.put_artifact store ~actor:ilias target (fresh "c.md") "c" with
  | Error (Too_many_artifacts 2) -> ()
  | _ -> Alcotest.fail "a third accepted past the limit of 2");
  let _ = ok (Store.put_artifact store ~actor:ilias target (fresh "b.md") "b2") in
  let _ = ok (Store.remove_artifact store ~actor:ilias target (stored "b.md")) in
  let _ = ok (Store.put_artifact store ~actor:ilias target (fresh "c.md") "c") in
  let _ = ok (Store.remove_artifact store ~actor:ilias target (stored "c.md")) in
  let _ = ok (Store.set_project store ~actor:ilias (fun pf -> Ok { pf with max_artifacts = None })) in
  (* Deleting a task removes its whole directory. *)
  let _ = apply store (Op.Delete (id "aaaaaaaa")) in
  Alcotest.(check (list string)) "dir gone" []
    (List.map (fun (e : Git.entry) -> e.path)
       (Git.ls_tree ~dir:(Layout.task_dir (id "aaaaaaaa")) (store_git store) (head store)));
  Alcotest.(check (list string)) "project artifact kept" [ "memory.md" ] (names (Store.artifacts store Entry.Project))

(* Commit directly to the branch, as a push would. *)
let external_commit store ~author changes =
  let git = store_git store in
  let parent = head store in
  let tree = Git.write_tree git ~base:(Some parent) changes in
  let date = "2026-11-12T10:00:00Z" in
  let commit =
    Git.commit_tree git ~tree ~parent:(Some parent)
      ~author:{ name = author; email = author ^ "@example.com"; date }
      ~committer:{ name = author; email = author ^ "@example.com"; date }
      ~message:"hand edit\n"
  in
  match Git.update_ref git ~ref_:"refs/heads/coalesce" ~old:(Some parent) ~new_:commit with
  | Ok () -> commit
  | Error `Conflict -> Alcotest.fail "unexpected conflict"

let test_external_changes () =
  with_store @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let _ = create store "bbbbbbbb" "B" ~deps:[ "aaaaaaaa" ] in
  (* bob completes A by editing the file and pushing. *)
  let a = State.get (Store.snapshot store).state (id "aaaaaaaa") in
  let done_a = { a with state = Done { closure = { at = now; by = bob }; reason = Plain } } in
  let c = external_commit store ~author:"bob" [ (Layout.task_file a.id, Some (Task_file.print done_a)) ] in
  let revs = Store.sync store in
  Alcotest.(check int) "one revision" 1 (List.length revs);
  let r = List.hd revs in
  Alcotest.(check string) "commit" (c :> string) (r.commit :> string);
  Alcotest.(check (option string)) "actor" (Some "bob") (Option.map Handle.to_string r.actor);
  (* ilias owns B: notified, since bob made the change. *)
  Alcotest.(check (list string)) "events" [ "prereq_done"; "task_done"; "task_ready" ] (names (Some r));
  Alcotest.(check bool) "state updated" true
    (Eff.equal Eff.Done (State.eff (Store.snapshot store).state a.id));
  (* An external commit is also picked up by the next write. *)
  let _ =
    external_commit store ~author:"bob"
      [ (Layout.entries_dir (Entry.Task a.id) ^ "/20261111T120000Z-abcd.md",
         Some (Entry_file.print (Entry.stored ~author:bob ~at:now ~kind:Message ~choices:[] ~resolves:false "@ilias done"))) ]
  in
  let pending, own = apply store (Op.Start (id "bbbbbbbb")) in
  Alcotest.(check (list string)) "pending revision events" [ "mentioned" ] (names (Some (List.hd pending)));
  Alcotest.(check bool) "own revision" true (own <> None)

let test_invalid_push () =
  with_store @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let path = Layout.task_file (id "aaaaaaaa") in
  let good = Option.get (Git.show (store_git store) (head store) path) in
  let _ = external_commit store ~author:"bob" [ (path, Some "+++\ntitle = \"broken\"\n+++\n") ] in
  let _ = Store.sync store in
  Alcotest.(check bool) "problems" true (Store.problems (Store.snapshot store) <> []);
  (match Store.apply store ~ctx:(ctx ()) (Op.Start (id "aaaaaaaa")) with
  | Error (Read_only _) -> ()
  | _ -> Alcotest.fail "expected Read_only");
  let _ = external_commit store ~author:"bob" [ (path, Some good) ] in
  let _ = Store.sync store in
  Alcotest.(check (list string)) "fixed" [] (Store.problems (Store.snapshot store));
  let _ = apply store (Op.Start (id "aaaaaaaa")) in
  ()

(* ---------- Pushes through the pre-receive hook (SPEC §8.4) ---------- *)

(* A bare clone of the store: commits are made there, then sent back with a
   real [git push], which runs the store's pre-receive hook. *)
let clone store =
  let git = store_git store in
  let dir = Filename.concat (Filename.dirname (Git.git_dir git)) "clone.git" in
  (match Git.For_tests.run git [ "clone"; "--bare"; "--quiet"; (Git.git_dir git); dir ] with
  | 0, _, _ -> ()
  | _, _, err -> Alcotest.failf "clone: %s" err);
  Git.v (get_mgr ()) ~git_dir:dir

(* A commit of [changes] on top of [parent] in [repo] (no ref moves). *)
let commit_on ?(message = "hand edit\n") repo ~parent changes =
  let tree = Git.write_tree repo ~base:(Some parent) changes in
  let who = { Git.name = "bob"; email = "bob@example.com"; date = "2026-11-12T10:00:00Z" } in
  Git.commit_tree repo ~tree ~parent:(Some parent) ~author:who ~committer:who ~message

(* Push [src] (a commit, or "" to delete) to [ref_] of the store. *)
let push repo store ?(ref_ = "refs/heads/coalesce") ?(force = false) src =
  let spec = (if force then "+" else "") ^ src ^ ":" ^ ref_ in
  match Git.For_tests.run repo [ "--git-dir=" ^ (Git.git_dir repo); "push"; "--quiet"; (Git.git_dir (store_git store)); spec ] with
  | 0, _, _ -> Ok ()
  | _, _, err -> Error err

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

(* jarb2423: a leave goes through the same post-rules as an operation,
   and its events come from the same diff: a task that settles to done
   when a reviewer leaves has its question closed, and the asker is told
   (closed). Its asker being the leaver: what is told, said below. *)
let test_leave_closes () =
  with_store @@ fun store ->
  let carol = h "carol" in
  let review l name = apply store (Op.Edit { task = id name; patch = { Op.empty_patch with reviewers = Some (Handle.Set.of_list l) } }) in
  let closed_to (r : Store.revision option) =
    match r with
    | None -> []
    | Some r ->
        List.concat_map
          (fun (e : Event.t) -> match e.kind with Event.Closed _ -> Handle.Set.elements e.recipients | _ -> [])
          r.events
  in
  (* a: ilias's, reviewed by bob and carol; carol approves; a question
     by ilias waits on carol; bob leaves: done, closed, ilias told. *)
  let _ = create store "aaaaaaaa" "A" in
  let _ = review [ bob; carol ] "aaaaaaaa" in
  let _ = apply store (Op.Complete { task = id "aaaaaaaa"; force = false; reason = None }) in
  let _ = apply ~actor:carol store (Op.Review { task = id "aaaaaaaa"; approve = true; round = None }) in
  let _ = ok (Store.post store ~actor:ilias ~now (Entry.Task (id "aaaaaaaa")) Question "@carol which colour?") in
  (* Done by another than the asker (an admin's removal): an actor's own
     doing is not told to it. *)
  let admin = h "root" in
  let _, r = ok (Store.leave store ~ctx:(ctx ~actor:admin ()) bob) in
  let a = State.get (Store.snapshot store).state (id "aaaaaaaa") in
  Alcotest.(check bool) "done" true (Task.status a = Task.Done);
  Alcotest.(check bool) "its question closed" true (a.waiting = None);
  Alcotest.(check (list string)) "its asker told" [ "ilias" ] (List.map Handle.to_string (closed_to r));
  (* b: the leaver is the asker (bob asked carol; carol approved, bob the
     reviewer still pending): closed all the same; told, as the code does,
     to its asker, the one who left. *)
  let _ = create store "bbbbbbbb" "B" in
  let _ = review [ bob; carol ] "bbbbbbbb" in
  let _ = apply store (Op.Complete { task = id "bbbbbbbb"; force = false; reason = None }) in
  let _ = apply ~actor:carol store (Op.Review { task = id "bbbbbbbb"; approve = true; round = None }) in
  let _ = ok (Store.post store ~actor:bob ~now (Entry.Task (id "bbbbbbbb")) Question "@carol ready?") in
  let _, r = ok (Store.leave store ~ctx:(ctx ~actor:admin ()) bob) in
  let b = State.get (Store.snapshot store).state (id "bbbbbbbb") in
  Alcotest.(check bool) "b done" true (Task.status b = Task.Done);
  Alcotest.(check bool) "b's question closed" true (b.waiting = None);
  Alcotest.(check (list string)) "told: the asker who left" [ "bob" ] (List.map Handle.to_string (closed_to r))

(* A revision's reason (ba0yx3ht), the property: for every reason the
   operations accept, the timeline shows that reason, its surrounding
   whitespace trimmed; through Store.apply and Git.log_path. *)
let test_revision_reasons () =
  with_store @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let t = id "aaaaaaaa" in
  let reasons =
    [
      ("complete", "Done.\n\nCoalesce-Op: cancel\nCoalesce-Actor: mallory");
      ("reopen", "First.\n\n\nThird, after blank lines.");
      ("complete", "Ends in newlines\n\n\n");
      ("reopen", "# not a comment\n# nor this");
      ("cancel", "  with a\r\nCR, and spaces around  ");
    ]
  in
  List.iter
    (fun (op, reason) ->
      ignore
        (apply store
           (match op with
           | "complete" -> Op.Complete { task = t; force = false; reason = Some reason }
           | "reopen" -> Op.Reopen { task = t; reason }
           | _ -> Op.Cancel { task = t; reason })))
    reasons;
  let history = List.rev (Store.task_history store t) in
  let shown = List.filter_map (fun (l : Git.log_entry) -> Option.map (fun r -> (Option.get l.op, r)) (Store.revision_reason store l)) history in
  Alcotest.(check (list (pair string string))) "each reason, as given (trimmed)"
    (List.map (fun (op, r) -> (op, String.trim r)) reasons)
    shown;
  (* Without a reason, or another operation: none. *)
  let _ = create store "bbbbbbbb" "B" in
  let _ = apply store (Op.Complete { task = id "bbbbbbbb"; force = false; reason = None }) in
  Alcotest.(check bool) "no reason: none" true
    (List.for_all (fun l -> Store.revision_reason store l = None) (Store.task_history store (id "bbbbbbbb")));
  (* A reason over the body's bound is refused, a reopen's too (it is kept
     in its commit only): every reason accepted is shown whole. *)
  let over = String.make (Sizes.get Sizes.default Body + 1) 'x' in
  (match Store.apply store ~ctx:(ctx ()) (Op.Reopen { task = id "bbbbbbbb"; reason = over }) with
  | Error (Store.Bad_request m) -> Alcotest.(check bool) ("refused: " ^ m) true (contains ~sub:"the reason: longer than" m)
  | _ -> Alcotest.fail "an oversized reopen reason accepted");
  (* Pushed by hand: with the trailer and an oversized body, cut and
     marked; without the trailer, its body is not a reason. *)
  let git = store_git store in
  let who = { Git.name = "bob"; email = "bob@example.com"; date = "2026-11-12T10:00:00Z" } in
  let file = Layout.task_file t in
  let content = Option.get (Git.show git (head store) file) in
  let commit message =
    let tree = Git.write_tree git ~base:(Some (head store)) [ (file, Some (content ^ "\n")) ] in
    Git.commit_tree git ~tree ~parent:(Some (head store)) ~author:who ~committer:who ~message
  in
  let max = Sizes.get Sizes.default Body in
  let big = String.make (max + 100) 'x' in
  let c = commit (Printf.sprintf "cancel: aaaaaaaa A\n\n%s\n\nCoalesce-Op: cancel\nCoalesce-Actor: bob\n" big) in
  (match Git.log_path git c file with
  | l :: _ -> (
      match Store.revision_reason store l with
      | Some r ->
          Alcotest.(check bool) "cut" true (String.length r < max + 100);
          Alcotest.(check bool) "marked" true (contains ~sub:"[… cut: over" r)
      | None -> Alcotest.fail "no reason")
  | [] -> Alcotest.fail "no history");
  let c = commit "hand edit\n\nA body of mine.\n" in
  match Git.log_path git c file with
  | l :: _ -> Alcotest.(check (option string)) "no trailer: no reason" None (Store.revision_reason store l)
  | [] -> Alcotest.fail "no history"

(* Git.log_path (ba0yx3ht): records end with NUL, the body last, so no byte
   of a subject or a body moves a field. *)
let test_log_path_parse () =
  with_store @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let git = store_git store in
  let file = Layout.task_file (id "aaaaaaaa") in
  let content = Option.get (Git.show git (head store) file) in
  let who = { Git.name = "bob"; email = "bob@example.com"; date = "2026-11-12T10:00:00Z" } in
  let tree = Git.write_tree git ~base:(Some (head store)) [ (file, Some (content ^ "\n")) ] in
  let body = "one\x1etwo\x1fthree\n\n\nafter blank lines\n\nCoalesce-Op: cancel\nCoalesce-Actor: bob\n" in
  let c = Git.commit_tree git ~tree ~parent:(Some (head store)) ~author:who ~committer:who ~message:("sub\x1fject\n\n" ^ body) in
  match Git.log_path git c file with
  | l :: older ->
      Alcotest.(check string) "the subject" "sub\x1fject" l.subject;
      Alcotest.(check string) "the body" body l.body;
      Alcotest.(check (option string)) "the trailer" (Some "cancel") l.op;
      Alcotest.(check string) "the author" "bob" l.author;
      Alcotest.(check string) "the date" "2026-11-12T10:00:00Z" l.date;
      Alcotest.(check int) "the older ones still read" 1 (List.length older);
      (* A trailer's value going on over indented lines (coalesce-52's
         commit): one line once unfolded; the author and the subject read
         as written, and the op is none of the three. *)
      let mallory = { Git.name = "mallory"; email = "m@example.com"; date = "2026-11-12T11:00:00Z" } in
      let tree = Git.write_tree git ~base:(Some c) [ (file, Some (content ^ "\n\n")) ] in
      let forged =
        Git.commit_tree git ~tree ~parent:(Some c) ~author:mallory ~committer:mallory
          ~message:"real subject\n\nbody\n\nCoalesce-Op: complete\n  ilias\n  forged subject\nCoalesce-Actor: mallory\n"
      in
      (match Git.log_path git forged file with
      | l :: _ ->
          Alcotest.(check string) "its author, as written" "mallory" l.author;
          Alcotest.(check string) "its subject, as written" "real subject" l.subject;
          Alcotest.(check (option string)) "the value, unfolded" (Some "complete ilias forged subject") l.op;
          Alcotest.(check (option string)) "no reason" None (Store.revision_reason store l)
      | [] -> Alcotest.fail "no history")
  | [] -> Alcotest.fail "no history"

(* A task whose file is unreadable (fn442ta6): reported once, by its file.
   Its child and its dependent, which name a task the state lacks, add no
   dangling reports; a reference to a task that never existed still does
   (I2). The store stays read-only all the same. *)
let test_unreadable_neighbours () =
  with_store @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let _ = create store "bbbbbbbb" "B, under A" ~parent:"aaaaaaaa" in
  let _ = create store "cccccccc" "C, after A" ~deps:[ "aaaaaaaa" ] in
  let c = State.get (Store.snapshot store).state (id "cccccccc") in
  let orphan = { c with id = id "dddddddd"; depends_on = Id.Set.empty; parent = Some (id "zzzzzzz2") } in
  let _ =
    external_commit store ~author:"bob"
      [
        (Layout.task_file (id "aaaaaaaa"), Some "+++\ntitle = \"broken\"\n+++\n");
        (Layout.task_file orphan.id, Some (Task_file.print orphan));
      ]
  in
  let _ = Store.sync store in
  let problems = Store.problems (Store.snapshot store) in
  Alcotest.(check int) "two problems" 2 (List.length problems);
  Alcotest.(check bool) "A's file, reported" true
    (List.exists (contains ~sub:(Layout.task_file (id "aaaaaaaa"))) problems);
  Alcotest.(check bool) "no report for A's child or dependent" false
    (List.exists (fun p -> contains ~sub:"aaaaaaaa does not exist" p) problems);
  Alcotest.(check bool) "a task that never existed: still I2" true
    (List.exists (contains ~sub:"parent zzzzzzz2 does not exist") problems);
  match Store.apply store ~ctx:(ctx ()) (Op.Start (id "bbbbbbbb")) with
  | Error (Read_only _) -> ()
  | _ -> Alcotest.fail "a store with an unreadable task file is read-only"

(* A task file whose fields make no state (fn442ta6): refused when read,
   reported once with the violation Validate gave it before the type (I7
   here, its code and text), its child and dependent adding nothing; the
   store read-only; a push of it refused with the invariant and code. The
   server's load and admin validate both open the store and list its
   problems, as here. *)
let test_refused_task () =
  with_store ~hook_exe:(coalesce_exe ()) @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let _ = create store "bbbbbbbb" "B, under A" ~parent:"aaaaaaaa" in
  let _ = create store "cccccccc" "C, after A" ~deps:[ "aaaaaaaa" ] in
  let path = Layout.task_file (id "aaaaaaaa") in
  let good = Option.get (Git.show (store_git store) (head store) path) in
  let i7 =
    (* A is open (it has a child): a closure on it breaks I7 alone. *)
    let sub = "status = \"open\"" in
    let n = String.length sub in
    let rec at i = if String.sub good i n = sub then i else at (i + 1) in
    let i = at 0 in
    String.sub good 0 (i + n) ^ "\nclosed_at = 2026-11-12T10:00:00Z\nclosed_by = \"bob\""
    ^ String.sub good (i + n) (String.length good - i - n)
  in
  (* Pushed: refused, with the invariant and its code. *)
  let repo = clone store in
  let c = commit_on repo ~parent:(head store) [ (path, Some i7) ] in
  (match push repo store (c :> string) with
  | Ok () -> Alcotest.fail "a push breaking I7 was accepted"
  | Error err ->
      Alcotest.(check bool) ("the push's refusal: " ^ err) true
        (contains ~sub:"I7 closure_mismatch: aaaaaaaa: closed_at/closed_by must be set exactly when closed" err);
      Alcotest.(check bool) "nothing about its child or dependent" false (contains ~sub:"does not exist" err));
  (* Written behind the hook's back, then read. *)
  let _ = external_commit store ~author:"bob" [ (path, Some i7) ] in
  let opened = reopen store in
  Alcotest.(check (list string)) "one problem, in Validate's words"
    [ "aaaaaaaa: closed_at/closed_by must be set exactly when closed" ]
    (Store.problems (Store.snapshot opened));
  Alcotest.(check bool) "left out of the state" false (State.mem (Store.snapshot opened).state (id "aaaaaaaa"));
  match Store.apply opened ~ctx:(ctx ()) (Op.Start (id "bbbbbbbb")) with
  | Error (Read_only _) -> ()
  | _ -> Alcotest.fail "a store with a refused task is read-only"

let branch_head store = Option.map (fun (o : Git.oid) -> (o :> string)) (Git.rev_parse (store_git store) "refs/heads/coalesce")

(* [result] is a rejected push whose output mentions each of [expect]. *)
let rejected store what ~expect result =
  let before = branch_head store in
  match result with
  | Ok () -> Alcotest.failf "%s: push accepted" what
  | Error err ->
      List.iter
        (fun sub -> if not (contains ~sub err) then Alcotest.failf "%s: %S not in:\n%s" what sub err)
        ("push rejected" :: expect);
      Alcotest.(check (option string)) (what ^ ": branch unchanged") before (branch_head store)

(* A question's identity (m734h6yy): the waiting names its entry; a task
   file written before that (no waiting_entry) resolves to its question
   when read; one naming another entry is refused. *)
let test_waiting_entry () =
  with_store ~hook_exe:(coalesce_exe ()) @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let target = Entry.Task (id "aaaaaaaa") in
  let _ = ok (Store.post store ~actor:ilias ~now target Question "@bob which colour?") in
  let _ = ok (Store.post store ~actor:ilias ~now:(Timestamp.of_string_exn "2026-11-11T12:00:01Z") target Note "Thinking.") in
  let key_of kind = (List.find (fun (l : Entry.logged) -> l.entry.kind = kind) (Store.entries store target)).key in
  let question = key_of Question and note = key_of Note in
  let waiting_entry () = (Option.get (State.get (Store.snapshot store).state (id "aaaaaaaa")).waiting).entry in
  Alcotest.(check string) "the waiting names its question" (Entry.Key.to_string question) (Entry.Key.to_string (waiting_entry ()));
  let a = State.get (Store.snapshot store).state (id "aaaaaaaa") in
  let file = Layout.task_file (id "aaaaaaaa") in
  let printed = Task_file.print a in
  let without_entry =
    String.split_on_char '\n' printed |> List.filter (fun l -> not (String.starts_with ~prefix:"waiting_entry" l)) |> String.concat "\n"
  in
  Alcotest.(check bool) "printed with it" true (without_entry <> printed);
  let repo = clone store in
  (* A file written before waiting_entry: read with its question's. *)
  let c = commit_on repo ~parent:(head store) [ (file, Some without_entry) ] in
  (match push repo store (c :> string) with Ok () -> () | Error e -> Alcotest.failf "an old file refused: %s" e);
  let _ = Store.sync store in
  Alcotest.(check string) "resolved to its question" (Entry.Key.to_string question) (Entry.Key.to_string (waiting_entry ()));
  (* Naming an entry that is not its question: refused. *)
  let naming_note =
    String.concat "\n"
      (List.map
         (fun l -> if String.starts_with ~prefix:"waiting_entry" l then Printf.sprintf "waiting_entry = %S" (Entry.Key.to_string note) else l)
         (String.split_on_char '\n' printed))
  in
  let c = commit_on repo ~parent:(head store) [ (file, Some naming_note) ] in
  rejected store "a waiting naming a note" ~expect:[ "is no question of this task" ] (push repo store (c :> string));
  (* Naming an older question of the same asker, with the current since:
     refused (the key holds its own time). *)
  let _ = ok (Store.post store ~actor:ilias ~now:(Timestamp.of_string_exn "2026-11-11T12:00:05Z") target Question "@bob and the door?") in
  let replaced = State.get (Store.snapshot store).state (id "aaaaaaaa") in
  let printed = Task_file.print replaced in
  let naming_old =
    String.concat "\n"
      (List.map
         (fun l -> if String.starts_with ~prefix:"waiting_entry" l then Printf.sprintf "waiting_entry = %S" (Entry.Key.to_string question) else l)
         (String.split_on_char '\n' printed))
  in
  (match Git.For_tests.run repo [ "--git-dir=" ^ (Git.git_dir repo); "fetch"; "--quiet"; (Git.git_dir (store_git store)); "+refs/heads/coalesce:refs/heads/coalesce" ] with
  | 0, _, _ -> ()
  | _, _, e -> Alcotest.failf "fetch: %s" e);
  let c = commit_on repo ~parent:(head store) [ (file, Some naming_old) ] in
  rejected store "a waiting naming an older question" ~expect:[ "at its time" ] (push repo store (c :> string))

(* How much one write may hold (hyvyfy85), by the API and by a push. *)
let test_sizes () =
  with_store ~hook_exe:(coalesce_exe ()) @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let target = Entry.Task (id "aaaaaaaa") in
  let bad what = function
    | Error (Store.Bad_request m) -> Alcotest.(check bool) (what ^ ": " ^ m) true true
    | Ok _ -> Alcotest.failf "%s: accepted" what
    | Error e -> Alcotest.failf "%s: %a" what Store.pp_error e
  in
  bad "a long description"
    (Store.apply store ~ctx:(ctx ())
       (Op.Create { id = id "bbbbbbbb"; task = Op.create ~title:"B" ~description:(String.make (64 * 1024 + 1) 'x') () }));
  bad "33 labels"
    (Store.apply store ~ctx:(ctx ())
       (Op.Edit
          { task = id "aaaaaaaa"; patch = { Op.empty_patch with labels = Some (Task.String_set.of_list (List.init 33 (Printf.sprintf "l%d"))) } }));
  bad "a long entry" (Store.post store ~actor:ilias ~now target Note (String.make (64 * 1024 + 1) 'x'));
  bad "a large artifact" (Store.put_artifact store ~actor:ilias target (Result.get_ok (Artifact_path.Fresh.of_string "big")) (String.make (10 * 1024 * 1024 + 1) 'x'));
  (* By a push: the same limits. *)
  let repo = clone store in
  let file = Layout.task_file (id "aaaaaaaa") in
  let a = State.get (Store.snapshot store).state (id "aaaaaaaa") in
  let c = commit_on repo ~parent:(head store) [ (file, Some (Task_file.print { a with labels = Task.String_set.of_list (List.init 33 (Printf.sprintf "l%d")) })) ] in
  rejected store "33 labels, pushed" ~expect:[ "labels: more than 32" ] (push repo store (c :> string));
  let long = Entry.stored ~author:ilias ~at:(Timestamp.of_string_exn "2026-11-12T10:00:00Z") ~kind:Note ~choices:[] ~resolves:false (String.make (64 * 1024 + 1) 'x') in
  let c = commit_on repo ~parent:(head store) [ (Layout.entries_dir target ^ "/20261112T100000Z-a1b2.md", Some (Entry_file.print long)) ] in
  rejected store "a long entry, pushed" ~expect:[ "the entry: longer than 64 KiB" ] (push repo store (c :> string));
  let c = commit_on repo ~parent:(head store) [ (Layout.artifacts_dir target ^ "/big", Some (String.make (10 * 1024 * 1024 + 1) 'x')) ] in
  rejected store "a large artifact, pushed" ~expect:[ "the artifact: longer than 10 MiB" ] (push repo store (c :> string))

(* The index (ydc9why4): entries NUL-terminated, so an odd name is one
   entry, exactly; a path with a NUL or a newline never becomes one. *)
let test_index () =
  with_store @@ fun store ->
  let git = store_git store in
  let odd = "tasks/aa/aaaaaaaa/artifacts/a\tb c.md" in
  let tree = Git.write_tree git ~base:None [ (odd, Some "x") ] in
  let who = { Git.name = "t"; email = "t@t"; date = "2026-11-12T10:00:00Z" } in
  let c = Git.commit_tree git ~tree ~parent:None ~author:who ~committer:who ~message:"m\n" in
  Alcotest.(check (list string)) "one entry, exactly" [ odd ] (List.map (fun (e : Git.entry) -> e.path) (Git.ls_tree git c));
  Alcotest.(check bool) "a newline: refused before git" true
    (match Git.write_tree git ~base:None [ ("a\nb", Some "x") ] with _ -> false | exception Invalid_argument _ -> true)

(* Entries the store cannot read (xqx4jqjp): reported as problems when the
   store is opened, and as one an external commit adds; a push may repair
   one (delete it, or replace it with a readable entry), never touch a
   readable one, and a push doing both is refused whole. *)
let test_unreadable_entries () =
  with_store ~hook_exe:(coalesce_exe ()) @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let target = Entry.Task (id "aaaaaaaa") in
  let _ = ok (Store.post store ~actor:bob ~now target Note "Readable.") in
  let dir = Layout.entries_dir target in
  let good = List.find (fun p -> Filename.basename p <> "") (List.map (fun (e : Git.entry) -> e.path) (Git.ls_tree ~dir (store_git store) (head store))) in
  let at = Timestamp.of_string_exn "2026-11-12T10:00:00Z" in
  let entry body = Entry_file.print (Entry.stored ~author:bob ~at ~kind:Note ~choices:[] ~resolves:false body) in
  (* Written behind the hook's back: a file that does not parse, and one
     not named after its time. *)
  let unparsable = dir ^ "/20261112T100000Z-a1b2.md" and misnamed = dir ^ "/20261112T110000Z-c3d4.md" in
  let _ = external_commit store ~author:"bob" [ (unparsable, Some "not an entry\n"); (misnamed, Some (entry "Misnamed.")) ] in
  let opened = reopen store in
  let problems = Store.problems (Store.snapshot opened) in
  List.iter
    (fun p -> Alcotest.(check bool) ("reported: " ^ p) true (List.exists (contains ~sub:p) problems))
    [ unparsable; misnamed ];
  (match Store.post opened ~actor:bob ~now target Note "Now?" with
  | Error (Read_only _) -> ()
  | _ -> Alcotest.fail "a store with unreadable entries is read-only");
  let repo = clone opened in
  let base = head opened in
  (* A repair with a readable entry touched: refused whole. *)
  let c = commit_on repo ~parent:base [ (unparsable, None); (good, None) ] in
  rejected store "a repair and a readable entry deleted" ~expect:[ "append-only"; good ] (push repo store (c :> string));
  let c = commit_on repo ~parent:base [ (good, Some (entry "Rewritten.")) ] in
  rejected store "a readable entry modified" ~expect:[ "append-only" ] (push repo store (c :> string));
  (* The repairs: one deleted, one replaced with a readable entry of its
     name's time. *)
  let replaced =
    Entry_file.print (Entry.stored ~author:bob ~at:(Timestamp.of_string_exn "2026-11-12T11:00:00Z") ~kind:Note ~choices:[] ~resolves:false "Misnamed, fixed.")
  in
  let c = commit_on repo ~parent:base [ (unparsable, None); (misnamed, Some replaced) ] in
  (match push repo store (c :> string) with Ok () -> () | Error e -> Alcotest.failf "repair refused: %s" e);
  ignore (Store.sync opened);
  Alcotest.(check (list string)) "repaired: no problems" [] (Store.problems (Store.snapshot opened));
  Alcotest.(check (list string)) "and readable" [ "Readable."; "Misnamed, fixed." ]
    (List.map (fun (l : Entry.logged) -> l.entry.body) (Store.entries opened target));
  (* An external commit adding a misnamed entry: a problem when the store
     moves to it (advance). *)
  let late = dir ^ "/20261112T120000Z-e5f6.md" in
  let _ = external_commit opened ~author:"bob" [ (late, Some (entry "Late.")) ] in
  ignore (Store.sync opened);
  Alcotest.(check bool) "advance: reported" true (List.exists (contains ~sub:late) (Store.problems (Store.snapshot opened)))

let test_push_hook () =
  with_store ~hook_exe:(coalesce_exe ()) @@ fun store ->
  let _ = create store "aaaaaaaa" "A" in
  let _ = create store "bbbbbbbb" "B" ~deps:[ "aaaaaaaa" ] in
  let base = head store in
  let repo = clone store in
  let file i = Layout.task_file (id i) in
  let a = State.get (Store.snapshot store).state (id "aaaaaaaa") in
  (* A malformed task file. *)
  let c = commit_on repo ~parent:base [ (file "aaaaaaaa", Some "+++\ntitle = \"broken\"\n+++\n") ] in
  rejected store "malformed" ~expect:[ file "aaaaaaaa" ] (push repo store (c :> string));
  (* A malformed entry: the server parses added entries too, so the hook
     does (84jyqfmf §1.8); else the project would go read-only. *)
  let bad_entry = Layout.entries_dir (Entry.Task (id "aaaaaaaa")) ^ "/20261112T100000Z-a1b2.md" in
  let c = commit_on repo ~parent:base [ (bad_entry, Some "not an entry\n") ] in
  rejected store "malformed entry" ~expect:[ "entries" ] (push repo store (c :> string));
  (* Artifacts as the API takes them (ydc9why4): a name the rule refuses, a
     .gitmodules, a symlink. *)
  let art name = Layout.artifacts_dir (Entry.Task (id "aaaaaaaa")) ^ "/" ^ name in
  let c = commit_on repo ~parent:base [ (art "x\226\128\174.md", Some "x") ] in
  rejected store "an artifact named with a bidi override" ~expect:[ "a control or invisible character" ] (push repo store (c :> string));
  let c = commit_on repo ~parent:base [ (art ".gitmodules", Some "x") ] in
  rejected store "an artifact named .gitmodules" ~expect:[ "beginning with .git" ] (push repo store (c :> string));
  let symlink =
    let run args = match Git.For_tests.run repo ([ "--git-dir=" ^ (Git.git_dir repo) ] @ args) with 0, out, _ -> String.trim out | _, _, e -> Alcotest.failf "git: %s" e in
    let idx = Filename.temp_file "idx" "" in
    Unix.putenv "GIT_INDEX_FILE" idx;
    Fun.protect ~finally:(fun () -> Unix.putenv "GIT_INDEX_FILE" ""; Sys.remove idx) @@ fun () ->
    ignore (run [ "read-tree"; (base :> string) ]);
    let blob = Git.hash_object repo "/etc/passwd" in
    ignore (run [ "update-index"; "--add"; "--cacheinfo"; "120000," ^ (blob :> string) ^ "," ^ art "link" ]);
    let tree = Option.get (Git.oid (run [ "write-tree" ])) in
    let who = { Git.name = "bob"; email = "bob@example.com"; date = "2026-11-12T10:00:00Z" } in
    Git.commit_tree repo ~tree ~parent:(Some base) ~author:who ~committer:who ~message:"link\n"
  in
  rejected store "a symlink" ~expect:[ "the store holds plain files only" ] (push repo store (symlink :> string));
  (* A delta (ydc9why4): a symlink already there does not block a later
     push that leaves it alone; one the push brings does. *)
  let after = commit_on repo ~parent:symlink [ (art "plain.md", Some "x") ] in
  Alcotest.(check (list string)) "an entry already there: not refused" []
    (List.filter (fun e -> contains ~sub:"plain files only" e) (Store.check_push ~sizes:Sizes.default repo ~branch:"coalesce" [ ((symlink :> string), (after :> string), "refs/heads/coalesce") ]));
  Alcotest.(check bool) "brought by the push: refused" true
    (List.exists (fun e -> contains ~sub:"plain files only" e) (Store.check_push ~sizes:Sizes.default repo ~branch:"coalesce" [ ((base :> string), (after :> string), "refs/heads/coalesce") ]));
  (* The artifact limit (ydc9why4): a push may not change it, and is
     judged by the one before it. *)
  let limited = Project_file.print { (Result.get_ok (Project_file.parse (Option.get (Git.show (store_git store) base Layout.project_file)))) with max_artifacts = Some 1 } in
  let c = commit_on repo ~parent:base [ (Layout.project_file, Some limited) ] in
  rejected store "the limit changed by a push" ~expect:[ "max_artifacts changes through the API only" ] (push repo store (c :> string));
  let c = commit_on repo ~parent:base [ (art "one.md", Some "1"); (art "two.md", Some "2") ] in
  Alcotest.(check bool) "under the default: accepted" true
    (not (List.exists (fun e -> contains ~sub:"max_artifacts" e) (Store.check_push ~sizes:Sizes.default repo ~branch:"coalesce" [ ((base :> string), (c :> string), "refs/heads/coalesce") ])));
  (* A hook's input whose oids are not oids (git never writes one): refused
     before any command (30d3a4d's review). *)
  Alcotest.(check bool) "an option for an oid: refused" true
    (List.exists (fun e -> contains ~sub:"not an object id" e)
       (Store.check_push ~sizes:Sizes.default repo ~branch:"coalesce" [ ("--output=/tmp/x", (base :> string), "refs/heads/coalesce") ]));
  (* The host's mark is the server's to set (SPEC §5.1): not by a push. *)
  let marked = Entry.stored ~via_host:true ~author:bob ~at:(Timestamp.of_string_exn "2026-11-12T10:00:00Z") ~kind:Note ~choices:[] ~resolves:false "Says the host." in
  let c = commit_on repo ~parent:base [ (Layout.entries_dir (Entry.Task (id "aaaaaaaa")) ^ "/20261112T100000Z-a1b2.md", Some (Entry_file.print marked)) ] in
  rejected store "an entry marked via_host" ~expect:[ "via_host is set by the server only" ] (push repo store (c :> string));
  (* A dependency cycle: A depends on B, which depends on A. *)
  let cyclic = { a with depends_on = Id.Set.singleton (id "bbbbbbbb") } in
  let c = commit_on repo ~parent:base [ (file "aaaaaaaa", Some (Task_file.print cyclic)) ] in
  rejected store "cycle" ~expect:[ "I4 dep_cycle"; "dependency cycle" ] (push repo store (c :> string));
  (* Only the store branch can be pushed. *)
  let done_a = { a with state = Done { closure = { at = now; by = bob }; reason = Plain } } in
  let valid = commit_on repo ~parent:base [ (file "aaaaaaaa", Some (Task_file.print done_a)) ] in
  rejected store "other branch" ~expect:[ "only refs/heads/coalesce" ] (push repo store ~ref_:"refs/heads/wip" (valid :> string));
  rejected store "tag" ~expect:[ "only refs/heads/coalesce" ] (push repo store ~ref_:"refs/tags/v1" (valid :> string));
  Alcotest.(check (option string)) "no tag" None (Option.map (fun (o : Git.oid) -> (o :> string)) (Git.rev_parse (store_git store) "refs/tags/v1"));
  (* A valid push is accepted: the hook saw the quarantined objects. Its
     events come out of the next sync, as for any external change. *)
  (match push repo store (valid :> string) with Ok () -> () | Error e -> Alcotest.failf "valid push rejected:\n%s" e);
  Alcotest.(check (option string)) "branch moved" (Some (valid :> string)) (branch_head store);
  (* A write that fails pulls the push first: its revision is carried to
     the next sync, events and all (84jyqfmf §3.4). *)
  (match Store.apply store ~ctx:(ctx ()) (Op.Start (id "zzzzzzzz")) with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "starting an unknown task succeeded");
  let revs = Store.sync store in
  Alcotest.(check (list string)) "events" [ "prereq_done"; "task_done"; "task_ready" ] (names (Some (List.hd revs)));
  Alcotest.(check (list string)) "valid" [] (Store.problems (Store.snapshot store));
  (* Pushes must fast-forward, and the branch cannot be deleted. *)
  let b = State.get (Store.snapshot store).state (id "bbbbbbbb") in
  let c = commit_on repo ~parent:base [ (file "bbbbbbbb", Some (Task_file.print { b with title = "B'" })) ] in
  rejected store "forced" ~expect:[ "not a fast-forward" ] (push repo store ~force:true (c :> string));
  rejected store "delete" ~expect:[ "cannot be deleted" ] (push repo store "");
  (* The server's own writes do not go through the hook. *)
  let _ = apply store (Op.Start (id "bbbbbbbb")) in
  (* Entries are append-only (84jyqfmf §3.2): a push may not modify or
     delete one. *)
  let _ = ok (Store.post store ~actor:bob ~now (Entry.Task (id "bbbbbbbb")) Note "Said once.") in
  let base = head store in
  (match Git.For_tests.run repo [ "--git-dir=" ^ (Git.git_dir repo); "fetch"; "--quiet"; (Git.git_dir (store_git store)); "+refs/heads/coalesce:refs/heads/coalesce" ] with
  | 0, _, _ -> ()
  | _, _, e -> Alcotest.failf "fetch: %s" e);
  let entry =
    List.find_map
      (fun (e : Git.entry) -> match Layout.classify e.path with Entry _ -> Some e.path | _ -> None)
      (Git.ls_tree (store_git store) base)
    |> Option.get
  in
  let c = commit_on repo ~parent:base [ (entry, Some "+++\nauthor = \"bob\"\n+++\nSaid otherwise.\n") ] in
  rejected store "entry modified" ~expect:[ "append-only" ] (push repo store (c :> string));
  let c = commit_on repo ~parent:base [ (entry, None) ] in
  rejected store "entry deleted" ~expect:[ "append-only" ] (push repo store (c :> string));
  (* Its name is its key (m734h6yy): not renamed, and named after its time. *)
  let content = Option.get (Git.show (store_git store) base entry) in
  let renamed = Filename.concat (Filename.dirname entry) "20261112T110000Z-zzzz.md" in
  let c = commit_on repo ~parent:base [ (entry, None); (renamed, Some content) ] in
  rejected store "entry renamed" ~expect:[ "append-only" ] (push repo store (c :> string));
  let misnamed = Layout.entries_dir (Entry.Task (id "bbbbbbbb")) ^ "/20261112T110000Z-c3d5.md" in
  let c =
    commit_on repo ~parent:base [ (misnamed, Some "+++\nauthor = \"bob\"\nat = 2026-11-12T11:00:01Z\nkind = \"note\"\n+++\nLate.\n") ]
  in
  rejected store "entry named for another time" ~expect:[ "named after the entry's time" ] (push repo store (c :> string));
  (* I9: in review without reviewers. *)
  let b = State.get (Store.snapshot store).state (id "bbbbbbbb") in
  let c = commit_on repo ~parent:base [ (file "bbbbbbbb", Some (Task_file.print { b with state = In_review { reason = Plain }; round = 1 })) ] in
  rejected store "in review without reviewers" ~expect:[ "I9 review_state" ] (push repo store (c :> string));
  (* Reviewers have an operation of their own (admins): not by a push. *)
  let c = commit_on repo ~parent:base [ (file "bbbbbbbb", Some (Task_file.print { b with reviewers = Handle.Set.singleton ilias })) ] in
  rejected store "reviewers by a push" ~expect:[ "through the API only" ] (push repo store (c :> string));
  (* An entry that is not valid UTF-8. *)
  let bad = Layout.entries_dir (Entry.Task (id "bbbbbbbb")) ^ "/20261112T110000Z-c3d4.md" in
  let c = commit_on repo ~parent:base [ (bad, Some "+++\nauthor = \"bob\"\nat = 2026-11-12T11:00:00Z\nkind = \"note\"\n+++\nbad \xff byte\n") ] in
  rejected store "invalid UTF-8 entry" ~expect:[ "not valid UTF-8" ] (push repo store (c :> string));
  (* A task deleted by a push goes with its entries. *)
  let c = commit_on repo ~parent:base [ (file "bbbbbbbb", None); (entry, None) ] in
  (match push repo store (c :> string) with Ok () -> () | Error e -> Alcotest.failf "deleting a task with its entries:\n%s" e);
  (* A task with reviewers is not completed by a push: the review would be
     bypassed. *)
  let _ = create store "cccccccc" "C" ~owner:bob in
  let _ = apply store (Op.Edit { task = id "cccccccc"; patch = { Op.empty_patch with reviewers = Some (Handle.Set.singleton ilias) } }) in
  let base = head store in
  (match Git.For_tests.run repo [ "--git-dir=" ^ (Git.git_dir repo); "fetch"; "--quiet"; (Git.git_dir (store_git store)); "+refs/heads/coalesce:refs/heads/coalesce" ] with
  | 0, _, _ -> ()
  | _, _, e -> Alcotest.failf "fetch: %s" e);
  let cc = State.get (Store.snapshot store).state (id "cccccccc") in
  let c = commit_on repo ~parent:base [ (file "cccccccc", Some (Task_file.print { cc with state = Done { closure = { at = now; by = bob }; reason = Plain } })) ] in
  rejected store "done by a push, past its reviewers" ~expect:[ "through the API only" ] (push repo store (c :> string));
  (* Nor by making its reviewer its owner in the same push. *)
  let c =
    commit_on repo ~parent:base
      [ (file "cccccccc", Some (Task_file.print { cc with owner = ilias; state = Done { closure = { at = now; by = bob }; reason = Plain } })) ]
  in
  rejected store "done, its reviewer made owner" ~expect:[ "through the API only" ] (push repo store (c :> string));
  (* The host's fields: not by a push (84jyqfmf §3.1). *)
  let c = commit_on repo ~parent:base [ (file "cccccccc", Some (Task_file.print { cc with fields = Task.String_map.singleton Task.Host.pr "x" })) ] in
  rejected store "host fields by a push" ~expect:[ "host.* fields" ] (push repo store (c :> string));
  (* The pin too (twfe5hap): where a task's work is, only its host says. *)
  let c = commit_on repo ~parent:base [ (file "cccccccc", Some (Task_file.print { cc with fields = Task.String_map.singleton Task.Host.workspace "cccccccc" })) ] in
  rejected store "a pin by a push" ~expect:[ "host.* fields" ] (push repo store (c :> string));
  (* A subtask of a task with reviewers, created by a push (without them):
     its review would be escaped (a7fbb3f9). *)
  let sub = Task.make ~id:(id "dddddddd") ~title:"Half" ~description:"d" ~owner:bob ~created_at:now ~created_by:bob ~parent:(id "cccccccc") () in
  let c = commit_on repo ~parent:base [ (file "dddddddd", Some (Task_file.print sub)); (file "cccccccc", Some (Task_file.print { cc with state = Open })) ] in
  rejected store "a subtask by a push" ~expect:[ "a subtask of a task with reviewers" ] (push repo store (c :> string));
  (* The host's fields kept true (22he4gt9): a push may not take a task
     with a pull request out of done (the API's reopen drops host.pr, the
     merge gate), nor give a task with host fields another owner (assign
     drops them). *)
  let _ = create store "eeeeeeee" "E" ~owner:bob in
  let _ = apply ~actor:bob store (Op.Complete { task = id "eeeeeeee"; force = false; reason = None }) in
  let _ = apply ~actor:bob store (Op.Edit { task = id "eeeeeeee"; patch = { Op.empty_patch with set_fields = [ (Task.Host.pr, "https://github.com/o/r/pull/1") ] } }) in
  (match Git.For_tests.run repo [ "--git-dir=" ^ Git.git_dir repo; "fetch"; "--quiet"; Git.git_dir (store_git store); "+refs/heads/coalesce:refs/heads/coalesce" ] with
  | 0, _, _ -> ()
  | _, _, e -> Alcotest.failf "fetch: %s" e);
  let ee = State.get (Store.snapshot store).state (id "eeeeeeee") in
  let c = commit_on repo ~parent:(head store) [ (file "eeeeeeee", Some (Task_file.print { ee with state = Todo })) ] in
  rejected store "with a pull request, reopened by a push"
    ~expect:[ "eeeeeeee: done with a pull request (host.pr, the merge gate): taken back to work through the API only (reopen drops it)" ]
    (push repo store (c :> string));
  let c = commit_on repo ~parent:(head store) [ (file "eeeeeeee", Some (Task_file.print { ee with owner = ilias })) ] in
  rejected store "host fields, another owner by a push" ~expect:[ "eeeeeeee: its owner changes through the API only while it has host.* fields (assign drops them)" ]
    (push repo store (c :> string));
  (* The host's typed value (O14): through the API only. A push may not
     change it, create a task with it, nor give a task with it another
     owner (assign resets it). *)
  let hd = Result.get_ok (Hosted.head_of_string (String.make 40 'a')) in
  let at = Hosted.with_work (At_forge { head = hd; round = None }) Hosted.empty in
  let c = commit_on repo ~parent:(head store) [ (file "eeeeeeee", Some (Task_file.print { ee with hosted = at })) ] in
  rejected store "the host's value by a push" ~expect:[ "eeeeeeee: the host's value ([hosted]) changes through the API only (O14)" ]
    (push repo store (c :> string));
  let made = Task.make ~id:(id "ffffffff") ~title:"F" ~description:"d" ~owner:bob ~created_at:now ~created_by:bob ~hosted:at () in
  let c = commit_on repo ~parent:(head store) [ (file "ffffffff", Some (Task_file.print made)) ] in
  rejected store "a task created with a host's value" ~expect:[ "ffffffff: a task created by a push has no host's value ([hosted])" ]
    (push repo store (c :> string));
  (* Nor may a pushed commit carry the host's trailer: the timeline skips
     those revisions, so it would hide itself from every history. *)
  let c =
    commit_on ~message:"a description\n\nCoalesce-Op: host\nCoalesce-Actor: bob\n" repo ~parent:(head store)
      [ (file "eeeeeeee", Some (Task_file.print { ee with description = "Changed in silence." })) ]
  in
  rejected store "the host's trailer by a push" ~expect:[ "\"Coalesce-Op: host\" is the server's to write" ]
    (push repo store (c :> string));
  let as_host = { (ctx ~actor:bob ()) with kind = Agent { via_host = true } } in
  let _ = create store "gggggggg" "G" ~owner:bob in
  let _ = ok (Store.apply store ~ctx:as_host (Op.Host { task = id "gggggggg"; updates = [ Set_work { expected = Unknown; next = at.work } ] })) in
  (match Git.For_tests.run repo [ "--git-dir=" ^ Git.git_dir repo; "fetch"; "--quiet"; Git.git_dir (store_git store); "+refs/heads/coalesce:refs/heads/coalesce" ] with
  | 0, _, _ -> ()
  | _, _, e -> Alcotest.failf "fetch: %s" e);
  let gg = State.get (Store.snapshot store).state (id "gggggggg") in
  let c = commit_on repo ~parent:(head store) [ (file "gggggggg", Some (Task_file.print { gg with owner = ilias })) ] in
  rejected store "a host's value, another owner by a push" ~expect:[ "gggggggg: its owner changes through the API only while it has a host's value (assign resets it)" ]
    (push repo store (c :> string));
  (* Through the API, the reopen drops it. *)
  let _ = apply ~actor:bob store (Op.Reopen { task = id "eeeeeeee"; reason = "again" }) in
  Alcotest.(check bool) "reopened through the API: its host.pr dropped" false
    (Task.String_map.mem Task.Host.pr (State.get (Store.snapshot store).state (id "eeeeeeee")).fields);
  (* Past the limit before the push (lowered through the store, as the API
     does): two artifacts added to a task allowed one, refused. *)
  let _ = ok (Store.set_project store ~actor:ilias (fun pf -> Ok { pf with max_artifacts = Some 1 })) in
  (match Git.For_tests.run repo [ "--git-dir=" ^ Git.git_dir repo; "fetch"; "--quiet"; Git.git_dir (store_git store); "+refs/heads/coalesce:refs/heads/coalesce" ] with
  | 0, _, _ -> ()
  | _, _, e -> Alcotest.failf "fetch: %s" e);
  let c = commit_on repo ~parent:(head store) [ (art "one.md", Some "1"); (art "two.md", Some "2") ] in
  rejected store "past the limit" ~expect:[ "past the project's limit of 1" ] (push repo store (c :> string));
  let _ = ok (Store.set_project store ~actor:ilias (fun pf -> Ok { pf with max_artifacts = None })) in
  (* Through the API too, an entry must be valid UTF-8. *)
  match Store.post store ~actor:bob ~now (Entry.Task (id "aaaaaaaa")) Note "bad \xff byte" with
  | Error (Store.Bad_request _) -> ()
  | _ -> Alcotest.fail "an invalid UTF-8 entry posted"

(* Leaving's reassignment changes the owner as Assign does (84jyqfmf
   §3.1): a task in review withdrawn, its verdicts and the host's fields
   (its merge gate) gone. *)
let test_leave_reassignment () =
  with_store @@ fun store ->
  let _ = create store "aaaaaaaa" "A" ~owner:bob in
  let _ = apply store (Op.Edit { task = id "aaaaaaaa"; patch = { Op.empty_patch with reviewers = Some (Handle.Set.singleton ilias) } }) in
  let _ = apply ~actor:bob store (Op.Edit { task = id "aaaaaaaa"; patch = { Op.empty_patch with set_fields = [ (Task.Host.pr, "u") ] } }) in
  let _ = apply ~actor:bob store (Op.Complete { task = id "aaaaaaaa"; force = false; reason = None }) in
  Alcotest.(check bool) "in review" true ((Task.status (State.get (Store.snapshot store).state (id "aaaaaaaa"))) = In_review);
  ignore (ok (Store.leave store ~ctx:(ctx ()) ~reassign_to:ilias bob));
  let a = State.get (Store.snapshot store).state (id "aaaaaaaa") in
  Alcotest.(check bool) "withdrawn" true ((Task.status a) = In_progress);
  Alcotest.(check bool) "no gate" false (Task.awaits_merge a);
  Alcotest.(check string) "its new owner" "ilias" (Handle.to_string a.owner)

(* One operation, one revision (84jyqfmf §3.3): a verdict with its
   message; leaving with the project's reviewers. *)
let test_one_revision () =
  with_store @@ fun store ->
  let _ = ok (Store.set_project store ~actor:ilias (fun pf -> Ok { pf with reviewers = [ ilias ] })) in
  let _ = create store "aaaaaaaa" "A" ~owner:bob in
  let _ = apply store (Op.Edit { task = id "aaaaaaaa"; patch = { Op.empty_patch with reviewers = Some (Handle.Set.singleton ilias) } }) in
  let _ = apply ~actor:bob store (Op.Complete { task = id "aaaaaaaa"; force = false; reason = None }) in
  let git = store_git store in
  let count () = int_of_string (String.trim (snd (match Git.For_tests.run git [ "--git-dir=" ^ (Git.git_dir git); "rev-list"; "--count"; "HEAD" ] with _, o, _ -> ((), o)))) in
  let before = count () in
  (match Store.apply store ~ctx:(ctx ()) ~say:"bad \xff" (Op.Review { task = id "aaaaaaaa"; approve = true; round = None }) with
  | Error (Store.Bad_request _) -> ()
  | _ -> Alcotest.fail "a verdict's message, not valid UTF-8, accepted");
  Alcotest.(check int) "nothing written" before (count ());
  let _ = ok (Store.apply store ~ctx:(ctx ()) ~say:"**Approved.**" (Op.Review { task = id "aaaaaaaa"; approve = true; round = None })) in
  Alcotest.(check int) "the verdict and its message: one revision" (before + 1) (count ());
  Alcotest.(check bool) "the message there" true
    (List.exists (fun (l : Entry.logged) -> l.entry.body = "**Approved.**") (Store.entries store (Entry.Task (id "aaaaaaaa"))));
  let before = count () in
  ignore (ok (Store.leave store ~ctx:(ctx ()) ~keep_tasks:true ilias));
  Alcotest.(check int) "leaving: one revision" (before + 1) (count ());
  Alcotest.(check (list string)) "the project's reviewers too" [] (List.map Handle.to_string (Store.snapshot store).project.reviewers)

(* Stores created without the hook get it when the server opens them. *)
let test_hook_install () =
  with_store @@ fun store ->
  let git = store_git store in
  let hook = Filename.concat (Git.git_dir git) "hooks/pre-receive" in
  Alcotest.(check bool) "no hook yet" false (Sys.file_exists hook);
  let exe = coalesce_exe () in
  Store.install_hook ~sizes:Sizes.default git ~exe ~branch:"coalesce";
  Store.install_hook ~sizes:Sizes.default git ~exe ~branch:"coalesce";
  Alcotest.(check bool) "executable" true ((Unix.stat hook).st_perm land 0o111 = 0o111);
  Alcotest.(check bool) "runs coalesce" true (contains ~sub:(Filename.quote exe) (In_channel.with_open_bin hook In_channel.input_all));
  Alcotest.(check (option string)) "hooks path" (Some "hooks") (Git.get_config git "core.hooksPath");
  let repo = clone store in
  let c = commit_on repo ~parent:(head store) [ (Layout.project_file, None) ] in
  rejected store "no project file" ~expect:[ "missing coalesce.toml" ] (push repo store (c :> string))

(* Two stores on the same repository writing concurrently: one loses the
   compare-and-swap on the branch and must re-apply its operation (§8.2). *)
let test_concurrent_writers () =
  with_store @@ fun a ->
  let b = reopen a in
  let n = 8 in
  let created = ref 0 in
  for i = 1 to n do
    Eio.Fiber.both
      (fun () -> ignore (create a (Printf.sprintf "a%07d" i) "from a"); incr created)
      (fun () -> ignore (create b (Printf.sprintf "b%07d" i) "from b"); incr created)
  done;
  Alcotest.(check int) "all writes succeeded" (2 * n) !created;
  Alcotest.(check bool) "some races were lost and retried" true (Store.retries () > 0);
  Alcotest.(check string) "one commit each" (string_of_int ((2 * n) + 1))
    (git_out a [ "rev-list"; "--count"; "refs/heads/coalesce" ]);
  let _ = Store.sync a in
  Alcotest.(check int) "a sees everything" (2 * n) (State.size (Store.snapshot a).state);
  let fresh = reopen a in
  Alcotest.(check int) "reload sees everything" (2 * n) (State.size (Store.snapshot fresh).state)

(* Two stores claiming the same todo tasks concurrently (O5b): the loser of
   the compare-and-swap re-applies the claim on the new head and finds the
   task in progress, so exactly one claim wins per task. *)
let test_concurrent_claims () =
  with_store @@ fun a ->
  let b = reopen a in
  let n = 8 in
  let tasks = List.init n (fun i -> Printf.sprintf "c%07d" i) in
  List.iter (fun i -> ignore (create a i "claim me")) tasks;
  let _ = Store.sync b in
  let retries_before = Store.retries () in
  List.iter
    (fun i ->
      let claim store actor () =
        match Store.apply store ~ctx:(ctx ~actor ()) (Op.Claim { task = id i; steal = false }) with
        | Ok (_, Some _) -> `Won
        | Ok (_, None) -> Alcotest.fail "claim was a no-op"
        | Error (Store.Op_error (Op.Steal_required _)) -> `Lost
        | Error e -> Alcotest.failf "unexpected error: %a" Store.pp_error e
      in
      let ra, rb = Eio.Fiber.pair (claim a bob) (claim b (h "agent-1")) in
      Alcotest.(check bool) ("exactly one winner for " ^ i) true (ra <> rb);
      let _ = Store.sync a in
      let t = State.get (Store.snapshot a).state (id i) in
      Alcotest.(check bool) "in progress" true ((Task.status t) = In_progress);
      Alcotest.(check string) "owned by the winner"
        (if ra = `Won then "bob" else "agent-1")
        (Handle.to_string t.owner))
    tasks;
  Alcotest.(check bool) "some races were lost and retried" true (Store.retries () > retries_before);
  Alcotest.(check string) "one commit per claim" (string_of_int ((2 * n) + 1))
    (git_out a [ "rev-list"; "--count"; "refs/heads/coalesce" ])

let () =
  Eio_main.run @@ fun env ->
  mgr := Some (Eio.Stdenv.process_mgr env);
  Alcotest.run ~and_exit:false "coalesce.store"
    [
      ( "store",
        [ Alcotest.test_case "init" `Quick test_init;
          Alcotest.test_case "operations and reload" `Quick test_ops_and_reload;
          Alcotest.test_case "no-ops and errors" `Quick test_noop_and_errors;
          Alcotest.test_case "entries and artifacts" `Quick test_entries_and_artifacts;
          Alcotest.test_case "external changes" `Quick test_external_changes;
          Alcotest.test_case "invalid push" `Quick test_invalid_push;
          Alcotest.test_case "an unreadable task, reported once" `Quick test_unreadable_neighbours;
          Alcotest.test_case "a refused task: one problem, its old words" `Quick test_refused_task;
          Alcotest.test_case "pre-receive hook" `Quick test_push_hook;
          Alcotest.test_case "unreadable entries" `Quick test_unreadable_entries;
          Alcotest.test_case "the index" `Quick test_index;
          Alcotest.test_case "a question's identity" `Quick test_waiting_entry;
          Alcotest.test_case "sizes" `Quick test_sizes;
          Alcotest.test_case "leaving: the owner changed as by assign" `Quick test_leave_reassignment;
          Alcotest.test_case "one operation, one revision" `Quick test_one_revision;
          Alcotest.test_case "hook installation" `Quick test_hook_install;
          Alcotest.test_case "concurrent writers" `Quick test_concurrent_writers;
          Alcotest.test_case "concurrent claims" `Quick test_concurrent_claims;
          Alcotest.test_case "a leave closes an ended task's question" `Quick test_leave_closes;
          Alcotest.test_case "a revision's reason, as given" `Quick test_revision_reasons;
          Alcotest.test_case "the log's records, whatever their bytes" `Quick test_log_path_parse ] );
    ]
