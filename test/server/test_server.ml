(* End-to-end tests: a real server on a local port, driven through the
   typed client over HTTP. *)

open Coalesce_core
open Coalesce_format
open Coalesce_store
open Coalesce_api
open Coalesce_server
module C = Coalesce_client.Client

let h = Handle.of_string_exn
let ilias = h "ilias"
let bob = h "bob"
let env_ref = ref None
let env () = Option.get !env_ref

let rec rm_rf path =
  match Sys.is_directory path with
  | true ->
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Sys.rmdir path
  | false -> Sys.remove path
  | exception Sys_error _ -> ()

let ok = function Ok x -> x | Error e -> Alcotest.failf "unexpected error: %a" C.pp_error e

let expect_api ?reason status = function
  | Ok _ -> Alcotest.failf "expected HTTP %d" status
  | Error (C.Api (e : V1.Api_error.t)) ->
      Alcotest.(check int) ("status for " ^ e.message) status e.status;
      Option.iter
        (fun r ->
          Alcotest.(check (option string)) "reason" (Some r)
            (match List.assoc_opt "reason" e.details with Some (`String s) -> Some s | _ -> None))
        reason
  | Error e -> Alcotest.failf "expected an API error, got %a" C.pp_error e

(* The coalesce executable, run by the stores' pre-receive hooks (see dune). *)
let coalesce_exe () =
  match Sys.getenv_opt "COALESCE_EXE" with
  | Some e when Filename.is_relative e -> Filename.concat (Sys.getcwd ()) e
  | Some e -> e
  | None -> Alcotest.fail "COALESCE_EXE is not set"

(* The application of the running test server (for white-box checks). *)
let app_ref = ref None

(* Run [f] with a fresh data directory, a server on an ephemeral port, and a
   client for its admin. [f] gets the server's base URL and admin token. *)
let with_server ?data f =
  let env = env () in
  let data, cleanup =
    match data with
    | Some d -> (d, false)
    | None -> (Filename.concat (Filename.temp_dir "coalesce-server" "") "data", true)
  in
  Fun.protect ~finally:(fun () -> if cleanup then rm_rf (Filename.dirname data)) @@ fun () ->
  let token =
    if Sys.file_exists (Filename.concat data "registry.json") then None
    else Some (Http_server.admin_init ~data ~handle:ilias ~display_name:"Ilias")
  in
  Eio.Switch.run @@ fun sw ->
  let dd = Datadir.v data in
  Datadir.lock dd;
  let app = Http_server.make_app env dd ~hook_exe:(coalesce_exe ()) in
  app_ref := Some app;
  let socket = Http_server.listen env ~sw ~host:"127.0.0.1" ~port:0 in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, p) -> p | `Unix _ -> assert false in
  let server = Printf.sprintf "http://127.0.0.1:%d" port in
  let result =
    Eio.Switch.run @@ fun inner ->
    Eio.Fiber.fork_daemon ~sw:inner (fun () -> Http_server.serve ~keepalive:0.2 env ~sw:inner app socket);
    f ~sw:inner ~server ~token ~data
  in
  Datadir.unlock dd;
  result

let client ~sw ~server token = C.make ~sw ~net:(Eio.Stdenv.net (env ())) ~server ~token ()

let create_in c project ?parent ?(deps = []) ?owner title =
  let r =
    ok
      (C.create_task c project
         (Op.create ~id:(Id.of_string_exn "00000000") ~title ~description:("About " ^ title) ?owner ?parent
            ~depends_on:(Id.Set.of_list deps) ()))
  in
  (Option.get r.task).task.id

let create c = create_in c "demo"

(* Admin, a project, and bob as a member with his own token. *)
let setup ~sw ~server ~token =
  let admin = client ~sw ~server (Option.get token) in
  ignore (ok (C.create_project admin ~id:"demo" ~name:"Demo"));
  ignore (ok (C.add_principal admin ~handle:bob ~kind:Agent ~display_name:"Bob the agent" ~sponsor:ilias ()));
  let _, bob_token = ok (C.create_token admin bob ~name:"test" ()) in
  ignore (ok (C.set_member admin "demo" bob V1.Role.Member));
  (admin, client ~sw ~server bob_token)

let test_basics () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let anon = C.make ~sw ~net:(Eio.Stdenv.net (env ())) ~server () in
  Alcotest.(check (list string)) "versions" [ "v1" ] (ok (C.versions anon));
  expect_api 401 (C.whoami anon);
  expect_api 401 (C.whoami (client ~sw ~server "coa_wrong"));
  let admin, bob_c = setup ~sw ~server ~token in
  Alcotest.(check string) "whoami" "ilias" (Handle.to_string (ok (C.whoami admin)).handle);
  Alcotest.(check bool) "bob is not admin" false (ok (C.whoami bob_c)).server_admin;
  expect_api 403 (C.create_project bob_c ~id:"other" ~name:"Other");
  Alcotest.(check (list string)) "bob's projects" [ "demo" ]
    (List.map (fun (p : C.project_entry) -> p.id) (ok (C.projects bob_c)));
  let info = ok (C.project admin "demo") in
  Alcotest.(check (list string)) "no problems" [] info.problems;
  expect_api 404 (C.project admin "nope")

let test_tasks_and_notifications () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let a = create admin "Design" ~owner:bob in
  let b = create admin "Implement" ~deps:[ a ] in
  (* bob was assigned a: notified. *)
  let n = ok (C.inbox bob_c) in
  Alcotest.(check (list string)) "bob's inbox" [ "owner_changed" ] (List.map (fun (n : V1.Notification.t) -> n.kind) n);
  ignore (ok (C.ack bob_c `All));
  Alcotest.(check int) "acked" 0 (List.length (ok (C.inbox bob_c)));
  (* Not ready / not owner. *)
  expect_api 409 ~reason:"not_ready" (C.complete admin "demo" b ~force:false ());
  expect_api 409 ~reason:"not_owner" (C.complete admin "demo" a ~force:false ());
  (* Long poll: ilias waits while bob completes a. *)
  let got =
    Eio.Fiber.pair
      (fun () -> ok (C.inbox ~wait:10 admin))
      (fun () ->
        Eio.Time.sleep (Eio.Stdenv.clock (env ())) 0.2;
        ok (C.complete bob_c "demo" a ~force:false ()))
  in
  let notes, result = got in
  Alcotest.(check bool) "revision" true (result.revision <> None);
  Alcotest.(check (list string)) "ilias notified" [ "prereq_done"; "task_ready" ]
    (List.sort compare (List.map (fun (n : V1.Notification.t) -> n.kind) notes));
  List.iter
    (fun (n : V1.Notification.t) ->
      Alcotest.(check bool) "id is commit-index" true
        (String.starts_with ~prefix:(Option.get result.revision ^ "-") n.id))
    notes;
  (* Ready list and filters. *)
  let ready = ok (C.tasks admin "demo" { C.no_filter with readiness = Some "ready"; owner = Some ilias }) in
  Alcotest.(check (list string)) "ready" [ Id.to_string b ]
    (List.map (fun (v : V1.Task_view.t) -> Id.to_string v.task.id) ready);
  (* Etags. *)
  let v = ok (C.task admin "demo" b) in
  expect_api 412 (C.start ~etag:"stale" admin "demo" b);
  ignore (ok (C.start ~etag:v.etag admin "demo" b));
  (* Invariants: a cycle. *)
  let c = create admin "Test" ~deps:[ b ] in
  expect_api 422 (C.dep_add admin "demo" ~dependent:b ~prereq:c);
  (* Prefix resolution. *)
  Alcotest.(check string) "prefix" (Id.to_string b) (Id.to_string (ok (C.resolve admin "demo" (String.sub (Id.to_string b) 0 6))));
  (* Patch with fields merge and null removal. *)
  let patch = { Op.empty_patch with set_fields = [ ("component", "core"); ("x", "1") ] } in
  ignore (ok (C.edit_task admin "demo" b patch));
  let patch = { Op.empty_patch with unset_fields = [ "x" ]; due = Some (Some (Date.of_string_exn "2026-12-24")) } in
  let r = ok (C.edit_task admin "demo" b patch) in
  let t = (Option.get r.task).task in
  Alcotest.(check (list (pair string string))) "fields" [ ("component", "core") ] (Task.String_map.bindings t.fields);
  Alcotest.(check (option string)) "due" (Some "2026-12-24") (Option.map Date.to_string t.due)

let test_log_and_context () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let p = create admin "Epic" in
  let a = create admin "Child" ~parent:p ~owner:bob in
  ignore (ok (C.ack bob_c `All));
  ignore (ok (C.post admin "demo" (Entry.Task a) Message "@bob can you look at this?"));
  Alcotest.(check (list string)) "mention" [ "mentioned" ]
    (List.map (fun (n : V1.Notification.t) -> n.kind) (ok (C.inbox bob_c)));
  ignore (ok (C.post bob_c "demo" (Entry.Task a) Handoff "State: started.\nNext: tests."));
  ignore (ok (C.put_artifact bob_c "demo" (Entry.Task a) "notes/design.md" "# Design\n"));
  Alcotest.(check string) "artifact" "# Design\n" (ok (C.artifact admin "demo" (Entry.Task a) "notes/design.md"));
  Alcotest.(check (list string)) "artifacts" [ "notes/design.md" ] (ok (C.artifacts admin "demo" (Entry.Task a)));
  expect_api 404 (C.artifact admin "demo" (Entry.Task a) "missing.md");
  ignore (ok (C.post admin "demo" Entry.Project Note "Project-wide note"));
  Alcotest.(check int) "project entries" 1 (List.length (ok (C.entries admin "demo" Entry.Project)));
  let ctx = ok (C.context ~inline:true admin "demo" a) in
  Alcotest.(check (list string)) "ancestors" [ "Epic" ]
    (List.map (fun (v : V1.Task_view.t) -> v.task.title) ctx.ancestors);
  Alcotest.(check (list (pair string (option string)))) "inlined" [ ("notes/design.md", Some "# Design\n") ] ctx.artifacts;
  let kinds =
    List.map (function V1.Timeline.Entry e -> Entry.kind_to_string e.kind | Revision r -> Option.value r.op ~default:"?") ctx.timeline
  in
  Alcotest.(check (list string)) "timeline" [ "create"; "message"; "handoff" ] kinds

let test_restart_catch_up () =
  let base = Filename.temp_dir "coalesce-restart" "" in
  let data = Filename.concat base "data" in
  Fun.protect ~finally:(fun () -> rm_rf base) @@ fun () ->
  let admin_token = ref "" and bob_token = ref "" and a = ref (Id.of_string_exn "00000000") in
  with_server ~data (fun ~sw ~server ~token ~data:_ ->
      admin_token := Option.get token;
      let admin, bob_c = setup ~sw ~server ~token in
      bob_token := Option.get bob_c.C.token;
      a := create admin "A" ~owner:bob;
      ignore (create admin "B" ~deps:[ !a ]));
  (* While the server is down, bob completes A by pushing to the store. *)
  Eio.Switch.run (fun _ ->
      let git = Git.v (Eio.Stdenv.process_mgr (env ())) ~git_dir:(Filename.concat data "projects/demo/store.git") in
      let store = Store.open_ git ~branch:"coalesce" in
      let t = State.get (Store.snapshot store).state !a in
      let parent = (Store.snapshot store).commit in
      let tree =
        Git.write_tree git ~base:(Some parent)
          [ (Layout.task_file !a, Some (Task_file.print { t with status = Done; closed = Some { at = t.created_at; by = bob } })) ]
      in
      let who = { Git.name = "bob"; email = "bob@example.com"; date = "2026-11-12T10:00:00Z" } in
      let c = Git.commit_tree git ~tree ~parent:(Some parent) ~author:who ~committer:who ~message:"done\n" in
      ignore (Git.update_ref git ~ref_:"refs/heads/coalesce" ~old:(Some parent) ~new_:c));
  with_server ~data (fun ~sw ~server ~token:_ ~data:_ ->
      let admin = client ~sw ~server !admin_token in
      let kinds = List.map (fun (n : V1.Notification.t) -> n.kind) (ok (C.inbox admin)) in
      Alcotest.(check (list string)) "caught up" [ "prereq_done"; "task_ready" ] (List.sort compare kinds))

(* Two agents claim the same todo task concurrently (O5b): exactly one wins,
   the other gets 409 steal_required, and the task ends up in progress with
   a single owner, in one commit. *)
let test_concurrent_claim () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let carol = h "carol" in
  ignore (ok (C.add_principal admin ~handle:carol ~kind:Agent ~display_name:"Carol" ~sponsor:ilias ()));
  let _, carol_token = ok (C.create_token admin carol ~name:"test" ()) in
  ignore (ok (C.set_member admin "demo" carol V1.Role.Member));
  let carol_c = client ~sw ~server carol_token in
  for i = 1 to 5 do
    let a = create admin (Printf.sprintf "Contended %d" i) in
    let rb, rc =
      Eio.Fiber.pair
        (fun () -> C.claim bob_c "demo" a ~steal:false)
        (fun () -> C.claim carol_c "demo" a ~steal:false)
    in
    let winner, loser =
      match (rb, rc) with
      | Ok w, (Error _ as l) -> (("bob", w), l)
      | (Error _ as l), Ok w -> (("carol", w), l)
      | Ok _, Ok _ -> Alcotest.fail "both claims succeeded"
      | Error e, Error _ -> Alcotest.failf "both claims failed: %a" C.pp_error e
    in
    let name, (w : V1.Write_result.t) = winner in
    Alcotest.(check bool) "winner made a revision" true (w.revision <> None);
    expect_api 409 ~reason:"steal_required" loser;
    let v = ok (C.task admin "demo" a) in
    Alcotest.(check string) "in progress" "in_progress" (Task.status_to_string v.task.status);
    Alcotest.(check string) "single owner: the winner" name (Handle.to_string v.task.owner);
    let ops =
      List.filter_map (function V1.Timeline.Revision r -> r.op | Entry _ -> None) (ok (C.timeline admin "demo" a))
    in
    Alcotest.(check (list string)) "one claim commit" [ "create"; "claim" ] ops
  done;
  (* The previous owner is notified; claiming one's own in-progress task is a
     no-op; stealing works. *)
  let kinds = List.map (fun (n : V1.Notification.t) -> n.kind) (ok (C.inbox admin)) in
  Alcotest.(check bool) "ilias told of owner changes" true (List.mem "owner_changed" kinds);
  let a = create admin "Mine" in
  ignore (ok (C.claim bob_c "demo" a ~steal:false));
  Alcotest.(check bool) "no-op" true ((ok (C.claim bob_c "demo" a ~steal:false)).revision = None);
  let r = ok (C.claim carol_c "demo" a ~steal:true) in
  Alcotest.(check string) "stolen" "carol" (Handle.to_string (Option.get r.task).task.owner)

(* ---------- Live updates (SPEC §6.3) ---------- *)

let test_sse_decoder () =
  let d = Sse.decoder () in
  let feed s = List.map (fun (e : Sse.event) -> (e.event, e.data)) (Sse.feed d s) in
  let pair = Alcotest.(list (pair string string)) in
  Alcotest.check pair "partial" [] (feed ": keep-alive\n\nevent: a\nda");
  Alcotest.check pair "completed" [ ("a", "x\ny") ] (feed "ta: x\r\ndata:y\r\n\r\n");
  Alcotest.check pair "default name, no data" [ ("message", "z") ] (feed "data: z\n\nevent: b\n\n");
  let e = { Sse.event = "n"; data = "1\n2" } in
  Alcotest.check pair "round trip" [ ("n", "1\n2") ] (feed (Sse.encode e))

(* Read [c]'s live stream in another fiber while [body] runs; [body] gets a
   function returning the next event. The stream is closed when [body]
   returns. *)
let with_stream ?projects c body =
  let q = Eio.Stream.create 100 in
  let next () =
    match Eio.Time.with_timeout (Eio.Stdenv.clock (env ())) 10. (fun () -> Ok (Eio.Stream.take q)) with
    | Ok e -> e
    | Error `Timeout -> Alcotest.fail "no event within 10 s"
  in
  Eio.Fiber.first
    (fun () ->
      match C.events ?projects c (fun e -> Eio.Stream.add q e; `Continue) with
      | Ok () -> Alcotest.fail "the stream ended"
      | Error e -> Alcotest.failf "stream: %a" C.pp_error e)
    (fun () -> body next)

let hello next =
  match next () with
  | V1.Live.Hello heads -> List.map (fun (h : V1.Live.head) -> (h.project, h.revision)) heads
  | _ -> Alcotest.fail "expected hello first"

let revision next =
  match next () with V1.Live.Revision r -> r | _ -> Alcotest.fail "expected a revision event"

let notification next =
  match next () with V1.Live.Notification n -> n | _ -> Alcotest.fail "expected a notification event"

let head c p = Option.get (ok (C.project c p)).revision

let test_live_events () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  ignore (ok (C.create_project admin ~id:"other" ~name:"Other"));
  let app = Option.get !app_ref in
  (* bob: every project he belongs to, i.e. demo. *)
  with_stream bob_c (fun next ->
      Alcotest.(check (list (pair string string))) "hello" [ ("demo", head admin "demo") ] (hello next);
      let a = create admin "Design" ~owner:bob in
      let r = revision next in
      Alcotest.(check string) "project" "demo" r.project;
      Alcotest.(check string) "revision" (head admin "demo") r.revision;
      Alcotest.(check (option string)) "actor" (Some "ilias") (Option.map Handle.to_string r.actor);
      Alcotest.(check (list string)) "tasks" [ Id.to_string a ] (List.map Id.to_string r.tasks);
      Alcotest.(check bool) "project unchanged" false r.project_changed;
      let n = notification next in
      Alcotest.(check string) "owner_changed" "owner_changed" n.kind;
      Alcotest.(check (list string)) "same as the inbox" [ n.id ]
        (List.map (fun (n : V1.Notification.t) -> n.id) (ok (C.inbox bob_c)));
      (* Changes in a project bob is not in are not streamed. *)
      ignore (create_in admin "other" "Elsewhere");
      ignore (ok (C.post admin "demo" Entry.Project Note "Next"));
      let r = revision next in
      Alcotest.(check (pair string bool)) "project log" ("demo", true) (r.project, r.project_changed);
      Alcotest.(check (list string)) "no task" [] (List.map Id.to_string r.tasks);
      (* The stream outlives several keep-alives (0.2 s in the tests). *)
      Eio.Time.sleep (Eio.Stdenv.clock (env ())) 0.7;
      ignore (ok (C.post bob_c "demo" (Entry.Task a) Message "@ilias look"));
      Alcotest.(check (list string)) "own message" [ Id.to_string a ] (List.map Id.to_string (revision next).tasks);
      Alcotest.(check int) "one stream" 1 app.live.streams);
  (* The client closed the connection: the server notices at a keep-alive. *)
  let rec gone n =
    if app.live.streams > 0 then
      if n = 0 then Alcotest.fail "the stream was not released"
      else begin
        Eio.Time.sleep (Eio.Stdenv.clock (env ())) 0.1;
        gone (n - 1)
      end
  in
  gone 50;
  (* Reconnecting replays the unread notifications after hello. ilias's
     filter keeps only "other". *)
  with_stream bob_c (fun next ->
      ignore (hello next);
      Alcotest.(check string) "unread replayed" "owner_changed" (notification next).kind);
  with_stream ~projects:[ "other" ] admin (fun next ->
      Alcotest.(check (list string)) "filtered hello" [ "other" ] (List.map fst (hello next));
      ignore (create admin "In demo" ~owner:bob);
      let b = create_in admin "other" "In other" in
      let r = revision next in
      Alcotest.(check (pair string (list string))) "only other" ("other", [ Id.to_string b ])
        (r.project, List.map Id.to_string r.tasks));
  (* Errors: unknown project, project bob is not in, no token. *)
  let refuse c projects = C.events ~projects c (fun _ -> `Stop) in
  expect_api 404 (refuse admin [ "nope" ]);
  expect_api 404 (refuse bob_c [ "other" ]);
  expect_api 401 (C.events (C.make ~sw ~net:(Eio.Stdenv.net (env ())) ~server ()) (fun _ -> `Stop))

(* ---------- Pushes (SPEC §8.4) ---------- *)

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

let store_dir data = Filename.concat data "projects/demo/store.git"
let hook_file data = Filename.concat (store_dir data) "hooks/pre-receive"

(* bob pushes, with a real [git push] from a bare clone of the store, a
   commit of [changes] on top of the branch head. *)
let push_as_bob ~data changes =
  let mgr = Eio.Stdenv.process_mgr (env ()) in
  let clone = Filename.concat (Filename.dirname data) "clone.git" in
  rm_rf clone;
  let repo = Git.v mgr ~git_dir:clone in
  (match repo.run [ "clone"; "--bare"; "--quiet"; store_dir data; clone ] with
  | 0, _, _ -> ()
  | _, _, err -> Alcotest.failf "clone: %s" err);
  let parent = Option.get (Git.rev_parse repo "refs/heads/coalesce") in
  let tree = Git.write_tree repo ~base:(Some parent) changes in
  let who = { Git.name = "bob"; email = "bob@example.com"; date = "2026-11-12T10:00:00Z" } in
  let c = Git.commit_tree repo ~tree ~parent:(Some parent) ~author:who ~committer:who ~message:"hand edit\n" in
  match repo.run [ "--git-dir=" ^ clone; "push"; "--quiet"; store_dir data; c ^ ":refs/heads/coalesce" ] with
  | 0, _, _ -> Ok c
  | _, _, err -> Error err

let test_push () =
  with_server @@ fun ~sw ~server ~token ~data ->
  let admin, bob_c = setup ~sw ~server ~token in
  Alcotest.(check bool) "hook installed" true (Sys.file_exists (hook_file data));
  let a = create admin "A" ~owner:bob in
  let b = create admin "B" ~deps:[ a ] in
  ignore (ok (C.ack admin `All));
  ignore (ok (C.ack bob_c `All));
  let ta = (ok (C.task admin "demo" a)).task in
  (* A dependency cycle is rejected, with the violation listed. *)
  let cyclic = { ta with depends_on = Id.Set.singleton b } in
  (match push_as_bob ~data [ (Layout.task_file a, Some (Task_file.print cyclic)) ] with
  | Ok _ -> Alcotest.fail "cycle accepted"
  | Error err -> Alcotest.(check bool) ("violation listed in " ^ err) true (contains ~sub:"I4 dep_cycle" err));
  Alcotest.(check (list string)) "still valid" [] (ok (C.project admin "demo")).problems;
  (* A valid push is accepted, and its events are delivered. *)
  let done_a = { ta with status = Done; closed = Some { at = ta.created_at; by = bob } } in
  let c =
    match push_as_bob ~data [ (Layout.task_file a, Some (Task_file.print done_a)) ] with
    | Ok c -> c
    | Error err -> Alcotest.failf "valid push rejected:\n%s" err
  in
  (* No request touches the project: the server's poller picks the push up. *)
  let notes = ok (C.inbox ~wait:10 admin) in
  Alcotest.(check (list string)) "ilias notified" [ "prereq_done"; "task_ready" ]
    (List.sort compare (List.map (fun (n : V1.Notification.t) -> n.kind) notes));
  List.iter (fun (n : V1.Notification.t) -> Alcotest.(check string) "revision" c n.revision) notes;
  ignore (ok (C.start admin "demo" b))

(* A store created before hooks existed gets one when the server opens it. *)
let test_hook_upgrade () =
  let base = Filename.temp_dir "coalesce-upgrade" "" in
  let data = Filename.concat base "data" in
  Fun.protect ~finally:(fun () -> rm_rf base) @@ fun () ->
  let admin_token = ref "" in
  with_server ~data (fun ~sw ~server ~token ~data:_ ->
      admin_token := Option.get token;
      ignore (setup ~sw ~server ~token));
  Sys.remove (hook_file data);
  let git = Git.v (Eio.Stdenv.process_mgr (env ())) ~git_dir:(store_dir data) in
  ignore (Git.output git [ "config"; "--unset"; "core.hooksPath" ]);
  with_server ~data (fun ~sw:_ ~server:_ ~token:_ ~data:_ ->
      Alcotest.(check bool) "hook reinstalled" true (Sys.file_exists (hook_file data));
      Alcotest.(check (option string)) "hooks path" (Some "hooks") (Git.get_config git "core.hooksPath");
      match push_as_bob ~data [ (Layout.project_file, None) ] with
      | Ok _ -> Alcotest.fail "push removing coalesce.toml accepted"
      | Error err -> Alcotest.(check bool) ("rejected: " ^ err) true (contains ~sub:"push rejected" err))

let test_roles () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  ignore (ok (C.set_member admin "demo" bob V1.Role.Viewer));
  expect_api 403 (C.create_task bob_c "demo" (Op.create ~id:(Id.of_string_exn "00000000") ~title:"x" ~description:"y" ()));
  Alcotest.(check int) "viewer can read" 0 (List.length (ok (C.tasks bob_c "demo" C.no_filter)));
  (* A viewer cannot own tasks. *)
  expect_api 400 (C.create_task admin "demo" (Op.create ~id:(Id.of_string_exn "00000000") ~title:"x" ~description:"y" ~owner:bob ()));
  ignore (ok (C.remove_member admin "demo" bob));
  expect_api 404 (C.tasks bob_c "demo" C.no_filter);
  (* Tokens: list and revoke. *)
  let toks = ok (C.tokens admin bob) in
  Alcotest.(check int) "bob has one token" 1 (List.length toks);
  ignore (ok (C.revoke_token admin bob (List.hd toks).id));
  expect_api 401 (C.whoami bob_c)

(* The web UI (SPEC §9.2, "Web UI"), fetched like a browser would. *)
let http ~sw ?(meth = `GET) ?(headers = []) url =
  let http = Cohttp_eio.Client.make ~https:None (Eio.Stdenv.net (env ())) in
  let resp, body = Cohttp_eio.Client.call http ~sw ~headers:(Http.Header.of_list headers) meth (Uri.of_string url) in
  let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
  (Http.Status.to_int (Http.Response.status resp), Http.Header.get (Http.Response.headers resp), body)

let contains s sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  go 0

let test_web_ui () =
  with_server @@ fun ~sw ~server ~token:_ ~data:_ ->
  let check_status what expected (status, _, _) = Alcotest.(check int) what expected status in
  let content_type (_, header, _) = Option.value (header "content-type") ~default:"" in
  (* GET / is the page, which loads the bundle from /assets/main.js. *)
  let (_, header, html) as page = http ~sw (server ^ "/") in
  check_status "GET /" 200 page;
  Alcotest.(check string) "page type" "text/html; charset=utf-8" (content_type page);
  Alcotest.(check bool) "loads /assets/main.js" true (contains html {|<script src="/assets/main.js"></script>|});
  Alcotest.(check bool) "has #server" true (contains html {|id="server"|});
  let (_, _, js) as bundle = http ~sw (server ^ "/assets/main.js") in
  check_status "GET /assets/main.js" 200 bundle;
  Alcotest.(check string) "bundle type" "text/javascript; charset=utf-8" (content_type bundle);
  Alcotest.(check string) "bundle is the embedded build" (List.assoc "main.bc.js" Web_assets.files) js;
  Alcotest.(check bool) "bundle is js_of_ocaml output" true (String.starts_with ~prefix:"// Generated by js_of_ocaml" js);
  (* Release-size (whole-program, no source map): about 200 KB today, 4 MB otherwise. *)
  Alcotest.(check bool) (Printf.sprintf "bundle under 1 MB (%d bytes)" (String.length js)) true (String.length js < 1_000_000);
  (* Revalidation. *)
  let etag = Option.get (header "etag") in
  let (_, _, body) as not_modified = http ~sw ~headers:[ ("if-none-match", etag) ] (server ^ "/") in
  check_status "If-None-Match" 304 not_modified;
  Alcotest.(check string) "304 has no body" "" body;
  (* The page's same-origin call (no authentication). *)
  let (_, _, versions) as api = http ~sw (server ^ "/api") in
  check_status "GET /api" 200 api;
  Alcotest.(check bool) "server version" true (contains versions {|"server":"|} && contains versions App.server_version);
  (* Unknown paths: 404, as JSON errors under /api only; other methods: 405. *)
  let unknown = http ~sw (server ^ "/tasks/abc") in
  check_status "unknown path" 404 unknown;
  Alcotest.(check string) "unknown path type" "text/plain; charset=utf-8" (content_type unknown);
  let unknown_api = http ~sw (server ^ "/api/v0") in
  check_status "unknown API path" 404 unknown_api;
  Alcotest.(check string) "unknown API path type" "application/json" (content_type unknown_api);
  let post = http ~sw ~meth:`POST (server ^ "/") in
  check_status "POST /" 405 post;
  Alcotest.(check (option string)) "Allow" (Some "GET") ((fun (_, h, _) -> h "allow") post)

let () =
  Eio_main.run @@ fun env ->
  env_ref := Some env;
  Alcotest.run ~and_exit:false "coalesce.server"
    [
      ( "server",
        [
          Alcotest.test_case "basics and auth" `Quick test_basics;
          Alcotest.test_case "tasks and notifications" `Quick test_tasks_and_notifications;
          Alcotest.test_case "log and context" `Quick test_log_and_context;
          Alcotest.test_case "restart catch-up" `Quick test_restart_catch_up;
          Alcotest.test_case "roles and tokens" `Quick test_roles;
          Alcotest.test_case "concurrent claim" `Quick test_concurrent_claim;
          Alcotest.test_case "validated pushes" `Quick test_push;
          Alcotest.test_case "hook upgrade" `Quick test_hook_upgrade;
          Alcotest.test_case "web UI" `Quick test_web_ui;
          Alcotest.test_case "SSE decoder" `Quick test_sse_decoder;
          Alcotest.test_case "live events" `Quick test_live_events;
        ] );
    ]
