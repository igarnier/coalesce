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
let with_server ?data ?allowed_hosts ?write_limits ?sizes f =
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
  let app = Http_server.make_app ?write_limits ~sizes:(Option.value sizes ~default:Coalesce_core.Sizes.default) env dd ~hook_exe:(coalesce_exe ()) in
  app_ref := Some app;
  let socket = Http_server.listen env ~sw ~host:"127.0.0.1" ~port:0 in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, p) -> p | `Unix _ -> assert false in
  let server = Printf.sprintf "http://127.0.0.1:%d" port in
  let result =
    Eio.Switch.run @@ fun inner ->
    Eio.Fiber.fork_daemon ~sw:inner (fun () -> Http_server.serve ~keepalive:0.2 ?allowed_hosts env ~sw:inner app socket);
    f ~sw:inner ~server ~token ~data
  in
  Datadir.unlock dd;
  result

let client ~sw ~server token = C.make ~sw ~net:(Eio.Stdenv.net (env ())) ~server ~token ()

let create_in c project ?parent ?(deps = []) ?owner title =
  let r =
    ok
      (C.create_task c project
         (Op.create ~title ~description:("About " ^ title) ?owner ?parent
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

(* The server's random bytes and hex (xwsxs2c6: getrandom and Ohex): all
   [n] bytes, hex in lowercase pairs, a known answer. *)
(* Coalesce_fsutil.Dirs.make: missing levels made 0700, what exists left as it
   is, what isn't a directory refused, naming it. *)
let test_dirs () =
  let module D = Coalesce_fsutil.Dirs in
  let tmp = Filename.temp_dir "dirs" "" in
  let ( / ) = Filename.concat in
  let mode p = (Unix.stat p).st_perm in
  let error what r expected_sub =
    match r with
    | Ok () -> Alcotest.failf "%s: made" what
    | Error e ->
        let rec has i = i + String.length expected_sub <= String.length e && (String.sub e i (String.length expected_sub) = expected_sub || has (i + 1)) in
        Alcotest.(check bool) (what ^ ": " ^ e) true (has 0)
  in
  let old = Unix.umask 0o022 in
  Fun.protect ~finally:(fun () -> ignore (Unix.umask old)) @@ fun () ->
  Unix.chmod tmp 0o755;
  Alcotest.(check (result unit string)) "two missing levels" (Ok ()) (D.make (tmp / "a" / "b"));
  Alcotest.(check (pair int int)) "  each 0700" (0o700, 0o700) (mode (tmp / "a"), mode (tmp / "a" / "b"));
  Alcotest.(check int) "  the existing one kept with its mode" 0o755 (mode tmp);
  Alcotest.(check (result unit string)) "  again: nothing to do" (Ok ()) (D.make (tmp / "a" / "b"));
  Out_channel.with_open_bin (tmp / "file") ignore;
  error "a file in the way" (D.make (tmp / "file")) (tmp / "file" ^ ": exists and is not a directory");
  error "a file in the way, deeper" (D.make (tmp / "file" / "c")) (tmp / "file");
  Unix.symlink (tmp / "nowhere") (tmp / "dangling");
  error "a link to nothing" (D.make (tmp / "dangling" / "c")) (tmp / "dangling" ^ ": a link to nothing");
  Unix.symlink (tmp / "a") (tmp / "link");
  Alcotest.(check (result unit string)) "a link to a directory: followed" (Ok ()) (D.make (tmp / "link" / "c"));
  Alcotest.(check bool) "  made through it" true (Sys.is_directory (tmp / "a" / "c"));
  (* Root writes whatever the mode says: not tried as root (a container's). *)
  if Unix.geteuid () <> 0 then begin
    Unix.chmod (tmp / "a") 0o500;
    error "a parent not writable: its reason" (D.make (tmp / "a" / "d")) (tmp / "a" / "d" ^ ": Permission denied");
    Unix.chmod (tmp / "a") 0o700
  end

let test_random () =
  List.iter (fun n -> Alcotest.(check int) (Printf.sprintf "%d bytes" n) n (String.length (Datadir.random_bytes n))) [ 0; 1; 16; 32; 300 ];
  Alcotest.(check bool) "two draws differ" true (Datadir.random_bytes 32 <> Datadir.random_bytes 32);
  Alcotest.(check string) "hex, a known answer" "00017f80ff" (Datadir.hex "\x00\x01\x7f\x80\xff");
  Alcotest.(check int) "a random id's length" 12 (String.length (Datadir.random_id 12))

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

(* Blank texts in requests (7qc1qcd7), by I1's predicate: a required one
   blank or missing is 400 naming it; an optional one blank is absent; a
   field the request supplies that breaks I1 is 400 naming it, not 422; a
   forced completion's missing reason is still a precondition (409), its
   field named. *)
let test_blank_texts () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let status = function Ok _ -> 200 | Error (C.Api (e : V1.Api_error.t)) -> e.status | Error _ -> -1 in
  let a = create admin ~owner:bob "a" in
  ignore (ok (C.claim bob_c "demo" a ~steal:false));
  let b = create admin ~owner:bob "b" in
  let dep = create admin "dep" in
  let c = create admin ~owner:bob ~deps:[ dep ] "c" in
  ignore (ok (C.claim bob_c "demo" c ~steal:false));
  let got =
    [
      ("complete, reason empty", status (C.complete bob_c "demo" a ~force:false ~reason:"" ()));
      ("complete forced, reason blank", status (C.complete bob_c "demo" c ~force:true ~reason:" \n " ()));
      ("cancel, reason blank", status (C.cancel admin "demo" b ~reason:"  "));
      ("post, body blank", status (C.post admin "demo" (Entry.Task b) Message " "));
      ("create, title blank", status (C.create_task admin "demo" (Op.create ~title:" " ~description:"x" ())));
      ("create, description blank", status (C.create_task admin "demo" (Op.create ~title:"x" ~description:"\n" ())));
      ("edit, title blank", status (C.edit_task admin "demo" b { Op.empty_patch with title = Some "  " }));
    ]
  in
  Alcotest.(check (list (pair string int))) "blank texts"
    [
      ("complete, reason empty", 200);
      ("complete forced, reason blank", 409);
      ("cancel, reason blank", 400);
      ("post, body blank", 400);
      ("create, title blank", 400);
      ("create, description blank", 400);
      ("edit, title blank", 400);
    ]
    got;
  let field = function Error (C.Api (e : V1.Api_error.t)) -> List.assoc_opt "field" e.details | _ -> None in
  Alcotest.(check (option string)) "the forced reason's field" (Some {|"reason"|})
    (Option.map Yojson.Safe.to_string (field (C.complete bob_c "demo" c ~force:true ())));
  Alcotest.(check (option string)) "the title's field" (Some {|"title"|})
    (Option.map Yojson.Safe.to_string (field (C.edit_task admin "demo" b { Op.empty_patch with title = Some "a\nb" })));
  Alcotest.(check int) "reopen without a reason" 400 (status (C.reopen admin "demo" b ~reason:""));
  (* Each field a patch supplies, malformed as I1 sees it: 400 naming it
     (the names tie Tasks_api.patch_supplies to I1's; one renamed or added
     would fall back to 422 here). *)
  List.iter
    (fun (name, patch) ->
      Alcotest.(check (option string)) ("I1's " ^ name) (Some (Printf.sprintf "%S" name))
        (Option.map Yojson.Safe.to_string (field (C.edit_task admin "demo" b patch))))
    [
      ("title", { Op.empty_patch with title = Some "" });
      ("description", { Op.empty_patch with description = Some " " });
      ("labels", { Op.empty_patch with labels = Some (Task.String_set.singleton "not a label") });
      ("links", { Op.empty_patch with links = Some [ { Task.rel = Task.Url; target = "two\nlines" } ] });
      ("acceptance", { Op.empty_patch with acceptance = Some (Some "\xff") });
      ("fields", { Op.empty_patch with set_fields = [ ("not a key", "v") ] });
    ];
  (* A reason with nothing to force past: kept as the close reason
     (7qc1qcd7, Ilias's choice), not dropped. *)
  let d = create admin ~owner:bob "d" in
  ignore (ok (C.claim bob_c "demo" d ~steal:false));
  ignore (ok (C.complete bob_c "demo" d ~force:false ~reason:"Done by hand, see the log." ()));
  Alcotest.(check (option string)) "the reason kept" (Some "Done by hand, see the log.") (Task.close_reason (ok (C.task admin "demo" d)).task);
  (* A stored field the request did not touch: not the request's fault. *)
  let module T = Coalesce_server.Tasks_api in
  let malformed field = Error (Coalesce_store.Store.Op_error (Op.Invariant [ Invariants.Malformed { task = b; field; reason = "must not be empty" } ])) in
  Alcotest.(check bool) "a title sent: its fault" true (T.request_fault ~task:b ~supplied:(( = ) "title") (malformed "title") <> None);
  Alcotest.(check bool) "a title stored, the description sent: not" true
    (T.request_fault ~task:b ~supplied:(( = ) "description") (malformed "title") = None)

(* A request's links (7qc1qcd7): a rel none of the six (other included)
   is refused, 400, nothing stored; other is one a request may send, so a
   task's links read back and sent again with one added still go through
   (the exporter's and set_pr's round trip). *)
let test_link_rels () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  let a = create admin "a" in
  let link rel target = { Task.rel; target } in
  let raw meth path body = fst (ok (C.For_tests.json_body admin meth path body)) in
  let path = [ "projects"; "demo"; "tasks"; Id.to_string a ] in
  Alcotest.(check int) "an edit with an unknown rel: refused" 400 (raw `PATCH path {|{"links":[{"rel":"wiki","target":"x"}]}|});
  Alcotest.(check int) "a create with one: refused" 400
    (raw `POST [ "projects"; "demo"; "tasks" ] {|{"title":"b","description":"b","links":[{"rel":"wiki","target":"x"}]}|});
  Alcotest.(check int) "nothing stored" 0 (List.length (ok (C.task admin "demo" a)).task.links);
  Alcotest.(check int) "other, sent as such: taken" 200 (raw `PATCH path {|{"links":[{"rel":"other","target":"somewhere"}]}|});
  let v = ok (C.task admin "demo" a) in
  ignore (ok (C.edit_task admin "demo" a { Op.empty_patch with links = Some (v.task.links @ [ link Task.Commit "coalesce/x@0123456789ab" ]) }));
  Alcotest.(check int) "other kept, one added" 2 (List.length (ok (C.task admin "demo" a)).task.links)

let test_tasks_and_notifications () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let a = create admin "Design" ~owner:bob in
  let b = create admin "Implement" ~deps:[ a ] in
  (* bob was assigned a: notified. *)
  let n = ok (C.inbox bob_c) in
  Alcotest.(check (list string)) "bob's inbox" [ "owner_changed" ] (List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) n);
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
  (* ilias owns b (prereq_done, task_ready) and sponsors bob (task_done). *)
  Alcotest.(check (list string)) "ilias notified" [ "prereq_done"; "task_done"; "task_ready" ]
    (List.sort compare (List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) notes));
  List.iter
    (fun (n : V1.Notification.t) ->
      Alcotest.(check bool) "id is commit-index" true
        (String.starts_with ~prefix:(Option.get result.revision ^ "-") n.id))
    notes;
  (* Ready list and filters. *)
  let ready = ok (C.tasks admin "demo" { C.no_filter with readiness = Some State.Readiness.Ready; owner = Some ilias }) in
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
  Alcotest.(check (option string)) "due" (Some "2026-12-24") (Option.map Date.to_string t.due);
  (* bob hears when ilias edits or cancels his tasks. *)
  ignore (ok (C.ack bob_c `All));
  let d = create admin "Doc" ~owner:bob in
  ignore (ok (C.edit_task admin "demo" d { Op.empty_patch with description = Some "Rewritten." }));
  ignore (ok (C.cancel admin "demo" d ~reason:"not needed"));
  let notes = ok (C.inbox bob_c) in
  Alcotest.(check (list string)) "bob: edit, cancel" [ "owner_changed"; "task_cancelled"; "task_edited" ]
    (List.sort compare (List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) notes));
  let edited = List.find (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind = "task_edited") notes in
  Alcotest.(check (option string)) "edited fields" (Some "description") (List.assoc_opt "fields" edited.fields);
  (* A task_ready about a task cancelled since is retired (§6.3). *)
  let y = create admin "Prepare" ~owner:bob in
  let x = create admin "Follow up" ~owner:bob ~deps:[ y ] in
  ignore (ok (C.complete bob_c "demo" y ~force:false ()));
  ignore (ok (C.cancel admin "demo" x ~reason:"later"));
  ignore (ok (C.ack bob_c `All));
  let y = create admin "Prepare again" ~owner:bob in
  let x = create admin "Follow up again" ~owner:bob ~deps:[ y ] in
  ignore (ok (C.complete bob_c "demo" y ~force:false ()));
  let ready_about l = List.filter (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind = "task_ready") l in
  Alcotest.(check int) "x is ready" 1 (List.length (ready_about (ok (C.inbox bob_c))));
  ignore (ok (C.cancel admin "demo" x ~reason:"later"));
  Alcotest.(check int) "retired" 0 (List.length (ready_about (ok (C.inbox bob_c))))

let test_log_and_context () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let p = create admin "Epic" in
  let a = create admin "Child" ~parent:p ~owner:bob in
  ignore (ok (C.ack bob_c `All));
  ignore (ok (C.post admin "demo" (Entry.Task a) Message "@bob can you look at this?"));
  Alcotest.(check (list string)) "mention" [ "mentioned" ]
    (List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) (ok (C.inbox bob_c)));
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
  Alcotest.(check (list string)) "timeline" [ "create"; "message"; "handoff" ] kinds;
  (* bob is ilias's agent: his messages reach ilias without ilias watching
     anything, on a task or on the project log; a mention replaces it. *)
  ignore (ok (C.ack admin `All));
  ignore (ok (C.post bob_c "demo" (Entry.Task a) Message "Which database?"));
  ignore (ok (C.post bob_c "demo" Entry.Project Message "Starting on the epic."));
  ignore (ok (C.post bob_c "demo" (Entry.Task a) Message "@ilias please confirm."));
  ignore (ok (C.post bob_c "demo" (Entry.Task a) Note "Just a note."));
  Alcotest.(check (list string)) "sponsor hears" [ "mentioned"; "message_posted"; "message_posted" ]
    (List.sort compare (List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) (ok (C.inbox admin))))

(* Questions (SPEC §5.1): bob, ilias's agent, asks; ilias sees it waiting
   on him and answers; bob hears. *)
let test_questions () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let a = create admin "Pick a database" ~owner:bob in
  ignore (ok (C.ack bob_c `All));
  ignore (ok (C.post bob_c "demo" (Entry.Task a) Question "Postgres or SQLite?"));
  let waiting h = List.map (fun (v : V1.Task_view.t) -> v.task.id) (ok (C.tasks admin "demo" { C.no_filter with waiting_on = Some h })) in
  Alcotest.(check (list string)) "waiting on ilias" [ Id.to_string a ] (List.map Id.to_string (waiting ilias));
  Alcotest.(check int) "not on bob" 0 (List.length (waiting bob));
  let v = ok (C.task admin "demo" a) in
  Alcotest.(check (option string)) "asked by" (Some "bob") (Option.map (fun (w : Task.waiting) -> Handle.to_string w.by) v.task.waiting);
  Alcotest.(check (list string)) "ilias notified" [ "message_posted" ]
    (List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) (ok (C.inbox admin)));
  (* A note does not answer; a message does. *)
  ignore (ok (C.post admin "demo" (Entry.Task a) Note "Thinking."));
  Alcotest.(check int) "still waiting" 1 (List.length (waiting ilias));
  ignore (ok (C.post admin "demo" (Entry.Task a) Message "SQLite."));
  Alcotest.(check int) "answered" 0 (List.length (waiting ilias));
  Alcotest.(check (list string)) "bob hears" [ "message_posted"; "replied" ]
    (List.sort compare (List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) (ok (C.inbox bob_c))));
  (* Refused: on the project log, or with nobody to ask. *)
  expect_api 400 (C.post bob_c "demo" Entry.Project Question "Anyone?");
  expect_api 400 (C.post admin "demo" (Entry.Task (create admin "Mine")) Question "Me?")

(* A question on a done task (dncsnw0y) is open as any: listed for the one
   asked, its turn passed by a reply, closed by a choice or by resolve, and
   the only one. The task: a parent done by its subtask; and a cancelled one. *)
let test_questions_done () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let carol = Result.get_ok (Handle.of_string "carol") in
  ignore (ok (C.add_principal admin ~handle:carol ~kind:Human ()));
  ignore (ok (C.set_member admin "demo" carol V1.Role.Member));
  let _, carol_token = ok (C.create_token admin carol ~name:"t" ()) in
  let carol_c = client ~sw ~server carol_token in
  let on_ended what t =
    let what s = what ^ ": " ^ s in
    let waits h = List.exists (fun (v : V1.Task_view.t) -> Id.equal v.task.id t) (ok (C.tasks admin "demo" { C.no_filter with waiting_on = Some h })) in
    let is_open () = (ok (C.task admin "demo" t)).task.waiting <> None in
    let ask c = C.post ~choices:[ "Yes"; "No" ] c "demo" (Entry.Task t) Question "@ilias the next step?" in
    let post ?resolve c body = C.post ?resolve c "demo" (Entry.Task t) Message body in
    Alcotest.(check bool) (what "ended") true (Eff.is_terminal (ok (C.task admin "demo" t)).effective_status);
    ignore (ok (ask bob_c));
    Alcotest.(check bool) (what "listed for the one asked") true (waits ilias);
    (match ask carol_c with Error (C.Api { status = 409; _ }) -> () | _ -> Alcotest.fail (what "a second person's question"));
    ignore (ok (post admin "Which one?"));
    Alcotest.(check (pair bool bool)) (what "a reply passes the turn") (false, true) (waits ilias, waits bob);
    ignore (ok (post bob_c "The roof."));
    Alcotest.(check bool) (what "and back") true (waits ilias);
    ignore (ok (post admin "Yes"));
    Alcotest.(check bool) (what "closed by a choice") false (is_open ());
    (* By its asker, the one asked, and the task's owner (bob again). *)
    List.iter
      (fun (who, asker, c) ->
        ignore (ok (ask asker));
        ignore (ok (post ~resolve:true c "Settled."));
        Alcotest.(check bool) (what ("closed by " ^ who)) false (is_open ()))
      [ ("its asker", carol_c, carol_c); ("the one asked", bob_c, admin); ("the owner", carol_c, bob_c) ]
  in
  let parent = create admin "Build the shed" ~owner:bob in
  let sub = create admin "Paint it" ~parent ~owner:bob in
  ignore (ok (C.claim bob_c "demo" sub ~steal:false));
  ignore (ok (C.complete bob_c "demo" sub ~force:false ()));
  on_ended "done by its subtask" parent;
  let t = create admin "Paint the door" ~owner:bob in
  ignore (ok (C.cancel admin "demo" t ~reason:"no door"));
  on_ended "cancelled" t

(* The project's repository (§7): set and removed by its admins, kept in
   coalesce.toml, refused when invalid or set by a member. *)
let test_repository () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let r = { V1.Project_info.kind = "git"; url = "git@github.com:me/demo.git"; branch = "main" } in
  let p = ok (C.set_repository admin "demo" (Some r)) in
  Alcotest.(check (option string)) "set" (Some r.url) (Option.map (fun (r : V1.Project_info.repository) -> r.url) p.repository);
  Alcotest.(check (option string)) "read back" (Some "main")
    (Option.map (fun (r : V1.Project_info.repository) -> r.branch) (ok (C.project bob_c "demo")).repository);
  expect_api 403 (C.set_repository bob_c "demo" None);
  expect_api 400 (C.set_repository admin "demo" (Some { r with branch = "a..b" }));
  expect_api 400 (C.set_repository admin "demo" (Some { r with kind = "hg" }));
  let p = ok (C.set_repository admin "demo" None) in
  Alcotest.(check bool) "removed" true (p.repository = None)

(* Reviewers (§10.4): project admins set them, members of the project only;
   kept in coalesce.toml beside the repository. *)
let test_reviewers () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let h s = Result.get_ok (Handle.of_string s) in
  let names (p : V1.Project_info.t) = List.map Handle.to_string p.reviewers in
  Alcotest.(check (list string)) "none" [] (names (ok (C.project bob_c "demo")));
  Alcotest.(check (list string)) "set" [ "bob" ] (names (ok (C.set_reviewers admin "demo" [ h "bob" ])));
  Alcotest.(check (list string)) "read back" [ "bob" ] (names (ok (C.project bob_c "demo")));
  let r = { V1.Project_info.kind = "git"; url = "git@github.com:me/demo.git"; branch = "main" } in
  Alcotest.(check (list string)) "kept when the repository changes" [ "bob" ] (names (ok (C.set_repository admin "demo" (Some r))));
  expect_api 403 (C.set_reviewers bob_c "demo" []);
  (* The artifact limit too: project admins only (ydc9why4). *)
  expect_api 403 (C.set_max_artifacts bob_c "demo" 5);
  expect_api 400 (C.set_reviewers admin "demo" [ h "nobody" ]);
  ignore (ok (C.add_principal admin ~handle:(h "carol") ~kind:Human ()));
  expect_api 400 (C.set_reviewers admin "demo" [ h "carol" ]);
  Alcotest.(check (list string)) "cleared" [] (names (ok (C.set_reviewers admin "demo" [])))
  ;
  (* On tasks (§3.2): a new task takes the project's; only admins choose
     others or change them; a verdict comes with its message. *)
  ignore (ok (C.set_reviewers admin "demo" [ h "ilias" ]));
  let mk c title = (Option.get (ok (C.create_task c "demo" (Op.create ~title ~description:"x" ()))).task).task in
  let t = mk bob_c "Shed" in
  Alcotest.(check (list string)) "the project's" [ "ilias" ] (List.map Handle.to_string (Handle.Set.elements t.reviewers));
  (match C.create_task bob_c "demo" (Op.create ~title:"x" ~description:"x" ~reviewers:Handle.Set.empty ()) with
  | Error (C.Api { status = 403; _ }) -> ()
  | _ -> Alcotest.fail "a member chose reviewers");
  expect_api 403 (C.edit_task bob_c "demo" t.id { Op.empty_patch with reviewers = Some Handle.Set.empty });
  (* A subtask takes its parent's reviewers, not the project's: splitting a
     task does not escape its review (a7fbb3f9). *)
  let sensitive = mk bob_c "Sensitive" in
  ignore (ok (C.edit_task admin "demo" sensitive.id { Op.empty_patch with reviewers = Some (Handle.Set.of_list [ h "ilias"; h "bob" ]) }));
  let sub =
    (Option.get
       (ok (C.create_task bob_c "demo" (Op.create ~title:"Half" ~description:"x" ~parent:sensitive.id ())))
         .task)
      .task
  in
  Alcotest.(check (list string)) "the parent's" [ "bob"; "ilias" ] (List.map Handle.to_string (Handle.Set.elements sub.reviewers));
  ignore (ok (C.claim bob_c "demo" t.id ~steal:false));
  let v = Option.get (ok (C.complete bob_c "demo" t.id ~force:false ())).task in
  Alcotest.(check string) "submitted" "in_review" (Task.status_to_string (Task.status v.task));
  ignore (ok (C.review admin "demo" t.id ~approve:false ~body:"Paint it first." ()));
  let v = ok (C.task admin "demo" t.id) in
  Alcotest.(check string) "back" "in_progress" (Task.status_to_string (Task.status v.task));
  Alcotest.(check bool) "the verdict's message" true
    (List.exists
       (fun (e : Entry.t) -> e.kind = Entry.Message && e.body = "**Changes requested.**\n\nPaint it first.")
       (ok (C.entries admin "demo" (Entry.Task t.id))));
  (* Its owner told of it, the verdict and its message being one revision
     (84jyqfmf §3.3). *)
  Alcotest.(check bool) "the owner told" true
    (List.exists
       (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind = "message_posted" && List.assoc_opt "task" n.fields = Some (Id.to_string t.id))
       (ok (C.inbox bob_c)));
  expect_api 409 (C.review bob_c "demo" t.id ~approve:true ())

(* Leases and presence (§9.2): one agent host per principal; online while
   its lease is held; only the principal itself takes its lease. *)
let test_leases () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  ok (C.lease bob_c bob ~holder:"h1" ~host:"laptop (pid 1)" ~ttl:60);
  ok (C.lease bob_c bob ~holder:"h1" ~host:"laptop (pid 1)" ~ttl:60);
  (match C.lease bob_c bob ~holder:"h2" ~host:"desk (pid 2)" ~ttl:60 with
  | Error (C.Api { status = 409; message; _ }) ->
      let has sub = let n = String.length sub in let rec at i = i + n <= String.length message && (String.sub message i n = sub || at (i + 1)) in at 0 in
      Alcotest.(check bool) "says which host" true (has "laptop (pid 1)")
  | _ -> Alcotest.fail "a second holder was not refused");
  expect_api 403 (C.lease admin bob ~holder:"h3" ~host:"x" ~ttl:60);
  (* Kept in memory and shown with presence: bounded (hyvyfy85). *)
  expect_api 400 (C.lease bob_c bob ~holder:"h1" ~host:(String.make 257 'x') ~ttl:60);
  let online h = List.exists (fun (p : V1.Presence.t) -> Handle.equal p.handle h && p.online) (ok (C.presence admin)) in
  Alcotest.(check bool) "online" true (online bob);
  ok (C.release_lease bob_c bob ~holder:"h1");
  Alcotest.(check bool) "offline once released" false (online bob);
  ok (C.lease bob_c bob ~holder:"h2" ~host:"desk (pid 2)" ~ttl:60);
  Alcotest.(check bool) "another host then" true (online bob);
  (* Expiry, on the table itself (a lease lives 10 s at least over HTTP). *)
  let module L = Coalesce_server.Lease in
  let t = L.v () and stamp = Coalesce_core.Timestamp.of_string_exn "2026-11-20T10:00:00Z" in
  ignore (L.take t bob ~holder:"a" ~host:"a" ~ttl:60. ~now:0. ~stamp);
  Alcotest.(check bool) "held" true (Result.is_error (L.take t bob ~holder:"b" ~host:"b" ~ttl:60. ~now:30. ~stamp));
  Alcotest.(check bool) "lapsed: taken over" true (Result.is_ok (L.take t bob ~holder:"b" ~host:"b" ~ttl:60. ~now:61. ~stamp))

let test_restart_catch_up () =
  let base = Filename.temp_dir "coalesce-restart" "" in
  let data = Filename.concat base "data" in
  Fun.protect ~finally:(fun () -> rm_rf base) @@ fun () ->
  let admin_token = ref "" and bob_token = ref "" and a = ref (Id.of_string_exn "00000000") in
  with_server ~data (fun ~sw ~server ~token ~data:_ ->
      admin_token := Option.get token;
      let admin, bob_c = setup ~sw ~server ~token in
      ignore bob_c;
      bob_token := snd (ok (C.create_token admin bob ~name:"restart" ()));
      a := create admin "A" ~owner:bob;
      ignore (create admin "B" ~deps:[ !a ]));
  (* While the server is down, bob completes A by pushing to the store. *)
  Eio.Switch.run (fun _ ->
      let git = Git.v (Eio.Stdenv.process_mgr (env ())) ~git_dir:(Filename.concat data "projects/demo/store.git") in
      let store = Store.open_ ~sizes:Coalesce_core.Sizes.default ~principals:Store.anyone git ~branch:"coalesce" in
      let t = State.get (Store.snapshot store).state !a in
      let parent = (Store.snapshot store).commit in
      let tree =
        Git.write_tree git ~base:(Some parent)
          [ (Layout.task_file !a, Some (Task_file.print { t with state = Done { closure = { at = t.created_at; by = bob }; reason = Plain } })) ]
      in
      let who = { Git.name = "bob"; email = "bob@example.com"; date = "2026-11-12T10:00:00Z" } in
      let c = Git.commit_tree git ~tree ~parent:(Some parent) ~author:who ~committer:who ~message:"done\n" in
      ignore (Git.update_ref git ~ref_:"refs/heads/coalesce" ~old:(Some parent) ~new_:c));
  with_server ~data (fun ~sw ~server ~token:_ ~data:_ ->
      let admin = client ~sw ~server !admin_token in
      let kinds = List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) (ok (C.inbox admin)) in
      Alcotest.(check (list string)) "caught up" [ "prereq_done"; "task_done"; "task_ready" ] (List.sort compare kinds))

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
    Alcotest.(check string) "in progress" "in_progress" (Task.status_to_string (Task.status v.task));
    Alcotest.(check string) "single owner: the winner" name (Handle.to_string v.task.owner);
    let ops =
      List.filter_map (function V1.Timeline.Revision r -> r.op | Entry _ -> None) (ok (C.timeline admin "demo" a))
    in
    Alcotest.(check (list string)) "one claim commit" [ "create"; "claim" ] ops
  done;
  (* A revision's reason (ba0yx3ht), on the timeline: a completion's
     without force, a reopen's, a cancel's; none for the others. *)
  let r = create admin "Reasons" in
  ignore (ok (C.claim admin "demo" r ~steal:false));
  ignore (ok (C.complete admin "demo" r ~force:false ~reason:"Shipped as is." ()));
  ignore (ok (C.reopen admin "demo" r ~reason:"The build broke."));
  ignore (ok (C.cancel admin "demo" r ~reason:"Not needed after all."));
  let reasons =
    List.filter_map (function V1.Timeline.Revision rv -> Some (Option.value rv.op ~default:"?", rv.reason) | Entry _ -> None) (ok (C.timeline admin "demo" r))
  in
  Alcotest.(check (list (pair string (option string)))) "the reasons, by revision"
    [ ("create", None); ("claim", None); ("complete", Some "Shipped as is."); ("reopen", Some "The build broke."); ("cancel", Some "Not needed after all.") ]
    reasons;
  (* The previous owner is notified; claiming one's own in-progress task is a
     no-op; stealing works for a person, and is refused to an agent
     (qcx8sb59: another's started work is not its to take). *)
  let kinds = List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) (ok (C.inbox admin)) in
  Alcotest.(check bool) "ilias told of owner changes" true (List.mem "owner_changed" kinds);
  let a = create admin "Mine" in
  ignore (ok (C.claim bob_c "demo" a ~steal:false));
  Alcotest.(check bool) "no-op" true ((ok (C.claim bob_c "demo" a ~steal:false)).revision = None);
  expect_api ~reason:"not_yours" 403 (C.claim carol_c "demo" a ~steal:true);
  let r = ok (C.claim admin "demo" a ~steal:true) in
  Alcotest.(check string) "stolen, by a person" "ilias" (Handle.to_string (Option.get r.task).task.owner)

(* ---------- Live updates (SPEC §6.3) ---------- *)

let test_sse_decoder () =
  let d = Sse.decoder () in
  let pairs = List.map (fun (e : Sse.event) -> (e.event, e.data)) in
  let feed ?(d = d) s =
    match Sse.feed d s with
    | events, None -> pairs events
    | _, Some why -> Alcotest.failf "failed: %s" why
  in
  let pair = Alcotest.(list (pair string string)) in
  Alcotest.check pair "partial" [] (feed ": keep-alive\n\nevent: a\nda");
  Alcotest.check pair "completed" [ ("a", "x\ny") ] (feed "ta: x\r\ndata:y\r\n\r\n");
  Alcotest.check pair "default name, no data" [ ("message", "z") ] (feed "data: z\n\nevent: b\n\n");
  let e = { Sse.event = "n"; data = "1\n2" } in
  Alcotest.check pair "round trip" [ ("n", "1\n2") ] (feed (Sse.encode e));
  (* bgpv2ctd. An empty data line dispatches, with data "" (WHATWG HTML
     §9.2.6: its buffer is a line feed, not empty); a block without a data
     line does not. *)
  Alcotest.check pair "data: empty, dispatched" [ ("e", "") ] (feed "event: e\ndata:\n\n");
  Alcotest.check pair "no data line, not dispatched" [] (feed "event: x\n\n");
  (* A single leading BOM, ignored; split across chunks too; one later is
     the stream's. *)
  let d1 = Sse.decoder () in
  Alcotest.check pair "a leading BOM" [ ("message", "a") ] (feed ~d:d1 "\xEF\xBB\xBFdata: a\n\n");
  Alcotest.check pair "a BOM later: data" [ ("message", "\xEF\xBB\xBFb") ] (feed ~d:d1 "data: \xEF\xBB\xBFb\n\n");
  let d2 = Sse.decoder () in
  Alcotest.check pair "split: its first byte" [] (feed ~d:d2 "\xEF");
  Alcotest.check pair "split: the rest" [ ("message", "c") ] (feed ~d:d2 "\xBB\xBFdata: c\n\n");
  (* Begun like a BOM but not one: its byte is the stream's, so the line's
     field is "\xEFdata", not data (dropped, it would dispatch). *)
  let d3 = Sse.decoder () in
  Alcotest.check pair "begun like a BOM, not one: its byte kept" [] (feed ~d:d3 "\xEFdata: y\n\n");
  (* Bounded (1 MiB): a line past it fails the decoder for good, the events
     before still given, the rest ignored; an event's data likewise; one
     under the bound is fine. *)
  let chunks s = List.init ((String.length s + 4095) / 4096) (fun i -> String.sub s (i * 4096) (min 4096 (String.length s - (i * 4096)))) in
  let feed_all d s =
    List.fold_left
      (fun (got, failed) chunk ->
        match failed with
        | Some _ -> (got, failed)
        | None ->
            let events, failed = Sse.feed d chunk in
            (got @ pairs events, failed))
      ([], None) (chunks s)
  in
  let d4 = Sse.decoder () in
  let got, failed = feed_all d4 ("data: before\n\ndata: " ^ String.make Sse.max_line 'x' ^ "\n\ndata: after\n\n") in
  Alcotest.check pair "past the bound: the events before" [ ("message", "before") ] got;
  Alcotest.(check bool) "past the bound: failed, said" true (match failed with Some w -> String.length w > 0 | None -> false);
  Alcotest.(check bool) "and for good" true (match Sse.feed d4 "data: later\n\n" with [], Some _ -> true | _ -> false);
  let d5 = Sse.decoder () in
  let many = String.concat "" (List.init 20 (fun _ -> "data: " ^ String.make 60000 'y' ^ "\n")) ^ "\n" in
  let got, failed = feed_all d5 many in
  Alcotest.(check bool) "an event's data past the bound: failed, nothing dispatched" true (got = [] && failed <> None);
  let d6 = Sse.decoder () in
  let got, failed = feed_all d6 ("data: " ^ String.make (Sse.max_line - 10) 'z' ^ "\n\n") in
  Alcotest.(check bool) "under the bound: one event" true (failed = None && List.length got = 1)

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
      Alcotest.(check string) "owner_changed" "owner_changed" (V1.Notification.kind_to_string n.kind);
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
      Alcotest.(check int) "one stream" 1 (Coalesce_server.Live_hub.streams app.live));
  (* The client closed the connection: the server notices at a keep-alive. *)
  let rec gone n =
    if Coalesce_server.Live_hub.streams app.live > 0 then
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
      Alcotest.(check string) "unread replayed" "owner_changed" (V1.Notification.kind_to_string (notification next).kind));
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
  (match Git.For_tests.run repo [ "clone"; "--bare"; "--quiet"; store_dir data; clone ] with
  | 0, _, _ -> ()
  | _, _, err -> Alcotest.failf "clone: %s" err);
  let parent = Option.get (Git.rev_parse repo "refs/heads/coalesce") in
  let tree = Git.write_tree repo ~base:(Some parent) changes in
  let who = { Git.name = "bob"; email = "bob@example.com"; date = "2026-11-12T10:00:00Z" } in
  let c = Git.commit_tree repo ~tree ~parent:(Some parent) ~author:who ~committer:who ~message:"hand edit\n" in
  match Git.For_tests.run repo [ "--git-dir=" ^ clone; "push"; "--quiet"; store_dir data; (c :> string) ^ ":refs/heads/coalesce" ] with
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
  let done_a = { ta with state = Done { closure = { at = ta.created_at; by = bob }; reason = Plain } } in
  let c =
    match push_as_bob ~data [ (Layout.task_file a, Some (Task_file.print done_a)) ] with
    | Ok c -> c
    | Error err -> Alcotest.failf "valid push rejected:\n%s" err
  in
  (* No request touches the project: the server's poller picks the push up. *)
  let notes = ok (C.inbox ~wait:10 admin) in
  Alcotest.(check (list string)) "ilias notified" [ "prereq_done"; "task_done"; "task_ready" ]
    (List.sort compare (List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) notes));
  List.iter (fun (n : V1.Notification.t) -> Alcotest.(check string) "revision" (c :> string) n.revision) notes;
  ignore (ok (C.start admin "demo" b))

(* The server's sizes (vebfwbj9): served at /api; applied to a write over
   a lowered bound (a body, a count), to an artifact and to the request;
   carried by the hook, which refuses a push with them; an older hook
   without them checks with the defaults; a raised bound taken. *)
let test_sizes_setting () =
  let module S = Coalesce_core.Sizes in
  let sizes = match S.make [ (Body, 2048); (Labels, 4); (Artifact, 1024 * 1024); (Request, (1024 * 1024) + (64 * 1024)) ] with Ok s -> s | Error e -> Alcotest.fail e in
  with_server ~sizes @@ fun ~sw ~server ~token ~data ->
  let admin, bob_c = setup ~sw ~server ~token in
  Alcotest.(check (list (pair string int))) "served at /api" (S.to_assoc sizes) (S.to_assoc (ok (C.server_sizes bob_c)));
  let a = create admin "A" ~owner:bob in
  let refused what r ~sub = match r with Ok _ -> Alcotest.failf "%s: taken" what | Error e -> Alcotest.(check bool) (what ^ ": " ^ Format.asprintf "%a" C.pp_error e) true (contains ~sub (Format.asprintf "%a" C.pp_error e)) in
  refused "a post over 2 KiB" (C.post bob_c "demo" (Entry.Task a) Note (String.make 3000 'x')) ~sub:"longer than 2 KiB";
  ignore (ok (C.post bob_c "demo" (Entry.Task a) Note (String.make 2000 'x')));
  let labels n = Some (Task.String_set.of_list (List.init n (Printf.sprintf "l%d"))) in
  refused "five labels" (C.edit_task admin "demo" a { Op.empty_patch with labels = labels 5 }) ~sub:"labels: more than 4";
  ignore (ok (C.edit_task admin "demo" a { Op.empty_patch with labels = labels 4 }));
  refused "an artifact over 1 MiB" (C.put_artifact bob_c "demo" (Entry.Task a) "big.txt" (String.make ((1024 * 1024) + 1) 'x')) ~sub:"longer than 1 MiB";
  refused "a request over its bound" (C.put_artifact bob_c "demo" (Entry.Task a) "huge.txt" (String.make ((1024 * 1024) + (64 * 1024) + 1) 'x')) ~sub:"1088 KiB";
  (* The hook: the server's sizes in its script, a push past them refused. *)
  let script = In_channel.with_open_bin (hook_file data) In_channel.input_all in
  Alcotest.(check bool) "the hook carries them" true (contains ~sub:("--sizes " ^ Filename.quote (S.to_arg sizes)) script);
  let ta = (ok (C.task admin "demo" a)).task in
  let five = { ta with labels = Task.String_set.of_list (List.init 5 (Printf.sprintf "l%d")) } in
  (match push_as_bob ~data [ (Layout.task_file a, Some (Task_file.print five)) ] with
  | Ok _ -> Alcotest.fail "a push past the server's bound: taken"
  | Error err -> Alcotest.(check bool) ("refused by the hook: " ^ err) true (contains ~sub:"labels: more than 4" err));
  (* An older hook (no --sizes): the defaults, 32 labels. *)
  let arg = " --sizes " ^ Filename.quote (S.to_arg sizes) in
  let old =
    let i = let rec f i = if String.sub script i (String.length arg) = arg then i else f (i + 1) in f 0 in
    String.sub script 0 i ^ String.sub script (i + String.length arg) (String.length script - i - String.length arg)
  in
  Out_channel.with_open_bin (hook_file data) (fun oc -> output_string oc old);
  (match push_as_bob ~data [ (Layout.task_file a, Some (Task_file.print five)) ] with
  | Ok _ -> ()
  | Error err -> Alcotest.failf "an older hook, the defaults: refused: %s" err);
  ignore bob_c

(* A bound lowered over what the store holds (vebfwbj9): an entry over it,
   written under the defaults, does not refuse a later push that does
   not touch it (the push checks the entries it adds or changes), nor an
   edit elsewhere. *)
let test_sizes_lowered () =
  let module S = Coalesce_core.Sizes in
  let dir = Filename.temp_dir "coalesce-sizes" "" in
  let data = Filename.concat dir "data" in
  Fun.protect ~finally:(fun () -> rm_rf dir) @@ fun () ->
  let saved = ref None in
  with_server ~data (fun ~sw ~server ~token ~data:_ ->
      let admin, bob_c = setup ~sw ~server ~token in
      let a = create admin "A" ~owner:bob in
      ignore (ok (C.post bob_c "demo" (Entry.Task a) Note (String.make 3000 'x')));
      saved := Some (Option.get token, a));
  let token, a = Option.get !saved in
  let sizes = match S.make [ (Body, 2048) ] with Ok s -> s | Error e -> Alcotest.fail e in
  with_server ~data ~sizes @@ fun ~sw ~server ~token:_ ~data ->
  let admin = client ~sw ~server token in
  let ta = (ok (C.task admin "demo" a)).task in
  let labelled = { ta with labels = Task.String_set.singleton "l" } in
  (match push_as_bob ~data [ (Layout.task_file a, Some (Task_file.print labelled)) ] with
  | Ok _ -> ()
  | Error err -> Alcotest.failf "a push beside an old long entry: refused: %s" err);
  ignore (ok (C.edit_task admin "demo" a { Op.empty_patch with title = Some "A, again" }))

(* A raised bound: taken where the default would refuse. *)
let test_sizes_raised () =
  let module S = Coalesce_core.Sizes in
  let sizes = match S.make [ (Body, 96 * 1024) ] with Ok s -> s | Error e -> Alcotest.fail e in
  with_server ~sizes @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let a = create admin "A" ~owner:bob in
  ignore (ok (C.post bob_c "demo" (Entry.Task a) Note (String.make (80 * 1024) 'x')))

(* Notification kinds as a type (rgt4g15b): every known kind round-trips
   by its API name; a newer server's kind is kept, by name. *)
let test_notification_kinds () =
  List.iter
    (fun n ->
      let k = V1.Notification.Known n in
      Alcotest.(check bool) (Event.Name.to_string n) true (V1.Notification.kind_of_string (V1.Notification.kind_to_string k) = k))
    Event.Name.all;
  Alcotest.(check int) "fifteen (review_task_changed, qcx8sb59)" 15 (List.length Event.Name.all);
  let j =
    Yojson.Safe.from_string
      {|{"id":"c-0","project":"demo","revision":"c","at":"2026-11-24T10:00:00Z","kind":"newer_kind","message":"m"}|}
  in
  let n = V1.Notification.of_json j in
  Alcotest.(check bool) "unknown, kept" true (n.kind = V1.Notification.Unknown "newer_kind");
  Alcotest.(check string) "and written back the same" "newer_kind"
    (match V1.Notification.to_json n with `Assoc l -> (match List.assoc "kind" l with `String s -> s | _ -> "") | _ -> "")

(* A task's readiness as a type (rgt4g15b): each known one round-trips by
   its name; a newer server's is kept, by name, and is not ready; the
   task list's filter refuses a readiness it does not know. *)
let test_readiness () =
  let module T = V1.Task_view in
  List.iter
    (fun r -> Alcotest.(check bool) (State.Readiness.to_string r) true (T.readiness_of_string (T.readiness_to_string (T.Known r)) = T.Known r))
    State.Readiness.[ Ready; Blocked; Broken ];
  Alcotest.(check bool) "unknown, kept" true (T.readiness_of_string "pending" = T.Unknown "pending");
  Alcotest.(check bool) "ready" true (T.is_ready (Some (T.Known Ready)));
  List.iter
    (fun r -> Alcotest.(check bool) "not ready" false (T.is_ready r))
    [ Some (T.Known Blocked); Some (T.Known Broken); Some (T.Unknown "pending"); Some (T.Unknown "Ready"); None ];
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  let a = create admin "A" in
  let _ = create admin "B" ~deps:[ a ] in
  let titles r = List.map (fun (v : V1.Task_view.t) -> v.task.title) (ok (C.tasks admin "demo" { C.no_filter with readiness = Some r })) in
  Alcotest.(check (list string)) "ready" [ "A" ] (titles State.Readiness.Ready);
  Alcotest.(check (list string)) "blocked" [ "B" ] (titles State.Readiness.Blocked);
  (* The client sends only a known value (a type); the server still
     refuses another, asked by hand. *)
  let http = Cohttp_eio.Client.make ~https:None (Eio.Stdenv.net (env ())) in
  let resp, _ =
    Cohttp_eio.Client.call http ~sw
      ~headers:(Http.Header.of_list [ ("authorization", "Bearer " ^ Option.get token) ])
      `GET (Uri.of_string (server ^ "/api/v1/projects/demo/tasks?readiness=nope"))
  in
  Alcotest.(check int) "an unknown readiness: 400" 400 (Http.Status.to_int (Http.Response.status resp))

(* The timeline paged (j8kjmqq1): the latest [limit] items, the total, and
   the cursor of the page before; a cursor names an item, so an entry
   pushed since with an earlier time comes in the next page, once, and
   nothing is skipped. *)
let test_timeline_pages () =
  with_server @@ fun ~sw ~server ~token ~data ->
  let admin, _ = setup ~sw ~server ~token in
  let a = create admin "A" ~owner:bob in
  for k = 1 to 5 do ignore (ok (C.post admin "demo" (Entry.Task a) Note (Printf.sprintf "note %d" k))) done;
  let body = function V1.Timeline.Entry e -> Some e.body | V1.Timeline.Revision _ -> None in
  let all = (ok (C.context admin "demo" a)).timeline in
  let first = ok (C.context ~limit:2 admin "demo" a) in
  Alcotest.(check int) "the total" (List.length all) first.timeline_total;
  Alcotest.(check (list (option string))) "the latest two" [ Some "note 4"; Some "note 5" ] (List.map body first.timeline);
  let earlier = Option.get first.timeline_earlier in
  expect_api 400 (C.context ~before:"e:nope" admin "demo" a);
  (* Pushed since: an entry dated before every note (2026-11-12). *)
  let old = Entry.stored ~via_host:false ~author:bob ~at:(Timestamp.of_string_exn "2026-11-12T10:00:00Z") ~kind:Note ~choices:[] ~resolves:false "pushed, older" in
  (match push_as_bob ~data [ (Layout.entries_dir (Entry.Task a) ^ "/20261112T100000Z-a1b2.md", Some (Entry_file.print old)) ] with
  | Ok _ -> ()
  | Error e -> Alcotest.failf "push: %s" e);
  let rest = ok (C.context ~limit:1000 ~before:earlier admin "demo" a) in
  let seen = List.filter_map body (first.timeline @ rest.timeline) in
  Alcotest.(check int) "the pushed one, once" 1 (List.length (List.filter (( = ) "pushed, older") seen));
  Alcotest.(check (list string)) "every note once, none skipped" [ "note 1"; "note 2"; "note 3"; "note 4"; "note 5" ]
    (List.sort compare (List.filter (fun b -> String.starts_with ~prefix:"note" b) seen));
  Alcotest.(check bool) "nothing before the first page" true (rest.timeline_earlier = None);
  (* The timeline route pages the same way. *)
  Alcotest.(check int) "timeline ?limit" 2 (List.length (ok (C.timeline ~limit:2 admin "demo" a)))

(* The bounded bundle at the source (j8kjmqq1): with bounded=true, what
   the server sends is bounded, section by section, with the totals; without
   it, everything, as before. *)
let test_bounded_context () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  (* A chain of 25 enclosing tasks. *)
  let leaf = ref (create admin "level 0") in
  for k = 1 to 25 do leaf := create admin (Printf.sprintf "level %d" k) ~parent:!leaf done;
  let deep = ok (C.bundle admin "demo" !leaf) in
  Alcotest.(check (pair int int)) "20 of 25 ancestors" (20, 25) (List.length deep.ancestors, deep.ancestors_total);
  Alcotest.(check string) "the nearest, last" "level 24" (List.nth deep.ancestors 19).of_.title;
  Alcotest.(check int) "all 20 described (short)" 20 (List.length (List.filter (fun (a : V1.Bundle.ancestor) -> a.description_ <> None) deep.ancestors));
  (* 55 subtasks: 50 sent, without their descriptions. *)
  let a = create admin "Many" in
  for k = 1 to 55 do ignore (create admin (Printf.sprintf "sub %d" k) ~parent:a) done;
  let text = String.make (40 * 1024) 'x' in
  List.iter (fun n -> ignore (ok (C.put_artifact admin "demo" (Entry.Task a) n text))) [ "a.txt"; "b.txt"; "c.txt" ];
  let b = ok (C.bundle ~inline:true admin "demo" a) in
  (* By their line: no description in the type (V1.Bundle.line). *)
  Alcotest.(check (pair int int)) "50 of 55 subtasks" (50, 55) (List.length b.children, b.children_total);
  Alcotest.(check int) "three files" 3 b.artifacts_total;
  Alcotest.(check int) "one inlined, within 64 KiB" 1 (List.length (List.filter (fun (_, c) -> c <> None) b.artifacts));
  (* Without bounded: everything. *)
  let all = ok (C.context ~inline:true admin "demo" a) in
  Alcotest.(check int) "all subtasks" 55 (List.length all.children);
  Alcotest.(check bool) "with descriptions" true (List.for_all (fun (v : V1.Task_view.t) -> v.task.description <> "") all.children);
  Alcotest.(check int) "all inlined" 3 (List.length (List.filter (fun (_, c) -> c <> None) all.artifacts));
  (* Sizes known before reading (ls-tree -l): one over 64 KiB is listed,
     not inlined, either way; one that fits exactly is. *)
  ignore (ok (C.put_artifact admin "demo" (Entry.Task a) "big.txt" (String.make (100 * 1024) 'y')));
  let small = create admin "Small" in
  ignore (ok (C.put_artifact admin "demo" (Entry.Task small) "exact.txt" (String.make (64 * 1024) 'z')));
  let all = ok (C.context ~inline:true admin "demo" a) in
  Alcotest.(check bool) "big: listed, not inlined" true (List.assoc_opt "big.txt" all.artifacts = Some None);
  Alcotest.(check int) "the others still" 3 (List.length (List.filter (fun (_, c) -> c <> None) all.artifacts));
  let s = ok (C.bundle ~inline:true admin "demo" small) in
  Alcotest.(check bool) "64 KiB exactly: inlined" true
    (match List.assoc_opt "exact.txt" s.artifacts with Some (Some c) -> String.length c = 64 * 1024 | _ -> false)

(* The bounded bundle under 1 MiB by measure (vebfwbj9): a task whose
   every section is at its largest ([body] bodies: description,
   acceptance, three pinned entries, a log of such entries; 20 enclosing
   tasks with long titles; 150 listed ones; 100 artifacts with long names,
   some inlined). Returns the bundle and its encoded size. *)
let corner_bundle ~sw ~server ~token ~body =
  let admin, _ = setup ~sw ~server ~token in
  let title = String.concat "" (List.init 200 (fun _ -> "\u{1F600}")) in
  let text c = String.make body c in
  let mk ?parent ?(deps = []) ?acceptance t d =
    (Option.get (ok (C.create_task admin "demo" (Op.create ~title:t ~description:d ?parent ~depends_on:(Id.Set.of_list deps) ?acceptance ()))).task).task.id
  in
  let rec chain parent k = if k = 0 then parent else chain (Some (mk ?parent title (String.make 3000 'a'))) (k - 1) in
  let top = chain None 20 in
  let prereqs = List.init 50 (fun _ -> mk title "p") in
  let t = mk ?parent:top ~deps:prereqs ~acceptance:(text 'c') title (text 'd') in
  List.iter (fun _ -> ignore (mk ~deps:[ t ] title "d")) (List.init 50 Fun.id);
  List.iter (fun _ -> ignore (mk ~parent:t title "s")) (List.init 50 Fun.id);
  (* The kept ones, old: a handoff, a decision, a question. *)
  ignore (ok (C.post admin "demo" (Entry.Task t) Handoff (text 'h')));
  ignore (ok (C.post admin "demo" (Entry.Task t) Decision (text 'k')));
  ignore (ok (C.post ~choices:[ "yes"; "no" ] admin "demo" (Entry.Task t) Question ("@bob " ^ String.make (body - 5) 'q')));
  List.iter (fun k -> ignore (ok (C.post admin "demo" (Entry.Task t) Note (String.make body (Char.chr (65 + (k mod 26))))))) (List.init 12 Fun.id);
  let seg c = String.make 250 c in
  List.iteri
    (fun k () ->
      let path = Printf.sprintf "%s/%s/%s/%03d%s.txt" (seg 'x') (seg 'y') (seg 'z') k (String.make 240 'w') in
      ignore (ok (C.put_artifact admin "demo" (Entry.Task t) path (if k < 3 then String.make (21 * 1024) 'i' else "s"))))
    (List.init 100 (fun _ -> ()));
  let b = ok (C.bundle ~inline:true admin "demo" t) in
  (admin, t, b, String.length (Yojson.Safe.to_string (V1.Bundle.to_json b)))

let test_bundle_corners () =
  let module S = Coalesce_core.Sizes in
  let body = snd (S.bounds Body) in
  let sizes = match S.make [ (Body, body) ] with Ok s -> s | Error e -> Alcotest.fail e in
  with_server ~sizes @@ fun ~sw ~server ~token ~data:_ ->
  let admin, t, b, n = corner_bundle ~sw ~server ~token ~body in
  Alcotest.(check bool) (Printf.sprintf "under 1 MiB at the corners (%d bytes)" n) true (n <= 1024 * 1024);
  Alcotest.(check int) "the three kept" 3 (List.length b.timeline_pinned);
  Alcotest.(check (pair int int)) "lists: 50 each" (50, 50) (List.length b.prerequisites, List.length b.children);
  (* The log cut, and paged on from its cursor. *)
  let cursor = match b.timeline_earlier with Some c -> c | None -> Alcotest.fail "no cursor" in
  let page = ok (C.context ~inline:true ~limit:100 ~max_bytes:(192 * 1024) ~pinned:true admin "demo" t) in
  Alcotest.(check bool)
    (Printf.sprintf "the log cut: %d of its page's %d" (List.length b.timeline) (List.length page.timeline))
    true
    (List.length b.timeline < List.length page.timeline);
  let older = ok (C.bundle ~inline:true ~before:cursor admin "demo" t) in
  Alcotest.(check bool) "the page before it" true (older.timeline <> [] && older.timeline <> b.timeline)

(* At today's sizes the cut does not fire: every section at its own
   bound, the bundle is what the sections give (SPEC §5.3). *)
let test_bundle_defaults () =
  let body = Coalesce_core.Sizes.(get default Body) in
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, t, b, n = corner_bundle ~sw ~server ~token ~body in
  Alcotest.(check bool) (Printf.sprintf "under 1 MiB (%d bytes)" n) true (n <= 1024 * 1024);
  let page = ok (C.context ~inline:true ~limit:100 ~max_bytes:(192 * 1024) ~pinned:true admin "demo" t) in
  Alcotest.(check int) "the log as its page gives it" (List.length page.timeline) (List.length b.timeline);
  Alcotest.(check (option string)) "the same cursor" page.timeline_earlier b.timeline_earlier;
  Alcotest.(check int) "the three kept" 3 (List.length b.timeline_pinned);
  (* Three of 21 KiB and 97 of a byte: all within the 64 KiB, none cut. *)
  Alcotest.(check int) "inlined as within 64 KiB, none cut" 100 (List.length (List.filter (fun (_, c) -> c <> None) b.artifacts))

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
  ignore (Git.For_tests.output git [ "config"; "--unset"; "core.hooksPath" ]);
  with_server ~data (fun ~sw:_ ~server:_ ~token:_ ~data:_ ->
      Alcotest.(check bool) "hook reinstalled" true (Sys.file_exists (hook_file data));
      Alcotest.(check (option string)) "hooks path" (Some "hooks") (Git.get_config git "core.hooksPath");
      match push_as_bob ~data [ (Layout.project_file, None) ] with
      | Ok _ -> Alcotest.fail "push removing coalesce.toml accepted"
      | Error err -> Alcotest.(check bool) ("rejected: " ^ err) true (contains ~sub:"push rejected" err))

(* A damaged publication cursor (rgt4g15b, oids): its content is checked
   as an object id before git sees it; one that is not is restarted from
   the head, and the server starts. *)
let test_damaged_cursor () =
  let base = Filename.temp_dir "coalesce-cursor" "" in
  let data = Filename.concat base "data" in
  Fun.protect ~finally:(fun () -> rm_rf base) @@ fun () ->
  with_server ~data (fun ~sw ~server ~token ~data:_ -> ignore (setup ~sw ~server ~token));
  let cursor = Filename.concat data "projects/demo/cursor" in
  Out_channel.with_open_bin cursor (fun oc -> output_string oc "--output=/tmp/x\n");
  with_server ~data (fun ~sw:_ ~server:_ ~token:_ ~data:_ ->
      let git = Git.v (Eio.Stdenv.process_mgr (env ())) ~git_dir:(store_dir data) in
      let head = Option.get (Git.rev_parse git "refs/heads/coalesce") in
      Alcotest.(check string) "restarted from the head" ((head :> string) ^ "\n") (In_channel.with_open_bin cursor In_channel.input_all))

(* A commit on the branch of [project]'s store, written to it directly: no
   hook checks it. *)
let commit_directly ~data project changes =
  let git = Git.v (Eio.Stdenv.process_mgr (env ())) ~git_dir:(Filename.concat data (Printf.sprintf "projects/%s/store.git" project)) in
  let parent = Option.get (Git.rev_parse git "refs/heads/coalesce") in
  let tree = Git.write_tree git ~base:(Some parent) changes in
  let who = { Git.name = "bob"; email = "bob@example.com"; date = "2026-11-12T10:00:00Z" } in
  let c = Git.commit_tree git ~tree ~parent:(Some parent) ~author:who ~committer:who ~message:"by hand\n" in
  ignore (Git.update_ref git ~ref_:"refs/heads/coalesce" ~old:(Some parent) ~new_:c);
  (c :> string)

(* What is wrong with each project, when the server does not start. *)
let start_stopped data =
  match
    Http_server.make_app ~sizes:Coalesce_core.Sizes.default (env ()) (Datadir.v data) ~hook_exe:(coalesce_exe ())
  with
  | _ -> Alcotest.fail "started"
  | exception Coalesce_server.Publish.Broken b -> b

let not_opened data =
  match start_stopped data with Not_opened l -> l | Not_caught_up { project; _ } -> Alcotest.failf "%s opened, not caught up" project

let read_file f = In_channel.with_open_bin f In_channel.input_all
let toml_of ~data project =
  let git = Git.v (Eio.Stdenv.process_mgr (env ())) ~git_dir:(Filename.concat data (Printf.sprintf "projects/%s/store.git" project)) in
  Option.get (Git.show git (Option.get (Git.rev_parse git "refs/heads/coalesce")) Layout.project_file)

(* Projects that cannot be opened stop the start (4sh91ayx): every one is
   named, and nothing is published, not even of a sound one among them; once
   repaired, the server starts and publishes. *)
let test_broken_projects () =
  let base = Filename.temp_dir "coalesce-broken" "" in
  let data = Filename.concat base "data" in
  Fun.protect ~finally:(fun () -> rm_rf base) @@ fun () ->
  let admin_token = ref "" and a = ref (Id.of_string_exn "00000000") in
  with_server ~data (fun ~sw ~server ~token ~data:_ ->
      admin_token := Option.get token;
      let admin = client ~sw ~server !admin_token in
      ignore (ok (C.create_project admin ~id:"attic" ~name:"Attic"));
      let admin, _ = setup ~sw ~server ~token in
      ignore (ok (C.create_project admin ~id:"shed" ~name:"Shed"));
      a := create admin "A" ~owner:bob);
  let git = Git.v (Eio.Stdenv.process_mgr (env ())) ~git_dir:(store_dir data) in
  let t = State.get (Store.snapshot (Store.open_ ~sizes:Coalesce_core.Sizes.default ~principals:Store.anyone git ~branch:"coalesce")).state !a in
  ignore
    (commit_directly ~data "demo"
       [ (Layout.task_file !a, Some (Task_file.print { t with state = Done { closure = { at = t.created_at; by = bob }; reason = Plain } })) ]);
  let attic = toml_of ~data "attic" in
  ignore (commit_directly ~data "attic" [ (Layout.project_file, Some "name = \n") ]);
  let shed = Filename.concat data "projects/shed/store.git" in
  Sys.rename shed (shed ^ ".away");
  let cursor = Filename.concat data "projects/demo/cursor" in
  let before = read_file cursor in
  (match List.sort compare (not_opened data) with
  | [ ("attic", p); ("shed", q) ] ->
      Alcotest.(check bool) ("the file named: " ^ p) true (contains ~sub:"invalid coalesce.toml" p);
      Alcotest.(check bool) ("the directory named: " ^ q) true (contains ~sub:"projects/shed/store.git" q)
  | l -> Alcotest.failf "broken: %s" (String.concat ", " (List.map fst l)));
  Alcotest.(check string) "the sound one not published" before (read_file cursor);
  ignore (commit_directly ~data "attic" [ (Layout.project_file, Some attic) ]);
  Sys.rename (shed ^ ".away") shed;
  with_server ~data (fun ~sw ~server ~token:_ ~data:_ ->
      let kinds = List.map (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind) (ok (C.inbox (client ~sw ~server !admin_token))) in
      Alcotest.(check (list string)) "published once repaired" [ "task_done" ] kinds)

(* A cursor that the store cannot start from does not stop the start
   (4sh91ayx). A store broken while the server runs has its cursor at the
   broken revision: repaired by a later one, it starts, from the head, and
   publishes what follows. So with a cursor that names no commit. Git failing
   there otherwise stops it, the cursor kept. *)
let test_unusable_cursor () =
  let base = Filename.temp_dir "coalesce-cursor" "" in
  let data = Filename.concat base "data" in
  Fun.protect ~finally:(fun () -> rm_rf base) @@ fun () ->
  let cursor = Filename.concat data "projects/demo/cursor" in
  let admin_token = ref "" and bob_token = ref "" and broken = ref "" and good = ref "" in
  with_server ~data (fun ~sw ~server ~token ~data:_ ->
      admin_token := Option.get token;
      let admin, _ = setup ~sw ~server ~token in
      bob_token := snd (ok (C.create_token admin bob ~name:"cursor" ()));
      good := toml_of ~data "demo";
      broken := commit_directly ~data "demo" [ (Layout.project_file, Some "name = \n") ];
      Coalesce_server.App.sync_all (Option.get !app_ref));
  Alcotest.(check string) "the cursor at the broken revision" (!broken ^ "\n") (read_file cursor);
  Alcotest.(check (list string)) "stopped, broken" [ "demo" ] (List.map fst (not_opened data));
  let starts_from_head what =
    with_server ~data (fun ~sw ~server ~token:_ ~data:_ ->
        let admin = client ~sw ~server !admin_token and bob_c = client ~sw ~server !bob_token in
        let git = Git.v (Eio.Stdenv.process_mgr (env ())) ~git_dir:(store_dir data) in
        Alcotest.(check string) (what ^ ": from the head") ((Option.get (Git.rev_parse git "refs/heads/coalesce") :> string) ^ "\n") (read_file cursor);
        let t = create admin what ~owner:bob in
        ignore (ok (C.claim bob_c "demo" t ~steal:false));
        ignore (ok (C.complete bob_c "demo" t ~force:false ()));
        Alcotest.(check bool) (what ^ ": what follows, published") true
          (List.exists (fun (n : V1.Notification.t) -> contains ~sub:(Id.to_string t) n.message && V1.Notification.kind_to_string n.kind = "task_done") (ok (C.inbox admin))))
  in
  ignore (commit_directly ~data "demo" [ (Layout.project_file, Some !good) ]);
  starts_from_head "repaired";
  Out_channel.with_open_bin cursor (fun oc -> output_string oc (String.make 40 'a' ^ "\n"));
  starts_from_head "no commit";
  (* A file of the cursor's revision gone from the store, the head whole. *)
  let at = commit_directly ~data "demo" [ (Layout.project_file, Some (!good ^ "# kept for the cursor\n")) ] in
  ignore (commit_directly ~data "demo" [ (Layout.project_file, Some !good) ]);
  Out_channel.with_open_bin cursor (fun oc -> output_string oc (at ^ "\n"));
  let git = Git.v (Eio.Stdenv.process_mgr (env ())) ~git_dir:(store_dir data) in
  let blob = String.trim (Git.For_tests.output git [ "rev-parse"; at ^ ":" ^ Layout.project_file ]) in
  let file = Filename.concat (store_dir data) (Printf.sprintf "objects/%s/%s" (String.sub blob 0 2) (String.sub blob 2 38)) in
  Sys.rename file (file ^ ".away");
  (match start_stopped data with
  | Not_caught_up c ->
      Alcotest.(check (pair string string)) "demo, and its cursor's file" ("demo", cursor) (c.project, c.cursor);
      Alcotest.(check bool) ("the object named: " ^ c.problem) true (contains ~sub:(blob ^ " is missing") c.problem)
  | Not_opened _ -> Alcotest.fail "not opened");
  Alcotest.(check string) "the cursor kept" (at ^ "\n") (read_file cursor);
  Sys.rename cursor (cursor ^ ".away");
  starts_from_head "the cursor moved away"

(* Agent profiles (§9.2, Profiles): created, replaced and deleted by server
   admins, read by anyone; checked; named by agent principals, at creation
   or later by a server admin or the agent's sponsor; not deleted while in
   use. *)
let test_profiles () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let prof ?(permissions = `Auto) ?(egress_allow = []) name =
    Result.get_ok
      (V1.Profile.make ~name ~runtime:Sandbox ~agent:"claude" ~image:"localhost/abscind-coalesce-dev:latest" ~permissions ~egress_allow ())
  in
  Alcotest.(check int) "none" 0 (List.length (ok (C.profiles admin)));
  ignore (ok (C.put_profile admin (prof ~egress_allow:[ "opam.ocaml.org" ] "dev")));
  expect_api 403 (C.put_profile bob_c (prof "mine"));
  (* Checked by the server too, whatever a client sends (csdm1w1t: a
     client cannot build one, so sent as raw JSON). *)
  let raw name fields =
    match C.For_tests.json_body admin `PUT [ "profiles"; name ] ("{" ^ fields ^ "}") with
    | Ok (status, _) -> status
    | Error e -> Alcotest.failf "raw put: %a" C.pp_error e
  in
  Alcotest.(check int) "a bad name" 400 (raw "Bad%20Name" {|"agent":"claude"|});
  Alcotest.(check int) "a policy that is none" 400 (raw "x" {|"permissions":"sometimes"|});
  Alcotest.(check int) "local without a command" 400 (raw "x" {|"runtime":"local"|});
  Alcotest.(check int) "not an egress pattern" 400 (raw "x" {|"egress_allow":["a b"]|});
  Alcotest.(check int) "an image with a space" 400 (raw "x" {|"image":"a b"|});
  Alcotest.(check int) "an agent starting with -" 400 (raw "x" {|"agent":"-x"|});
  Alcotest.(check int) "a command on two lines" 400 (raw "x" {|"runtime":"local","command":"a\nb"|});
  (* Replaced whole. *)
  ignore (ok (C.put_profile admin (prof ~permissions:`Ask "dev")));
  let p = ok (C.profile bob_c "dev") in
  Alcotest.(check string) "replaced, read by anyone" "ask" (V1.Profile.policy_to_string p.permissions);
  Alcotest.(check (list string)) "whole" [] p.egress_allow;
  expect_api 404 (C.profile admin "nope");
  (* Named by agents. *)
  let carol = Result.get_ok (Handle.of_string "carol") and dave = Result.get_ok (Handle.of_string "dave") in
  ignore (ok (C.add_principal admin ~handle:carol ~kind:Human ()));
  ignore (ok (C.add_principal admin ~handle:dave ~kind:Agent ~sponsor:carol ~profile:"dev" ()));
  Alcotest.(check (option string)) "at creation" (Some "dev")
    (List.find (fun (x : V1.Principal.t) -> Handle.equal x.handle dave) (ok (C.principals admin))).profile;
  expect_api 400 (C.add_principal admin ~handle:(Result.get_ok (Handle.of_string "erin")) ~kind:Agent ~profile:"nope" ());
  expect_api 400 (C.add_principal admin ~handle:(Result.get_ok (Handle.of_string "fred")) ~kind:Human ~profile:"dev" ());
  (* By the sponsor, among existing profiles; not by others. *)
  ignore (ok (C.put_profile admin (prof "strict")));
  let _, carol_token = ok (C.create_token admin carol ~name:"t" ()) in
  let carol_c = client ~sw ~server carol_token in
  Alcotest.(check (option string)) "sponsor chooses" (Some "strict") (ok (C.set_profile carol_c dave (Some "strict"))).profile;
  expect_api 400 (C.set_profile carol_c dave (Some "nope"));
  expect_api 403 (C.set_profile bob_c dave None);
  expect_api 403 (C.put_profile carol_c (prof "carols"));
  (* Not deleted while in use. *)
  expect_api ~reason:"in_use" 409 (C.delete_profile admin "strict");
  ignore (ok (C.set_profile admin dave None));
  ignore (ok (C.delete_profile admin "strict"));
  Alcotest.(check (list string)) "deleted" [ "dev" ] (List.map (fun (x : V1.Profile.entry) -> x.entry_name) (ok (C.profiles admin)))

(* A stored profile that breaks a rule made since (csdm1w1t): the server
   starts, lists it with why, answers 409 for it (so no host is handed it),
   and saves it back unchanged. And Profile.make refuses each rule. *)
let test_profile_stored_invalid () =
  let check_refused what r = Alcotest.(check bool) what true (Result.is_error r) in
  let mk ?(runtime = V1.Profile.Sandbox) ?(agent = "claude") ?image ?command ?model ?(egress_allow = []) name =
    V1.Profile.make ~name ~runtime ~agent ?image ?command ~permissions:`Auto ~egress_allow ?model ()
  in
  check_refused "a bad name" (mk "Bad Name");
  check_refused "local, no command" (mk ~runtime:Local "x");
  check_refused "a command on two lines" (mk ~runtime:Local ~command:"a\nb" "x");
  check_refused "an agent with a space" (mk ~agent:"a b" "x");
  check_refused "an image starting with -" (mk ~image:"-x" "x");
  check_refused "a model too long" (mk ~model:(String.make 201 'm') "x");
  check_refused "not a pattern" (mk ~egress_allow:[ "a b" ] "x");
  Alcotest.(check bool) "a local one, with a shell command" true (Result.is_ok (mk ~runtime:Local ~command:"npx -y agent | tee log" "x"));
  let base = Filename.temp_dir "coalesce-profile" "" in
  let data = Filename.concat base "data" in
  Fun.protect ~finally:(fun () -> rm_rf base) @@ fun () ->
  let admin_token = ref "" in
  with_server ~data (fun ~sw ~server ~token ~data:_ ->
      admin_token := Option.get token;
      let admin = client ~sw ~server !admin_token in
      ignore (ok (C.put_profile admin (Result.get_ok (mk ~image:"img" "old")))));
  (* Between the runs: its image as a rule made since refuses it. *)
  let file = Filename.concat data "registry.json" in
  let j = Yojson.Safe.from_file file in
  let edit = function
    | `Assoc l ->
        `Assoc
          (List.map
             (function
               | "profiles", `List ps ->
                   ( "profiles",
                     `List
                       (List.map
                          (function
                            | `Assoc f -> `Assoc (List.map (function "image", _ -> ("image", `String "a b") | kv -> kv) f)
                            | p -> p)
                          ps) )
               | kv -> kv)
             l)
    | j -> j
  in
  Yojson.Safe.to_file file (edit j);
  with_server ~data (fun ~sw ~server ~token:_ ~data:_ ->
      let admin = client ~sw ~server !admin_token in
      (match ok (C.profiles admin) with
      | [ { V1.Profile.entry_name = "old"; profile = Error why } ] -> Alcotest.(check bool) ("listed with why: " ^ why) true (contains ~sub:"image" why)
      | _ -> Alcotest.fail "not listed as invalid");
      expect_api ~reason:"invalid_profile" 409 (C.profile admin "old");
      (* Another write saves the registry: the invalid one stays as it was. *)
      ignore (ok (C.put_profile admin (Result.get_ok (mk "new")))));
  Alcotest.(check bool) "saved back unchanged" true (contains ~sub:{|"image": "a b"|} (In_channel.with_open_bin file In_channel.input_all))

(* registry.json's own format (p1b90ps1): a file with every field, read and
   written back byte for byte (the encoder matched the old writer on a live
   registry); its invalid profile kept as it was; and what the strict
   reader refuses: a newer version, an unknown field, a restriction or a
   disabled that does not decode (fail closed). *)
let test_registry_file () =
  let module F = Coalesce_server.Registry_file in
  let golden = In_channel.with_open_bin "registry_golden.json" In_channel.input_all in
  let j = Yojson.Safe.from_string golden in
  let c = F.of_json j in
  Alcotest.(check string) "byte for byte" golden (J.to_pretty_string (F.to_json ~server_id:(Option.get c.server_id) c) ^ "\n");
  Alcotest.(check bool) "the invalid profile kept, with why" true
    (List.exists (function F.Invalid { name = "old"; _ } -> true | _ -> false) c.profiles);
  Alcotest.(check bool) "the restriction read" true
    (List.exists (fun (t : F.token) -> t.projects = Some [ "demo" ] && t.role_cap = Some V1.Role.Member) c.tokens);
  (* Each mutation of the golden file, refused. *)
  let set_in path v j =
    let rec go path j =
      match (path, j) with
      | [], _ -> v
      | `K k :: rest, `Assoc l -> `Assoc (if List.mem_assoc k l then List.map (fun (k', x) -> if k' = k then (k', go rest x) else (k', x)) l else l @ [ (k, go rest `Null) ])
      | `I i :: rest, `List l -> `List (List.mapi (fun n x -> if n = i then go rest x else x) l)
      | _ -> j
    in
    go path j
  in
  let drop_in path k j =
    let rec go path j =
      match (path, j) with
      | [], `Assoc l -> `Assoc (List.remove_assoc k l)
      | `K k' :: rest, `Assoc l -> `Assoc (List.map (fun (a, x) -> if a = k' then (a, go rest x) else (a, x)) l)
      | `I i :: rest, `List l -> `List (List.mapi (fun n x -> if n = i then go rest x else x) l)
      | _ -> j
    in
    go path j
  in
  let refused what j' =
    match F.of_json j' with _ -> Alcotest.failf "%s: read" what | exception J.Error _ -> ()
  in
  refused "a newer version" (set_in [ `K "version" ] (`Int 2) j);
  refused "an unknown field at the top" (set_in [ `K "extra" ] (`Int 1) j);
  refused "an unknown field in a principal" (set_in [ `K "principals"; `I 0; `K "nickname" ] (`String "x") j);
  refused "an unknown field in a token" (set_in [ `K "tokens"; `I 1; `K "scope" ] (`String "x") j);
  refused "a token's projects null" (set_in [ `K "tokens"; `I 1; `K "projects" ] `Null j);
  refused "a token's projects not a list" (set_in [ `K "tokens"; `I 1; `K "projects" ] (`String "demo") j);
  refused "a token's role_cap not a role" (set_in [ `K "tokens"; `I 1; `K "role_cap" ] (`String "boss") j);
  refused "disabled not a boolean" (set_in [ `K "principals"; `I 1; `K "disabled" ] (`String "no") j);
  refused "disabled null" (set_in [ `K "principals"; `I 1; `K "disabled" ] `Null j);
  refused "disabled missing" (drop_in [ `K "principals"; `I 1 ] "disabled" j);
  refused "an unknown field in a profile" (set_in [ `K "profiles"; `I 0; `K "colour" ] (`String "x") j)

(* GitHub logins (5k2s6f31): set by oneself, an agent's sponsor or a server
   admin; GitHub's rule; one principal per login, case aside. *)
let test_github_logins () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let h s = Result.get_ok (Handle.of_string s) in
  let carol = h "carol" and dave = h "dave" in
  ignore (ok (C.add_principal admin ~handle:carol ~kind:Human ()));
  ignore (ok (C.add_principal admin ~handle:dave ~kind:Agent ~sponsor:carol ()));
  let _, carol_token = ok (C.create_token admin carol ~name:"t" ()) in
  let carol_c = client ~sw ~server carol_token in
  let github who = (List.find (fun (x : V1.Principal.t) -> Handle.equal x.handle who) (ok (C.principals admin))).github in
  Alcotest.(check (option string)) "oneself" (Some "carol-gh") (ok (C.set_github carol_c carol (Some "carol-gh"))).github;
  Alcotest.(check (option string)) "listed" (Some "carol-gh") (github carol);
  Alcotest.(check (option string)) "an agent, by its sponsor" (Some "dave-bot") (ok (C.set_github carol_c dave (Some "dave-bot"))).github;
  expect_api 403 (C.set_github bob_c carol (Some "nope"));
  (* Oneself: one's login only, not one's profile. *)
  expect_api 403 (C.set_profile carol_c carol None);
  List.iter (fun bad -> expect_api 400 (C.set_github carol_c carol (Some bad))) [ "-x"; "x-"; "a--b"; "a b"; String.make 40 'a' ];
  expect_api 409 (C.set_github admin carol (Some "Dave-Bot"));
  Alcotest.(check (option string)) "removed" None (ok (C.set_github admin dave None)).github;
  Alcotest.(check (option string)) "free again" (Some "Dave-Bot") (ok (C.set_github carol_c carol (Some "Dave-Bot"))).github;
  (* An agent's sponsor (2cm1vc5k): changed by server admins only, to an
     existing, enabled human. *)
  expect_api 403 (C.set_sponsor carol_c dave (Some carol));
  expect_api 400 (C.set_sponsor admin dave None);
  expect_api 400 (C.set_sponsor admin dave (Some dave));
  expect_api 400 (C.set_sponsor admin dave (Some (h "nobody")));
  expect_api 400 (C.add_principal admin ~handle:(h "erin") ~kind:Agent ());
  (* Its sponsor disabled: the agent stays, named in the answer; a server
     admin gives it another. *)
  let _, _, unsponsored = ok (C.set_disabled admin carol true) in
  Alcotest.(check (list string)) "named" [ "dave" ] (List.map Handle.to_string unsponsored);
  Alcotest.(check (option string)) "re-sponsored" (Some "ilias")
    (Option.map Handle.to_string (ok (C.set_sponsor admin dave (Some ilias))).sponsor);
  expect_api 400 (C.set_sponsor admin dave (Some carol))

(* Role changes (SPEC §1.3, bsterhc5): someone leaving a project leaves
   nothing stuck behind. carol (human) owns a task, watches one, reviews
   one (and is a project reviewer), is asked a question, and sponsors an
   agent, dave, whose question waits on her. *)
let test_leaving () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let h s = Result.get_ok (Handle.of_string s) in
  let carol = h "carol" and dave = h "dave" and ilias_h = h "ilias" in
  ignore (ok (C.add_principal admin ~handle:carol ~kind:Human ()));
  ignore (ok (C.set_member admin "demo" carol V1.Role.Member));
  ignore (ok (C.add_principal admin ~handle:dave ~kind:Agent ~sponsor:carol ()));
  ignore (ok (C.set_member admin "demo" dave V1.Role.Member));
  let carol_c = client ~sw ~server (snd (ok (C.create_token admin carol ~name:"t" ()))) in
  let dave_c = client ~sw ~server (snd (ok (C.create_token admin dave ~name:"t" ()))) in
  let mk ?owner c title =
    (Option.get (ok (C.create_task c "demo" (Op.create ~title ~description:"x" ?owner ()))).task).task.id
  in
  let owned = mk carol_c "Carol's" in
  ignore (ok (C.claim carol_c "demo" owned ~steal:false));
  let watched = mk admin "Watched" in
  ignore (ok (C.edit_task admin "demo" watched { Op.empty_patch with watchers = Some (Handle.Set.singleton carol) }));
  ignore (ok (C.set_reviewers admin "demo" [ carol; ilias_h ]));
  let reviewed = mk bob_c "Reviewed" in
  ignore (ok (C.claim bob_c "demo" reviewed ~steal:false));
  ignore (ok (C.complete bob_c "demo" reviewed ~force:false ()));
  ignore (ok (C.review admin "demo" reviewed ~approve:true ()));
  let asked = mk admin "Asks carol" in
  ignore (ok (C.post admin "demo" (Entry.Task asked) Question "@carol which?"));
  let agents = mk dave_c "Dave's" in
  ignore (ok (C.post dave_c "demo" (Entry.Task agents) Question "Go?"));
  let view id = (ok (C.task admin "demo" id)).task in
  (* Open tasks and no one named: refused, listing them. *)
  expect_api ~reason:"holds_tasks" 409 (C.remove_member admin "demo" carol);
  expect_api 400 (C.remove_member ~reassign_to:carol admin "demo" carol);
  ignore (ok (C.remove_member ~reassign_to:ilias_h admin "demo" carol));
  Alcotest.(check string) "its task, reassigned" "ilias" (Handle.to_string (view owned).owner);
  Alcotest.(check bool) "no longer a watcher" false (Handle.Set.mem carol (view watched).watchers);
  Alcotest.(check bool) "no longer a reviewer" false (Handle.Set.mem carol (view reviewed).reviewers);
  Alcotest.(check string) "the others approved: done" "done" (Task.status_to_string (Task.status (view reviewed)));
  Alcotest.(check (list string)) "out of the project's reviewers" [ "ilias" ]
    (List.map Handle.to_string (ok (C.project admin "demo")).reviewers);
  (match (view asked).waiting with
  | Some w -> Alcotest.(check bool) "the question back with its asker" true (w.turn = Task.By && Handle.equal w.by ilias_h)
  | None -> Alcotest.fail "the question vanished");
  Alcotest.(check bool) "said on the task" true
    (List.exists (fun (e : Entry.t) -> contains ~sub:"**carol left the project**" e.body) (ok (C.entries admin "demo" (Entry.Task owned))));
  Alcotest.(check bool) "carol's inbox: nothing of demo" true
    (List.for_all (fun (n : V1.Notification.t) -> n.project <> "demo") (ok (C.inbox carol_c)));
  (* Creating tasks still works. *)
  ignore (mk admin "After");
  (* dave's sponsor left: its next question goes to the project's admins. *)
  ignore (ok (C.post dave_c "demo" (Entry.Task agents) Message "Never mind." ~resolve:true));
  ignore (ok (C.post dave_c "demo" (Entry.Task agents) Question "Go now?"));
  (match (view agents).waiting with
  | Some w -> Alcotest.(check (list string)) "to the admins" [ "ilias" ] (List.map Handle.to_string (Handle.Set.elements w.on))
  | None -> Alcotest.fail "no question");
  (* …and they are told (84jyqfmf §1.6). *)
  Alcotest.(check bool) "the admin notified" true
    (List.exists
       (fun (n : V1.Notification.t) -> V1.Notification.kind_to_string n.kind = "asked" && List.assoc_opt "task" n.fields = Some (Id.to_string agents))
       (ok (C.inbox admin)));
  (* The last admin stays. *)
  expect_api ~reason:"last_admin" 409 (C.remove_member admin "demo" ilias_h);
  expect_api ~reason:"last_admin" 409 (C.set_member admin "demo" ilias_h V1.Role.Member);
  (* Disabling: open tasks need someone; then every project left, and no
     more access. *)
  let dave_task = mk dave_c "Dave's work" in
  ignore (ok (C.claim dave_c "demo" dave_task ~steal:false));
  expect_api 403 (C.set_disabled bob_c dave true);
  (* Revoke first, clean up after (7nqpj7x0): with no one named, disabled at
     once all the same; its task stays its own, said so; an admin hands it
     over later. *)
  let _, left, _ = ok (C.set_disabled admin dave true) in
  expect_api 401 (C.whoami dave_c);
  (* What it left, told to the caller. *)
  (match List.find_opt (fun (l : V1.Principal.left) -> l.project = "demo") left with
  | Some l -> Alcotest.(check bool) "kept, said" true (List.mem (Id.to_string dave_task) l.kept_tasks)
  | None -> Alcotest.fail "nothing said about demo");
  Alcotest.(check string) "kept" "dave" (Handle.to_string (view dave_task).owner);
  (* W3: its open tasks' owner, disabled, is no member as the operations
     see it: listed when asked, and only then. *)
  let has_w3 (info : V1.Project_info.t) =
    List.exists (fun w -> contains ~sub:"owner dave is not a member" w) info.warnings
  in
  Alcotest.(check bool) "W3 when asked" true (has_w3 (ok (C.project ~warnings:true admin "demo")));
  Alcotest.(check bool) "not otherwise" false (has_w3 (ok (C.project admin "demo")));
  Alcotest.(check bool) "said so" true
    (List.exists
       (fun (e : Entry.t) -> contains ~sub:"assign it to someone" e.body)
       (ok (C.entries admin "demo" (Entry.Task dave_task))));
  ignore (ok (C.remove_member ~reassign_to:ilias_h admin "demo" dave));
  Alcotest.(check string) "handed over" "ilias" (Handle.to_string (view dave_task).owner);
  ignore (ok (C.set_disabled admin dave false));
  Alcotest.(check string) "enabled again" "dave" (Handle.to_string (ok (C.whoami dave_c)).handle);
  (* §1.7 of 84jyqfmf: in two projects, its task in one; reassigned to bob,
     a member of that one only. Not stopped half-way: done. *)
  ignore (ok (C.set_member admin "demo" dave V1.Role.Member));
  ignore (ok (C.create_project admin ~id:"two" ~name:"Two"));
  ignore (ok (C.set_member admin "two" dave V1.Role.Member));
  let again = mk dave_c "Dave's again" in
  ignore (ok (C.claim dave_c "demo" again ~steal:false));
  ignore (ok (C.set_disabled ~reassign_to:bob admin dave true));
  Alcotest.(check string) "to bob" "bob" (Handle.to_string (view again).owner);
  expect_api 401 (C.whoami dave_c)

(* Malformed bodies are answered 400, never a dropped connection (84jyqfmf
   §1.1): the ones the review found. *)
(* Restricted tokens (wq8n4gkc, SPEC §1.2): in their projects, the role
   capped; outside them, absent; no token operation; whoami says the
   restriction; idempotency keys their own. *)
let test_restricted_tokens () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  ignore (ok (C.create_project admin ~id:"other" ~name:"Other"));
  let a = create admin "Paint the shed" in
  (* Creation's checks. *)
  expect_api 400 (C.create_token admin ilias ~projects:[] ());
  expect_api 400 (C.create_token admin ilias ~projects:[ "nope" ] ());
  (* The server admin's own token, capped at member in demo. *)
  let _, capped = ok (C.create_token admin ilias ~name:"capped" ~projects:[ "demo" ] ~role_cap:V1.Role.Member ()) in
  let capped = client ~sw ~server capped in
  ignore (ok (C.post capped "demo" (Entry.Task a) Note "As a member."));
  expect_api 403 (C.set_reviewers capped "demo" []);
  expect_api 404 (C.project capped "other");
  expect_api 404 (C.tasks capped "other" C.no_filter);
  (* Never a server admin, and no token operation. *)
  Alcotest.(check bool) "whoami: not a server admin" false (ok (C.whoami capped)).server_admin;
  expect_api 403 (C.create_token capped bob ());
  expect_api 403 (C.tokens capped ilias);
  (* whoami says the restriction. *)
  (match ok (C.For_tests.json_body capped `GET [ "whoami" ] "") with
  | 200, body ->
      Alcotest.(check bool) "whoami: its restriction" true
        (contains ~sub:{|"restriction":{"projects":["demo"],"role_cap":"member"}|} body)
  | s, b -> Alcotest.failf "whoami: %d %s" s b);
  (* A server admin's token restricted to demo, not capped: Admin inside it
     (an admin operation), absent outside it. *)
  let _, admin_demo = ok (C.create_token admin ilias ~name:"admin, demo" ~projects:[ "demo" ] ()) in
  let admin_demo = client ~sw ~server admin_demo in
  ignore (ok (C.set_reviewers admin_demo "demo" []));
  expect_api 404 (C.project admin_demo "other");
  (* An agent's token restricted to demo: other is absent for it, even once
     it is a member there. *)
  ignore (ok (C.set_member admin "other" bob V1.Role.Member));
  let _, bob_r = ok (C.create_token admin bob ~name:"demo only" ~projects:[ "demo" ] ()) in
  let bob_r = client ~sw ~server bob_r in
  ignore (ok (C.tasks bob_r "demo" C.no_filter));
  expect_api 404 (C.tasks bob_r "other" C.no_filter);
  ignore (ok (C.tasks bob_c "other" C.no_filter));
  (* Its views of server-level lists (step 3): only its projects. bob gets
     a notification in each project (assigned a task there). *)
  ignore (create_in admin "other" "Mow the lawn" ~owner:bob);
  ignore (create admin "Rake the leaves" ~owner:bob);
  let projects_of l = List.sort_uniq compare (List.map (fun (n : V1.Notification.t) -> n.project) l) in
  Alcotest.(check (list string)) "bob's inbox: both" [ "demo"; "other" ] (projects_of (ok (C.inbox bob_c)));
  Alcotest.(check (list string)) "restricted: demo's only" [ "demo" ] (projects_of (ok (C.inbox bob_r)));
  Alcotest.(check (list string)) "and with ?project=other: nothing" [] (projects_of (ok (C.inbox ~project:"other" bob_r)));
  ignore (ok (C.ack bob_r `All));
  Alcotest.(check (list string)) "acking all: demo's only" [ "other" ] (projects_of (ok (C.inbox bob_c)));
  Alcotest.(check (list string)) "the project list: demo only" [ "demo" ]
    (List.map (fun (p : C.project_entry) -> p.id) (ok (C.projects bob_r)));
  (match C.events bob_r (fun _ -> `Stop) with Ok () -> () | Error e -> Alcotest.failf "events: %a" C.pp_error e);
  let hello = ref [] in
  ignore (C.events bob_r (function V1.Live.Hello hs -> hello := List.map (fun (h : V1.Live.head) -> h.project) hs; `Stop | _ -> `Stop));
  Alcotest.(check (list string)) "the live stream's hello: demo only" [ "demo" ] !hello;
  (* Listed with its restriction. *)
  Alcotest.(check bool) "listed with it" true
    (List.exists (fun (t : V1.Token_info.t) -> t.projects = Some [ "demo" ] && t.role_cap = None) (ok (C.tokens admin bob)));
  (* Idempotency: one key, by the unrestricted and the restricted token of
     one principal, in either order: two writes, no replay. *)
  let posts () = List.length (ok (C.entries admin "demo" (Entry.Task a))) in
  let n = posts () in
  C.with_idempotency "same-key" (fun () -> ignore (ok (C.post bob_c "demo" (Entry.Task a) Note "Once.")));
  C.with_idempotency "same-key" (fun () -> ignore (ok (C.post bob_r "demo" (Entry.Task a) Note "Once.")));
  C.with_idempotency "other-key" (fun () -> ignore (ok (C.post bob_r "demo" (Entry.Task a) Note "Twice.")));
  C.with_idempotency "other-key" (fun () -> ignore (ok (C.post bob_c "demo" (Entry.Task a) Note "Twice.")));
  Alcotest.(check int) "four writes" (n + 4) (posts ())

(* The server-level allow-list (wq8n4gkc), checked against every route of
   SPEC's endpoint table (§9.2), not a list kept by hand: a restricted
   token gets 403 restricted_token from every route but those an agent
   host needs and the project routes, which answer it otherwise. The
   expected list below is the intent (SPEC §1.2); the server's own is in
   App. *)
let test_restricted_routes () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  let a = create admin "Paint the shed" in
  ignore (ok (C.create_project admin ~id:"other" ~name:"Other"));
  ignore (ok (C.set_member admin "other" bob V1.Role.Member));
  let other_id = Id.to_string (create_in admin "other" "Mow the lawn" ~owner:bob) in
  let _, tok = ok (C.create_token admin bob ~name:"demo only" ~projects:[ "demo" ] ()) in
  let r = client ~sw ~server tok in
  let spec = In_channel.with_open_bin "../../SPEC.md" In_channel.input_all in
  let routes =
    List.filter_map
      (fun line ->
        if String.starts_with ~prefix:"| `" line then
          match String.index_from_opt line 3 '`' with
          | Some j -> (
              match String.split_on_char ' ' (String.sub line 3 (j - 3)) with
              | [ meth; path ] when String.starts_with ~prefix:"/api/v1/" path -> Some (meth, path)
              | _ -> None)
          | None -> None
        else None)
      (String.split_on_char '\n' spec)
  in
  Alcotest.(check bool) "the table read" true (List.length routes > 40);
  let id = Id.to_string a in
  let fill seg =
    match seg with
    | "{p}" -> "demo"
    | "{h}" -> "bob"
    | "{id}" | "{prereq}" -> id
    | "{t}" -> "tasks/" ^ id
    | "{path…}" -> "x.md"
    | "{name}" -> "some-profile"
    | "{token_id}" -> "x"
    | s -> s
  in
  let allowed meth segs =
    match (meth, segs) with
    | "GET", ([ "whoami" ] | [ "projects" ] | [ "principals" ] | [ "presence" ] | [ "inbox" ] | [ "events" ]) -> true
    | "POST", [ "inbox"; "ack" ] -> true
    | ("POST" | "DELETE"), [ "principals"; "bob"; "lease" ] -> true
    | _, "projects" :: _ :: _ -> true
    | _ -> false
  in
  List.iter
    (fun (meth, path) ->
      let path = match String.index_opt path '[' with Some i -> String.sub path 0 i | None -> path in
      let segs =
        String.split_on_char '/' (String.sub path 8 (String.length path - 8))
        |> List.concat_map (fun s -> String.split_on_char '/' (fill s))
      in
      (* Not through the allow-list: the live stream (its own endpoint,
         filtered by the token's projects), and the web sign-in (a
         password, no token). *)
      if segs <> [ "events" ] && segs <> [ "session" ] then (
        let m = match meth with "GET" -> `GET | "POST" -> `POST | "PUT" -> `PUT | "PATCH" -> `PATCH | _ -> `DELETE in
        let status, body = ok (C.For_tests.json_body r m segs "{}") in
        let refused = status = 403 && contains ~sub:"restricted_token" body in
        if allowed meth segs && refused then Alcotest.failf "%s %s: refused, but an agent host needs it" meth path
        else if (not (allowed meth segs)) && not refused then Alcotest.failf "%s %s: %d, not refused" meth path status;
        (* A project route, on a project outside the token's (bob is a
           member there): absent, whatever the route. A branch that forgot
           project_for would answer otherwise. *)
        match segs with
        | "projects" :: "demo" :: rest ->
            let rest = List.map (fun s -> if s = id then other_id else s) rest in
            let status, body = ok (C.For_tests.json_body r m ("projects" :: "other" :: rest) "{}") in
            if status <> 404 then Alcotest.failf "%s %s on another project: %d %s" meth path status body
        | _ -> ()))
    routes

let test_malformed_bodies () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  let t = (Option.get (ok (C.create_task admin "demo" (Op.create ~title:"x" ~description:"x" ()))).task).task.id in
  let ts = Id.to_string t in
  List.iter
    (fun (what, meth, segs, body) ->
      match C.For_tests.json_body admin meth segs body with
      | Ok (status, _) -> Alcotest.(check int) what 400 status
      | Error e -> Alcotest.failf "%s: no answer (%a)" what C.pp_error e)
    [
      ("assign a bad handle", `POST, [ "projects"; "demo"; "tasks"; ts; "assign" ], {|{"owner":"Bad Handle"}|});
      ("move to a number", `POST, [ "projects"; "demo"; "tasks"; ts; "move" ], {|{"parent":5}|});
      ("review without a verdict", `POST, [ "projects"; "demo"; "tasks"; ts; "review" ], {|{}|});
      ("review on a round that is no number", `POST, [ "projects"; "demo"; "tasks"; ts; "review" ], {|{"verdict":"approve","round":"1"}|});
      ("a lease without its holder", `DELETE, [ "principals"; "ilias"; "lease" ], {|{}|});
    ]

(* A request without Content-Length or Transfer-Encoding has no body: the
   server answers at once, as browsers send a DELETE without a body (removing
   a member from the web UI used to hang). *)
let test_bodyless_delete () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  ignore admin;
  let port = int_of_string (List.nth (String.split_on_char ':' server) 2) in
  let flow = Eio.Net.connect ~sw (Eio.Stdenv.net (env ())) (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  Eio.Flow.copy_string
    (Printf.sprintf "DELETE /api/v1/projects/demo/members/bob HTTP/1.1\r\nHost: x\r\nAuthorization: Bearer %s\r\nConnection: close\r\n\r\n"
       (Option.get token))
    flow;
  let answer =
    Eio.Time.with_timeout_exn (Eio.Stdenv.clock (env ())) 5. (fun () ->
        Eio.Buf_read.(parse_exn take_all) flow ~max_size:65536)
  in
  let status = match String.split_on_char ' ' answer with _ :: code :: _ -> code | _ -> "" in
  Alcotest.(check string) "answered at once: removed" "200" status

let test_roles () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  ignore (ok (C.set_member admin "demo" bob V1.Role.Viewer));
  expect_api 403 (C.create_task bob_c "demo" (Op.create ~title:"x" ~description:"y" ()));
  Alcotest.(check int) "viewer can read" 0 (List.length (ok (C.tasks bob_c "demo" C.no_filter)));
  (* A viewer cannot own tasks. *)
  expect_api 400 (C.create_task admin "demo" (Op.create ~title:"x" ~description:"y" ~owner:bob ()));
  (* Nor answer questions (grmfycdf): a question asked of a viewer, or of a
     handle that is nobody, is refused; a viewer cannot post at all. *)
  let t =
    match (ok (C.create_task admin "demo" (Op.create ~title:"q" ~description:"q" ()))).task with
    | Some v -> v.task.id
    | None -> Alcotest.fail "no task"
  in
  (match C.post admin "demo" (Entry.Task t) Question "@bob, which colour?" with
  | Error (C.Api e) ->
      Alcotest.(check int) "asked of a viewer: 400" 400 e.status;
      Alcotest.(check bool) ("names who cannot answer: " ^ e.message) true (contains ~sub:"bob cannot answer" e.message)
  | Error e -> Alcotest.failf "unexpected: %a" C.pp_error e
  | Ok _ -> Alcotest.fail "a question asked of a viewer was accepted");
  expect_api 400 (C.post admin "demo" (Entry.Task t) Question "@nobody-here, which colour?");
  expect_api 403 (C.post bob_c "demo" (Entry.Task t) Message "Blue.");
  (* A mention in a message still reaches the viewer. *)
  ignore (ok (C.post admin "demo" (Entry.Task t) Message "@bob, FYI."));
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
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let check_status what expected (status, _, _) = Alcotest.(check int) what expected status in
  let content_type (_, header, _) = Option.value (header "content-type") ~default:"" in
  (* GET / is the page, which loads the bundle from /assets/main.js. *)
  let (_, header, html) as page = http ~sw (server ^ "/") in
  check_status "GET /" 200 page;
  Alcotest.(check string) "page type" "text/html; charset=utf-8" (content_type page);
  Alcotest.(check bool) "loads /assets/main.js" true (contains html {|<script src="/assets/main.js"></script>|});
  (* An artifact's bytes (anyone with post rights chose them): an
     attachment, sniffed by nothing, sandboxed; nosniff on API answers. *)
  let admin, _ = setup ~sw ~server ~token in
  let a = Option.get (ok (C.create_task admin "demo" (Op.create ~title:"T" ~description:"d" ()))).task in
  ignore (ok (C.put_artifact admin "demo" (Entry.Task a.task.id) "x.html" "<script>alert(1)</script>"));
  let _, ah, _ =
    http ~sw ~headers:[ ("authorization", "Bearer " ^ Option.get token) ]
      (Printf.sprintf "%s/api/v1/projects/demo/tasks/%s/artifacts/x.html" server (Id.to_string a.task.id))
  in
  Alcotest.(check (option string)) "an attachment" (Some "attachment") (ah "content-disposition");
  Alcotest.(check (option string)) "nosniff" (Some "nosniff") (ah "x-content-type-options");
  Alcotest.(check bool) "sandboxed" true (match ah "content-security-policy" with Some c -> contains c "sandbox" | None -> false);
  Alcotest.(check (option string)) "never a type a browser renders" (Some "application/octet-stream") (ah "content-type");
  ignore (ok (C.put_artifact admin "demo" (Entry.Task a.task.id) "x.svg" "<svg onload=\"alert(1)\"/>"));
  let _, sh, _ =
    http ~sw ~headers:[ ("authorization", "Bearer " ^ Option.get token) ]
      (Printf.sprintf "%s/api/v1/projects/demo/tasks/%s/artifacts/x.svg" server (Id.to_string a.task.id))
  in
  Alcotest.(check (list (option string))) "an .svg too: an attachment, octet-stream, nosniff"
    [ Some "attachment"; Some "application/octet-stream"; Some "nosniff" ]
    [ sh "content-disposition"; sh "content-type"; sh "x-content-type-options" ];
  (* Its path (ydc9why4): decoded once ("my file.md", not "my%20file.md");
     an encoded '/', '..', a bidi override refused; a file and a directory
     of one name, 409. *)
  let target = Entry.Task a.task.id in
  ignore (ok (C.put_artifact admin "demo" target "my file.md" "x"));
  Alcotest.(check bool) "decoded" true (List.mem "my file.md" (ok (C.artifacts admin "demo" target)));
  Alcotest.(check (option string)) "read back" (Some "x") (Result.to_option (C.artifact admin "demo" target "my file.md"));
  let status_is what expected (status, _, body) = Alcotest.(check int) (what ^ ": " ^ String.trim body) expected status in
  (* The path as sent, escapes and all (Uri.of_string keeps them). *)
  let raw_put path =
    let http = Cohttp_eio.Client.make ~https:None (Eio.Stdenv.net (env ())) in
    let resp, body =
      Cohttp_eio.Client.call http ~sw
        ~headers:(Http.Header.of_list [ ("authorization", "Bearer " ^ Option.get token); ("content-type", "application/octet-stream") ])
        ~body:(Cohttp_eio.Body.of_string "x") `PUT
        (Uri.of_string (Printf.sprintf "%s/api/v1/projects/demo/tasks/%s/artifacts/%s" server (Id.to_string a.task.id) path))
    in
    let b = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), (fun _ -> None), b)
  in
  status_is "an encoded slash" 400 (raw_put "a%2Fb");
  status_is "dot dot, encoded" 400 (raw_put "%2e%2e/x");
  status_is "a NUL" 400 (raw_put "a%00b");
  status_is "a bidi override" 400 (raw_put "x%E2%80%AE.md");
  (* A malformed escape (%zz) cannot be sent through Uri (it re-encodes it,
     %25zz): decode_segment's unit test covers it. *)
  status_is "under a file" 409 (raw_put "my%20file.md/more");
  (* The limit (ydc9why4): a project setting, 1 to 100000; the task has
     three artifacts, so at 3 a fourth is refused (409), a replacement not. *)
  expect_api 400 (C.set_max_artifacts admin "demo" 0);
  Alcotest.(check int) "set" 3 (ok (C.set_max_artifacts admin "demo" 3)).max_artifacts;
  status_is "past the limit" 409 (raw_put "fourth.md");
  ignore (ok (C.put_artifact admin "demo" target "my file.md" "y"));
  Alcotest.(check int) "back to the default" 1000 (ok (C.set_max_artifacts admin "demo" 1000)).max_artifacts;
  (* Its Content-Security-Policy: scripts from the server only (s958jbcb). *)
  Alcotest.(check bool) "a CSP" true
    (match header "content-security-policy" with Some c -> contains c "script-src 'self'" && contains c "frame-ancestors 'none'" | None -> false);
  Alcotest.(check bool) "has #app" true (contains html {|id="app"|});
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

(* ---------- Web sessions (SPEC §1.2, §9.2 "Web sessions") ---------- *)

(* A browser-like request: raw headers and body, the response's headers. *)
let request ~sw ?(meth = `GET) ?(headers = []) ?body url =
  let http = Cohttp_eio.Client.make ~https:None (Eio.Stdenv.net (env ())) in
  let body = Option.map Cohttp_eio.Body.of_string body in
  let resp, rbody =
    Cohttp_eio.Client.call http ~sw ~headers:(Http.Header.of_list headers) ?body meth (Uri.of_string url)
  in
  let content = Eio.Buf_read.(parse_exn take_all) rbody ~max_size:max_int in
  (Http.Status.to_int (Http.Response.status resp), Http.Header.get (Http.Response.headers resp), content)

let status_is what expected (status, _, body) = Alcotest.(check int) (what ^ ": " ^ String.trim body) expected status

let login ~sw ~server ?(headers = []) who password =
  request ~sw ~meth:`POST
    ~headers:(("content-type", "application/json") :: headers)
    ~body:(J.to_string (J.obj J.[ "handle" @: string who; "password" @: string password ]))
    (server ^ "/api/v1/session")

(* The host's fields (vsvf20m2): an agent's, written only through its
   host's marked client; a human's own, as before; the mark grants nothing
   past the owner's rule; set or unset, the host. names or the legacy ones,
   on an edit or a create. *)
(* O14 through its road (yyh9dynr): only the host's marked client; the
   owner's host writes, another's and a person's do not; a compare-and-set
   read stale is a 409 stale; an If-Match is refused, since the update's
   own compare-and-sets are its guard; the task shows the value; every
   update's wire form reads back. *)
let test_hosted_road () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let host = C.As_host.of_client bob_c in
  let mine = create admin "Bob's" ~owner:bob in
  let hd c = Result.get_ok (Hosted.head_of_string (String.make 40 c)) in
  let at c = Hosted.At_forge { head = hd c; round = None } in
  let set_work expected next = [ Hosted.Set_work { expected; next } ] in
  ignore (ok (C.As_host.update_hosted host "demo" mine (set_work Unknown (at 'a'))));
  Alcotest.(check bool) "shown on the task" true ((ok (C.task admin "demo" mine)).task.hosted.work = at 'a');
  (* Not an item of the task's timeline (nor so of its context), and no
     notification. *)
  Alcotest.(check (list string)) "no host revision on the timeline" [ "create" ]
    (List.filter_map (function V1.Timeline.Revision r -> r.op | Entry _ -> None) (ok (C.timeline admin "demo" mine)));
  expect_api ~reason:"stale" 409 (C.As_host.update_hosted host "demo" mine (set_work Unknown (at 'b')));
  (* A person: the mark is refused from a person (400); another's task:
     not this host's to write (403 hosted). *)
  expect_api 400 (C.As_host.update_hosted (C.As_host.of_client admin) "demo" mine (set_work (at 'a') (at 'b')));
  let ilias_own = create admin "Ilias's" in
  expect_api ~reason:"hosted" 403 (C.As_host.update_hosted host "demo" ilias_own (set_work Unknown (at 'a')));
  (* No If-Match on it. *)
  let _, bob_token = ok (C.create_token admin bob ~name:"raw" ()) in
  status_is "If-Match on the host's value" 400
    (request ~sw ~meth:`POST
       ~headers:
         [ ("authorization", "Bearer " ^ bob_token); ("x-coalesce-via", "host");
           ("x-coalesce-marks", string_of_int Coalesce_core.Hosted.marks_version); ("if-match", "\"x\"");
           ("content-type", "application/json") ]
       ~body:(J.to_string (V1.Hosted_json.updates_to_json (set_work (at 'a') (at 'b'))))
       (Printf.sprintf "%s/api/v1/projects/demo/tasks/%s/hosted" server (Id.to_string mine)));
  (* Without the mark: the plain route's answer for an agent. *)
  status_is "the agent's plain client" 403
    (request ~sw ~meth:`POST
       ~headers:[ ("authorization", "Bearer " ^ bob_token); ("content-type", "application/json") ]
       ~body:(J.to_string (V1.Hosted_json.updates_to_json (set_work (at 'a') (at 'b'))))
       (Printf.sprintf "%s/api/v1/projects/demo/tasks/%s/hosted" server (Id.to_string mine)));
  (* Every update's wire form reads back. *)
  let r n = Result.get_ok (Hosted.round_of_int n) in
  let k = Hosted.Told.Start_held (Result.get_ok (Hosted.kind_of_string "seed")) in
  List.iter
    (fun u ->
      let j = V1.Hosted_json.update_to_json u in
      let u' = V1.Hosted_json.update_of_json (Yojson.Safe.from_string (J.to_string j)) in
      let same =
        match (u, u') with
        | Occupants a, Occupants b -> a.turn = b.turn && Id.Set.equal a.occupants b.occupants
        | _ -> u = u'
      in
      Alcotest.(check bool) ("wire form of " ^ Hosted.update_name u) true same)
    [ Set_work { expected = Unknown; next = at 'a' };
      Set_work { expected = Waiting { head = hd 'c'; round = Some (r 2); since = Timestamp.of_string_exn "2026-11-27T12:00:00Z" };
                 next = Refused { head = Some (hd 'c'); refusal = Repositorys (Result.get_ok (Hosted.line_of_string "! no")) } };
      Turn { expected = None }; Turn { expected = Some 3 }; Compared { turn = 3 };
      Occupants { turn = 3; occupants = Id.Set.of_list [ mine; Id.of_string_exn "zz000000" ] }; Occupants { turn = 0; occupants = Id.Set.empty };
      Collecting { turn = 3 }; Collected { turn = 3 }; Not_collected { turn = 3 }; Add_told k; Remove_told k;
      Set_session (Some (Result.get_ok (Hosted.line_of_string "sess"))); Set_session None; Set_pin { expected = None; next = Some mine }; Set_pin { expected = Some mine; next = None };
      Set_verdict (r 1, Moved) ];
  (* A collecting mark, on the wire and back. *)
  let collecting =
    Hosted.with_slot (Hosted.slot_collecting (Result.get_ok (Hosted.slot_of_ints ~turn:2 ~compared:(Some 2) ~occupants:(Some { at = 2; tasks = Id.Set.empty })))) Hosted.empty
  in
  Alcotest.(check bool) "a collecting mark's wire form" true
    (V1.Hosted_json.of_json (Yojson.Safe.from_string (J.to_string (V1.Hosted_json.to_json collecting))) = collecting);
  (* Occupants never recorded, recorded empty, some; a mark never compared. *)
  List.iter
    (fun (name, occ) ->
      let occ = Option.map (fun tasks -> { Hosted.at = 1; tasks }) occ in
      let v = Hosted.with_slot (Some (Result.get_ok (Hosted.slot_of_ints ~turn:2 ~compared:None ~occupants:occ))) Hosted.empty in
      Alcotest.(check bool) ("occupants " ^ name ^ ": wire form") true
        (Hosted.equal (V1.Hosted_json.of_json (Yojson.Safe.from_string (J.to_string (V1.Hosted_json.to_json v)))) v))
    [ ("never recorded", None); ("recorded empty", Some Id.Set.empty); ("some", Some (Id.Set.of_list [ mine; Id.of_string_exn "zz000000" ])) ];
  (* What drives a compare-and-set refuses what it does not understand: a
     work with other keys, an update with an unknown key. *)
  let refused what body =
    match V1.Hosted_json.updates_of_json (Yojson.Safe.from_string body) with
    | _ -> Alcotest.failf "%s: accepted" what
    | exception J.Error _ -> ()
  in
  refused "a work with a turn"
    {|{"updates":[{"op":"set_work","expected":{"work":"unknown","turn":1,"compared":0},"next":{"work":"unknown"}}]}|};
  refused "an unknown key" {|{"updates":[{"op":"turn","expected":1,"force":true}]}|};
  (* O15, O16: a person's. An agent is refused on its own task; the
     person behind it (its sponsor) may, as may a project admin; another
     member may not. Carol, a member, sponsors dave. *)
  let carol = h "carol" and dave = h "dave" in
  ignore (ok (C.add_principal admin ~handle:carol ~kind:Human ()));
  ignore (ok (C.add_principal admin ~handle:dave ~kind:Agent ~sponsor:carol ()));
  ignore (ok (C.set_member admin "demo" carol V1.Role.Member));
  ignore (ok (C.set_member admin "demo" dave V1.Role.Member));
  let as_ who = client ~sw ~server (snd (ok (C.create_token admin who ~name:"o15" ()))) in
  let carol_c = as_ carol and dave_c = as_ dave in
  let daves = create admin "Dave's" ~owner:dave in
  let why = "Not worth pushing." in
  expect_api 403 (C.give_up dave_c "demo" daves ~reason:why);
  expect_api 403 (C.give_up bob_c "demo" daves ~reason:why);
  ignore (ok (C.give_up carol_c "demo" daves ~reason:why));
  Alcotest.(check bool) "given up by its sponsor" true
    (match (ok (C.task admin "demo" daves)).task.hosted.work with Refused { refusal = Given_up _; _ } -> true | _ -> false);
  Alcotest.(check (list (pair string (option string)))) "the reason under its revision"
    [ ("give_up", Some why) ]
    (List.filter_map
       (function V1.Timeline.Revision r when r.op = Some "give_up" -> Some ("give_up", r.reason) | _ -> None)
       (ok (C.timeline admin "demo" daves)));
  expect_api 403 (C.lift dave_c "demo" daves);
  ignore (ok (C.lift admin "demo" daves));
  Alcotest.(check bool) "lifted by an admin" true ((ok (C.task admin "demo" daves)).task.hosted.work = Unknown);
  expect_api 403 (C.give_up carol_c "demo" ilias_own ~reason:why);
  status_is "over the road: 400" 400
    (request ~sw ~meth:`POST
       ~headers:
         [ ("authorization", "Bearer " ^ bob_token); ("x-coalesce-via", "host");
           ("x-coalesce-marks", string_of_int Coalesce_core.Hosted.marks_version); ("content-type", "application/json") ]
       ~body:{|{"updates":[{"op":"turn","expected":1,"force":true}]}|}
       (Printf.sprintf "%s/api/v1/projects/demo/tasks/%s/hosted" server (Id.to_string mine)))

let test_host_fields_rule () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let host = C.As_host.of_client bob_c in
  let set k v = { Op.empty_patch with set_fields = [ (k, v) ] } in
  let mine = create admin "Bob's" ~owner:bob in
  (* The agent's plain client (its tools', or its token held by it): refused. *)
  expect_api ~reason:"host_fields" 403 (C.edit_task bob_c "demo" mine (set "host.export" "0123456789abcdef"));
  expect_api ~reason:"host_fields" 403 (C.edit_task bob_c "demo" mine { Op.empty_patch with unset_fields = [ "host.export" ] });
  expect_api ~reason:"host_fields" 403 (C.edit_task bob_c "demo" mine (set "export" "0123456789abcdef"));
  (* Its host's: written. *)
  ignore (ok (C.As_host.edit_task host "demo" mine (set "host.export" "0123456789abcdef")));
  ignore (ok (C.As_host.edit_task host "demo" mine { Op.empty_patch with unset_fields = [ "host.export" ] }));
  (* The pin (twfe5hap): its host only; neither its agent's client nor a
     member editing the task. *)
  expect_api ~reason:"host_fields" 403 (C.edit_task bob_c "demo" mine (set Task.Host.workspace (Id.to_string mine)));
  expect_api ~reason:"not_owner" 409 (C.edit_task admin "demo" mine (set Task.Host.workspace (Id.to_string mine)));
  ignore (ok (C.As_host.edit_task host "demo" mine (set Task.Host.workspace (Id.to_string mine))));
  (* Its other fields: as before. *)
  ignore (ok (C.edit_task bob_c "demo" mine (set "notes" "fine")));
  (* A human's own task: unmarked, as before. *)
  let ilias_own = create admin "Ilias's" in
  ignore (ok (C.edit_task admin "demo" ilias_own (set "host.pr" "https://example.com/1")));
  (* The mark grants nothing past the rules: an agent's host edits only its
     agent's subtrees (qcx8sb59, refused before the owner's rule); a
     human cannot send it. *)
  expect_api ~reason:"not_yours" 403 (C.As_host.edit_task host "demo" ilias_own (set "host.pr" "https://example.com/2"));
  expect_api 400 (C.As_host.edit_task (C.As_host.of_client admin) "demo" ilias_own (set "host.pr" "https://example.com/3"));
  (* A create with host fields: the same. *)
  let made fields =
    C.create_task bob_c "demo" (Op.create ~title:"made" ~description:"x" ~fields ())
  in
  expect_api ~reason:"host_fields" 403 (made (Task.String_map.singleton "host.sandbox" "running"));
  ignore (ok (made (Task.String_map.singleton "notes" "plain")))

(* An agent principal's writes, limited at the server (drpj9vnv): past a
   bucket, 429 rate_limited until it refills; tasks created and artifact
   bytes have their own; more than a limit in one write, 413; a person is
   not limited. A test clock drives the refill. *)
let test_write_limits () =
  let clock = ref 1000. in
  let limits = Write_limits.create ~now:(fun () -> !clock) { writes_per_minute = 3; tasks_per_hour = 2; artifact_bytes_per_hour = 100 } in
  with_server ~write_limits:limits @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let mine = create admin "Bob's" ~owner:bob in
  let rename s = { Op.empty_patch with title = Some s } in
  for i = 1 to 3 do ignore (ok (C.edit_task bob_c "demo" mine (rename (Printf.sprintf "R%d" i)))) done;
  expect_api 429 (C.edit_task bob_c "demo" mine (rename "R4"));
  (* A person: not limited. *)
  for i = 1 to 5 do ignore (ok (C.edit_task admin "demo" mine (rename (Printf.sprintf "H%d" i)))) done;
  (* Refilled: one write every 20 s at 3 a minute. *)
  clock := !clock +. 20.;
  ignore (ok (C.edit_task bob_c "demo" mine (rename "R5")));
  (* Tasks created, their own bucket (each also a write). *)
  clock := !clock +. 120.;
  let made n = C.create_task bob_c "demo" (Op.create ~title:n ~description:"d" ()) in
  ignore (ok (made "T1"));
  ignore (ok (made "T2"));
  expect_api 429 (made "T3");
  (* Artifact bytes: 60 then 60 past 100; more than 100 at once, 413. *)
  clock := !clock +. 120.;
  ignore (ok (C.put_artifact bob_c "demo" (Entry.Task mine) "a.md" (String.make 60 'x')));
  expect_api 429 (C.put_artifact bob_c "demo" (Entry.Task mine) "b.md" (String.make 60 'x'));
  clock := !clock +. 3600.;
  expect_api 413 (C.put_artifact bob_c "demo" (Entry.Task mine) "c.md" (String.make 200 'x'));
  (* Reads are not charged. *)
  for _ = 1 to 10 do ignore (ok (C.task bob_c "demo" mine)) done

(* One notion of membership (4j87x21y): a server admin who has not joined a
   project may still administer it, but takes no part in it: not asked, not
   a reviewer; joining makes him one. *)
let test_membership () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  ignore (ok (C.create_project admin ~id:"other" ~name:"Other"));
  let carol = h "carol" in
  ignore (ok (C.add_principal admin ~handle:carol ~kind:Human ~display_name:"Carol" ()));
  let _, carol_token = ok (C.create_token admin carol ~name:"t" ()) in
  let carol_c = client ~sw ~server carol_token in
  ignore (ok (C.set_member admin "other" carol V1.Role.Admin));
  ignore (ok (C.remove_member admin "other" ilias));
  let t = ok (C.create_task carol_c "other" (Op.create ~title:"T" ~description:"d" ())) in
  let t = (Option.get t.task).task.id in
  (* Not a member: not someone to ask, nor a reviewer; still its
     administrator. *)
  expect_api 400 (C.post carol_c "other" (Entry.Task t) Question "@ilias is it right?");
  expect_api 400 (C.set_reviewers admin "other" [ ilias ]);
  ignore (ok (C.set_reviewers admin "other" [ carol ]));
  (* Joined: asked. *)
  ignore (ok (C.set_member admin "other" ilias V1.Role.Member));
  ignore (ok (C.post carol_c "other" (Entry.Task t) Question "@ilias is it right?"))

(* An agent's rights through the API (qcx8sb59): 403 not_yours on another's
   task, artifacts included (on the project, allowed); its own, and a
   person's, as before; an agent that is a project admin, bound too. *)
let test_rights_api () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let theirs = create admin "Ilias's" and mine = create admin "Bob's" ~owner:bob in
  let rename = { Op.empty_patch with title = Some "Renamed" } in
  expect_api ~reason:"not_yours" 403 (C.edit_task bob_c "demo" theirs rename);
  ignore (ok (C.edit_task bob_c "demo" mine rename));
  (* Artifacts on another's task: adding a new one is as posting (a
     visit's transcript); replacing or removing one is an edit. *)
  ignore (ok (C.put_artifact bob_c "demo" (Entry.Task theirs) "transcript.md" "x"));
  ignore (ok (C.put_artifact admin "demo" (Entry.Task theirs) "notes.md" "x"));
  expect_api ~reason:"not_yours" 403 (C.put_artifact bob_c "demo" (Entry.Task theirs) "notes.md" "y");
  expect_api ~reason:"not_yours" 403 (C.remove_artifact bob_c "demo" (Entry.Task theirs) "notes.md");
  ignore (ok (C.put_artifact bob_c "demo" (Entry.Task mine) "notes.md" "x"));
  ignore (ok (C.put_artifact bob_c "demo" (Entry.Task mine) "notes.md" "y"));
  ignore (ok (C.put_artifact bob_c "demo" Entry.Project "notes.md" "x"));
  (* Posting stays allowed anywhere. *)
  ignore (ok (C.post bob_c "demo" (Entry.Task theirs) Note "Seen."));
  (* A person, on the agent's task: as before. *)
  ignore (ok (C.edit_task admin "demo" mine rename));
  (* The project's admin role grants an agent nothing over others' tasks. *)
  ignore (ok (C.set_member admin "demo" bob V1.Role.Admin));
  expect_api ~reason:"not_yours" 403 (C.edit_task bob_c "demo" theirs rename)

(* The address option (jttk1nm8, coalesce serve --allowed-host): the Host
   header's name, any port, without case; an absent one refused when the
   option is set; every path, the web's and the API's; off by default. *)
let test_allowed_hosts () =
  let ok = Http_server.host_allowed in
  let l = [ "coalesce.localhost"; "localhost"; "[::1]" ] in
  List.iter
    (fun (h, want) -> Alcotest.(check bool) ("host " ^ Option.value h ~default:"(none)") want (ok ~allowed:l h))
    [
      (Some "coalesce.localhost:7777", true);
      (Some "Coalesce.LocalHost", true);
      (Some "localhost:9", true);
      (Some "[::1]:7777", true);
      (Some "127.0.0.1:7777", false);
      (Some "abscind.localhost:8100", false);
      (Some "evil.example", false);
      (Some "localhost.evil.example:7777", false);
      (None, false);
    ];
  Alcotest.(check bool) "off: any" true (ok ~allowed:[] (Some "evil.example"));
  Alcotest.(check bool) "off: none" true (ok ~allowed:[] None);
  with_server ~allowed_hosts:[ "localhost" ] @@ fun ~sw ~server ~token:_ ~data:_ ->
  let port = List.nth (String.split_on_char ':' server) 2 in
  let as_ name path = request ~sw ~headers:[ ("host", name ^ ":" ^ port) ] (server ^ path) in
  status_is "the API, by its name" 200 (as_ "localhost" "/api");
  status_is "the web, by its name" 200 (as_ "localhost" "/");
  status_is "the API, by another" 421 (as_ "127.0.0.1" "/api");
  status_is "the web, by another" 421 (as_ "rebound.example" "/")

(* sessions.json's format (jttk1nm8): version 2, each session with its
   page token's hash; a file of version 1 (from before page tokens) gives
   no session, so that everyone signs in again once; a version 2 one
   without a page hash is refused. *)
let test_sessions_file () =
  let module S = Coalesce_server.Sessions in
  let dir = Filename.temp_dir "coalesce-sessions" "" in
  Fun.protect ~finally:(fun () -> rm_rf dir) @@ fun () ->
  let dd = Coalesce_server.Datadir.v dir in
  let file = Filename.concat dir "sessions.json" in
  let write s = Out_channel.with_open_bin file (fun oc -> output_string oc s) in
  let hash s = Digest.BLAKE256.to_hex (Digest.BLAKE256.string s) in
  let session ?page () =
    Printf.sprintf {|{"hash":%S,%s"principal":"ilias","created_at":"2026-11-24T00:00:00Z","expires_at":"2099-01-01T00:00:00Z"}|}
      (hash "cos_x") (match page with Some p -> Printf.sprintf {|"page_hash":%S,|} (hash p) | None -> "")
  in
  write (Printf.sprintf {|{"version":1,"sessions":[%s]}|} (session ()));
  Alcotest.(check bool) "version 1: dropped" true (S.find (S.load dd) "cos_x" = None);
  write (Printf.sprintf {|{"version":2,"sessions":[%s]}|} (session ()));
  (match S.load dd with _ -> Alcotest.fail "version 2 without a page hash: accepted" | exception Failure _ -> ());
  write (Printf.sprintf {|{"version":2,"sessions":[%s]}|} (session ~page:"cop_y" ()));
  match S.find (S.load dd) "cos_x" with
  | Some s ->
      Alcotest.(check bool) "its page token" true (S.page_token_ok s "cop_y");
      Alcotest.(check bool) "another" false (S.page_token_ok s "cop_z")
  | None -> Alcotest.fail "version 2: not loaded"

(* A logged-in browser: its cookie (name=value) and its page token
   (jttk1nm8). *)
type browser = { cookie : string; page : string }

let web_login ~sw ~server ?headers handle password =
  let ((_, header, body) as r) = login ~sw ~server ?headers handle password in
  status_is "login" 201 r;
  let set_cookie = Option.get (header "set-cookie") in
  let session = Result.get_ok (J.decode V1.Session.of_json body) in
  ({ cookie = List.hd (String.split_on_char ';' set_cookie); page = Option.get session.page_token }, session, set_cookie)

let web ~sw ~server ?(page = true) ?meth ?body b path =
  let headers =
    (("cookie", b.cookie) :: (if page then [ ("x-coalesce-page-token", b.page) ] else []))
    @ match body with Some _ -> [ ("content-type", "application/json") ] | None -> []
  in
  request ~sw ?meth ~headers ?body (server ^ "/api/v1/" ^ path)

let new_task_body = {|{"title": "From the browser", "description": "Made with a session cookie"}|}

let read_file path = In_channel.with_open_bin path In_channel.input_all

(* The host's mark (SPEC §5.1, ymjr1x7s): an agent's write with
   X-Coalesce-Via: host is marked via_host, stored with the entry (kept
   across a restart); only an agent's; an idempotent replay keeps it, and
   the same key without the mark is another request; on routes other than
   an entry's post the header changes nothing. *)
let test_host_mark () =
  let base = Filename.temp_dir "coalesce-mark" "" in
  let data = Filename.concat base "data" in
  Fun.protect ~finally:(fun () -> rm_rf base) @@ fun () ->
  let admin_token = ref "" and a = ref (Id.of_string_exn "00000000") in
  with_server ~data (fun ~sw ~server ~token ~data:_ ->
      admin_token := Option.get token;
      let admin, bob_c = setup ~sw ~server ~token in
      a := create admin "A" ~owner:bob;
      let target = Entry.Task !a in
      let host = C.As_host.of_client bob_c in
      ignore (ok (C.As_host.post host "demo" target Note "From bob's host."));
      ignore (ok (C.post bob_c "demo" target Note "From bob."));
      (* Only an agent has a host. *)
      expect_api 400 (C.As_host.post (C.As_host.of_client admin) "demo" target Note "A human's host?");
      (* A token of bob's own, for requests sent by hand. *)
      let bob_tok = snd (ok (C.create_token admin bob ~name:"raw" ())) in
      let raw ?(meth = `POST) ?(headers = []) ?key path body =
        request ~sw ~meth
          ~headers:
            ([ ("authorization", "Bearer " ^ bob_tok); ("content-type", "application/json") ]
            @ headers
            @ match key with Some k -> [ ("idempotency-key", k) ] | None -> [])
          ~body (Printf.sprintf "%s/api/v1/projects/demo/%s" server path)
      in
      let entries_path = Printf.sprintf "tasks/%s/entries" (Id.to_string !a) in
      status_is "an unknown mark" 400 (raw ~headers:[ ("x-coalesce-via", "agent") ] entries_path {|{"kind":"note","body":"?"}|});
      (* Idempotent: the replay keeps the mark; without it, another request. *)
      let via_bare = [ ("x-coalesce-via", "host") ] in
      let via = ("x-coalesce-marks", string_of_int Coalesce_core.Hosted.marks_version) :: via_bare in
      status_is "marked, keyed" 200 (raw ~headers:via ~key:"m-1" entries_path {|{"kind":"note","body":"Once, marked."}|});
      let (_, replayed, _) as again = raw ~headers:via ~key:"m-1" entries_path {|{"kind":"note","body":"Once, marked."}|} in
      status_is "replayed" 200 again;
      Alcotest.(check (option string)) "a replay" (Some "true") (replayed "idempotent-replayed");
      status_is "the same key, unmarked" 422 (raw ~key:"m-1" entries_path {|{"kind":"note","body":"Once, marked."}|});
      (* 7b: a host below the server's minimum of marks is refused, on a
         host-marked request and at its lease; at it, it passes. Below is
         1 since B1a: a host from before the typed value is always
         written. None sent reads 0: refused too. *)
      let below = string_of_int (Coalesce_core.Hosted.min_host_marks - 1) in
      Alcotest.(check string) "below: a pre-B1 host's version" "1" below;
      status_is "a host-marked request with no marks: refused" 409 (raw ~headers:via_bare entries_path {|{"kind":"note","body":"No marks."}|});
      let (st, hd, body) as r = raw ~headers:(("x-coalesce-marks", below) :: via_bare) entries_path {|{"kind":"note","body":"Too old."}|} in
      ignore hd;
      status_is "a host-marked request below the minimum: refused" 409 r;
      Alcotest.(check bool) "  host_too_old, said" true (contains body "host_too_old" && contains body "upgrade coalesce");
      ignore st;
      (* Not an integer: a 400, never read as 0 (and so never a misleading
         host_too_old once the minimum is 1). *)
      List.iter
        (fun v ->
          let (_, _, body) as r = raw ~headers:(("x-coalesce-marks", v) :: via_bare) entries_path {|{"kind":"note","body":"Unreadable."}|} in
          status_is (Printf.sprintf "marks %S: a 400" v) 400 r;
          Alcotest.(check bool) "  not an integer, said" true (contains body "not an integer"))
        [ "abc"; ""; "1.5" ];
      status_is "at the minimum: passes" 200
        (raw ~headers:(("x-coalesce-marks", string_of_int Coalesce_core.Hosted.min_host_marks) :: via_bare) entries_path {|{"kind":"note","body":"New enough."}|});
      let lease marks =
        request ~sw ~meth:`POST
          ~headers:[ ("authorization", "Bearer " ^ bob_tok); ("content-type", "application/json") ]
          ~body:(Printf.sprintf {|{"holder":"h-7b","host":"test","ttl":30,"marks":%d}|} marks)
          (Printf.sprintf "%s/api/v1/principals/bob/lease" server)
      in
      let (_, _, lbody) as l = lease (Coalesce_core.Hosted.min_host_marks - 1) in
      status_is "a lease below the minimum: refused" 409 l;
      Alcotest.(check bool) "  host_too_old, said" true (contains lbody "host_too_old");
      status_is "a lease at the minimum: taken" 200 (lease Coalesce_core.Hosted.marks_version);
      ignore
        (request ~sw ~meth:`DELETE ~headers:[ ("authorization", "Bearer " ^ bob_tok); ("content-type", "application/json") ]
           ~body:{|{"holder":"h-7b"}|} (Printf.sprintf "%s/api/v1/principals/bob/lease" server));
      (* Elsewhere the header changes nothing. *)
      status_is "a task edit with the header" 200
        (raw ~meth:`PATCH ~headers:via (Printf.sprintf "tasks/%s" (Id.to_string !a)) {|{"title":"A, renamed"}|}));
  with_server ~data (fun ~sw ~server ~token:_ ~data:_ ->
      let admin = client ~sw ~server !admin_token in
      let marks =
        List.map (fun (e : Entry.t) -> (e.body, e.via_host)) (ok (C.entries admin "demo" (Entry.Task !a)))
      in
      Alcotest.(check (list (pair string bool)))
        "marked as written, after a restart"
        [ ("From bob's host.", true); ("From bob.", false); ("Once, marked.", true); ("New enough.", true) ]
        marks;
      Alcotest.(check string) "shown" "bob (its agent host)"
        (Entry.author_shown (List.hd (ok (C.entries admin "demo" (Entry.Task !a))))))

(* The host's question (§5.1, ymjr1x7s): its agent's own (unmarked)
   writes cannot replace or close it; the host's can; those it asks answer
   it. *)
let test_host_question () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let a = create admin "A" ~owner:bob in
  let target = Entry.Task a in
  let host = C.As_host.of_client bob_c in
  let waiting_entry () = Option.map (fun (w : Task.waiting) -> w.entry) (ok (C.task admin "demo" a)).task.waiting in
  let posted = ok (C.As_host.post host ~choices:[ "Allow"; "Deny" ] "demo" target Question "@ilias may bob run `make`?") in
  let asked = waiting_entry () in
  Alcotest.(check bool) "asked" true (asked <> None);
  (* The post returns the new entry's key: the question's. *)
  Alcotest.(check bool) "its key returned" true (Option.equal Entry.Key.equal (Some posted.entry) asked);
  Alcotest.(check (option (list string))) "whom it asks, returned" (Some [ "ilias" ])
    (Option.map (fun s -> List.map Handle.to_string (Handle.Set.elements s)) posted.asks);
  Alcotest.(check bool) "a note asks no one" true
    ((ok (C.As_host.post host "demo" target Note "Asking ilias.")).asks = None);
  expect_api 409 ~reason:"host_question" (C.post bob_c ~choices:[ "Allow"; "Deny" ] "demo" target Question "@ilias may bob run `rm`?");
  expect_api 409 ~reason:"host_question" (C.post bob_c ~resolve:true "demo" target Note "Never mind.");
  Alcotest.(check bool) "still the host's question" true (waiting_entry () = asked);
  (* Its agent may still write beside it, leaving it as it is. *)
  ignore (ok (C.post bob_c "demo" target Note "Waiting for the permission."));
  Alcotest.(check bool) "a note leaves it" true (waiting_entry () = asked);
  (* The host replaces its own. *)
  ignore (ok (C.As_host.post host ~choices:[ "Allow"; "Deny" ] "demo" target Question "@ilias may bob run `make test`?"));
  let replaced = waiting_entry () in
  Alcotest.(check bool) "replaced by the host" true (replaced <> asked && replaced <> None);
  (* Those it asks answer it. *)
  ignore (ok (C.post admin "demo" target Message "Allow"));
  Alcotest.(check bool) "answered" true (waiting_entry () = None);
  (* The agent's own question is its own to replace. *)
  ignore (ok (C.post bob_c "demo" target Question "@ilias which colour?"));
  ignore (ok (C.post bob_c "demo" target Question "@ilias which shade?"));
  Alcotest.(check bool) "its own, replaced" true (waiting_entry () <> None)

(* A 404 says what was not found (details.what), for a client to act on:
   the collector of kept volumes destroys on "task" only (xjqryv5a). *)
let test_not_found_what () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let what = function Error (C.Api e) -> V1.Api_error.not_found_what e | _ -> None in
  let is w r = what r = Some w in
  Alcotest.(check bool) "a task that does not exist" true (is V1.Api_error.Task (C.task admin "demo" (Id.of_string_exn "zzzzzzz1")));
  ignore (ok (C.create_project admin ~id:"private" ~name:"Private"));
  Alcotest.(check bool) "a project one cannot see" true (is V1.Api_error.Project (C.task bob_c "private" (Id.of_string_exn "zzzzzzz1")));
  (* An older server's 404 says neither: not a task's. *)
  let e details = { V1.Api_error.status = 404; code = "not_found"; message = "no such task zzzzzzz1"; details } in
  Alcotest.(check bool) "no detail: none" true (V1.Api_error.not_found_what (e []) = None);
  (* A newer server's word: kept, not taken for a task's. *)
  Alcotest.(check bool) "another word: kept" true
    (V1.Api_error.not_found_what (e [ ("what", `String "artifact") ]) = Some (V1.Api_error.Other "artifact"))

(* The server's identity (bcne8w4x): served by GET /api, kept across a
   restart; a registry from before it gets one, kept; new-identity changes
   it. *)
let test_server_identity () =
  let base = Filename.temp_dir "coalesce-identity" "" in
  let data = Filename.concat base "data" in
  Fun.protect ~finally:(fun () -> rm_rf base) @@ fun () ->
  let first = ref None in
  with_server ~data (fun ~sw ~server ~token:_ ~data:_ ->
      let anon = C.make ~sw ~net:(Eio.Stdenv.net (env ())) ~server () in
      first := ok (C.server_id anon));
  Alcotest.(check bool) "served" true (Option.is_some !first);
  with_server ~data (fun ~sw ~server ~token:_ ~data:_ ->
      let anon = C.make ~sw ~net:(Eio.Stdenv.net (env ())) ~server () in
      Alcotest.(check (option string)) "kept across a restart" !first (ok (C.server_id anon)));
  (* A registry from before: no server_id in its file. *)
  let file = Filename.concat data "registry.json" in
  let j = Yojson.Safe.from_file file in
  let without = match j with `Assoc l -> `Assoc (List.remove_assoc "server_id" l) | j -> j in
  Yojson.Safe.to_file file without;
  let r = Option.get (Coalesce_server.Registry.load (Coalesce_server.Datadir.v data)) in
  let made = r.server_id in
  Alcotest.(check bool) "made for an older one" true (made <> "" && Some made <> !first);
  Alcotest.(check string) "and kept" made (Option.get (Coalesce_server.Registry.load (Coalesce_server.Datadir.v data))).server_id;
  let renewed = Coalesce_server.Http_server.admin_new_identity ~data in
  Alcotest.(check bool) "new-identity: another" true (renewed <> made);
  Alcotest.(check string) "and kept" renewed (Option.get (Coalesce_server.Registry.load (Coalesce_server.Datadir.v data))).server_id

(* A project in the registry whose store is not open (7msznjhn, step 1):
   'no such project', a 404, where a Hashtbl.find raised before. A state
   built by hand: a registry with the project, no store. *)
let test_project_without_store () =
  let module S = Coalesce_server in
  let root = Filename.temp_dir "coalesce-nostore" "" in
  Fun.protect ~finally:(fun () -> rm_rf root) @@ fun () ->
  let dd = S.Datadir.v root in
  let registry = S.Registry.empty dd in
  let p : V1.Principal.t =
    { handle = ilias; kind = Human; display_name = "Ilias"; sponsor = None; disabled = false; server_admin = true; profile = None; github = None }
  in
  ignore (S.Registry.add_principal registry p);
  ignore (S.Registry.create_project registry { id = "demo"; name = "Demo"; branch = "coalesce"; members = Handle.Map.singleton ilias V1.Role.Admin });
  let state =
    S.Server_state.create ~sizes:Coalesce_core.Sizes.default ~dd ~registry
      ~init_store:(fun ~principals:_ ~git_dir:_ _ ~actor:_ -> failwith "no store")
      ~open_store:(fun ~principals:_ ~git_dir:_ ~branch:_ -> failwith "no store")
      ~timeout:(fun _ f -> f ()) ()
  in
  (* A caller only for a verified credential: ilias's token, presented. *)
  let _, secret = S.Registry.new_token registry ~principal:ilias ~issued_by:ilias ~name:"t" ~now:(Timestamp.of_string_exn "2026-01-01T00:00:00Z") () in
  let req : S.Api_http.request =
    { meth = `GET; path = []; query = []; body = ""; header = (function "authorization" -> Some ("Bearer " ^ secret) | _ -> None) }
  in
  match S.Auth.project_for state (S.Auth.authenticate state req) "demo" ~required:V1.Role.Viewer with
  | _ -> Alcotest.fail "a project without a store answered"
  | exception S.Api_http.Fail e -> Alcotest.(check int) "404" 404 e.status

(* A request's body at most (hyvyfy85): 16 MiB, enforced while reading;
   past it, 413 (and the connection answered, not dropped). *)
let test_request_body () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  let a = create admin "Big" in
  let put n =
    request ~sw ~meth:`PUT
      ~headers:[ ("authorization", "Bearer " ^ Option.get token); ("content-type", "application/octet-stream") ]
      ~body:(String.make n 'x')
      (Printf.sprintf "%s/api/v1/projects/demo/tasks/%s/artifacts/big" server (Id.to_string a))
  in
  (* Declared past the limit, refused before reading: a client still
     sending its body may see the connection reset rather than read the
     413 (the raw checks below read it). *)
  (match put ((16 * 1024 * 1024) + 1) with
  | (413, _, _) -> ()
  | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> ()
  | (s, _, _) -> Alcotest.failf "past 16 MiB: %d" s);
  (* On the wire: after a 413 the connection is closed, so that what is
     left of the body is never read as a next request (here, a request
     smuggled behind it gets no answer). Declared too large, refused before
     reading; chunked, past the limit while reading. *)
  let port = int_of_string (List.nth (String.split_on_char ':' server) 2) in
  let raw head body =
    Eio.Switch.run @@ fun sw ->
    let net = Eio.Stdenv.net (env ()) in
    let flow = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
    let path = Printf.sprintf "/api/v1/projects/demo/tasks/%s/artifacts/big" (Id.to_string a) in
    let smuggled = "GET /api/v1/whoami HTTP/1.1\r\nhost: x\r\nauthorization: Bearer " ^ Option.get token ^ "\r\n\r\n" in
    (try
       Eio.Flow.copy_string
         (Printf.sprintf "PUT %s HTTP/1.1\r\nhost: x\r\nauthorization: Bearer %s\r\n%s\r\n%s%s" path (Option.get token) head body smuggled)
         flow
     with _ -> ());
    let buf = Buffer.create 1024 in
    let chunk = Cstruct.create 4096 in
    let rec read () =
      match Eio.Flow.single_read flow chunk with
      | n -> Buffer.add_string buf (Cstruct.to_string ~len:n chunk); read ()
      | exception (End_of_file | Eio.Io _) -> ()
    in
    (match Eio.Time.with_timeout (Eio.Stdenv.clock (env ())) 10. (fun () -> Ok (read ())) with Ok () -> () | Error `Timeout -> Alcotest.fail "the connection was kept open");
    Buffer.contents buf
  in
  let responses s =
    let rec count i n = match String.index_from_opt s i 'H' with
      | Some j when j + 8 <= String.length s && String.sub s j 8 = "HTTP/1.1" -> count (j + 8) (n + 1)
      | Some j -> count (j + 1) n
      | None -> n in
    count 0 0
  in
  let declared = raw (Printf.sprintf "content-length: %d\r\n" ((16 * 1024 * 1024) + 1)) "xxxx" in
  Alcotest.(check bool) "declared: 413" true (contains declared "HTTP/1.1 413");
  Alcotest.(check int) "declared: one answer, then closed" 1 (responses declared);
  let big = String.make (17 * 1024 * 1024) 'x' in
  let chunked = raw "transfer-encoding: chunked\r\n" (Printf.sprintf "%x\r\n%s\r\n0\r\n\r\n" (String.length big) big) in
  Alcotest.(check bool) "chunked: 413" true (contains chunked "HTTP/1.1 413");
  Alcotest.(check int) "chunked: one answer, then closed" 1 (responses chunked);
  status_is "an artifact past 10 MiB: refused by its own limit" 400 (put ((10 * 1024 * 1024) + 1));
  status_is "10 MiB" 200 (put (10 * 1024 * 1024))

(* Idempotency keys (§9.2): a write repeated with its key acts once and
   gets the first response; the same key with another request is refused;
   keys are per principal. *)
let test_idempotency () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, bob_c = setup ~sw ~server ~token in
  let a = create admin "Idempotent" ~owner:bob in
  let entries () = List.length (ok (C.entries admin "demo" (Entry.Task a))) in
  let post key body =
    request ~sw ~meth:`POST
      ~headers:[ ("authorization", "Bearer " ^ Option.get token); ("content-type", "application/json"); ("idempotency-key", key) ]
      ~body:(Printf.sprintf {|{"kind":"note","body":"%s"}|} body)
      (Printf.sprintf "%s/api/v1/projects/demo/tasks/%s/entries" server (Id.to_string a))
  in
  let ((_, header1, body1) as first) = post "k-1" "Once." in
  status_is "first" 200 first;
  Alcotest.(check (option string)) "first: not replayed" None (header1 "idempotent-replayed");
  let ((_, header2, body2) as again) = post "k-1" "Once." in
  status_is "again" 200 again;
  Alcotest.(check (option string)) "again: replayed" (Some "true") (header2 "idempotent-replayed");
  Alcotest.(check string) "the same response" body1 body2;
  Alcotest.(check int) "posted once" 1 (entries ());
  status_is "another request, same key" 422 (post "k-1" "Twice?");
  status_is "an invalid key" 400 (post "with space" "x");
  status_is "another key" 200 (post "k-2" "Once.");
  Alcotest.(check int) "posted again" 2 (entries ());
  (* Through the client: a block of writes run twice with the same base. *)
  let run () =
    C.with_idempotency "tool-call-7" (fun () ->
        ignore (ok (C.post bob_c "demo" (Entry.Task a) Note "First write."));
        ignore (ok (C.post bob_c "demo" (Entry.Task a) Note "Second write.")))
  in
  run ();
  run ();
  Alcotest.(check int) "each write once" 4 (entries ());
  (* Keys are per principal: the same key by ilias is another write. *)
  C.with_idempotency "tool-call-7" (fun () -> ignore (ok (C.post admin "demo" (Entry.Task a) Note "First write.")));
  Alcotest.(check int) "per principal" 5 (entries ());
  (* A repeat while the first attempt runs waits for its response; server
     errors are not recorded. *)
  let module I = Coalesce_server.Idempotency in
  let t = I.v () in
  let runs = ref 0 and gate, open_gate = Eio.Promise.create () in
  let slow () =
    incr runs;
    Eio.Promise.await gate;
    200
  in
  let keep s = s < 500 in
  let show = function `Fresh s -> Printf.sprintf "fresh %d" s | `Replayed s -> Printf.sprintf "replayed %d" s | `Reused -> "reused" in
  let first = Eio.Fiber.fork_promise ~sw (fun () -> I.run t ~scope:"p" ~key:"k" ~fingerprint:"f" ~keep slow) in
  let second = Eio.Fiber.fork_promise ~sw (fun () -> I.run t ~scope:"p" ~key:"k" ~fingerprint:"f" ~keep slow) in
  Alcotest.(check string) "another request meanwhile" "reused" (show (I.run t ~scope:"p" ~key:"k" ~fingerprint:"g" ~keep slow));
  Eio.Promise.resolve open_gate ();
  Alcotest.(check (pair string string)) "one run, one replay" ("fresh 200", "replayed 200")
    (show (Eio.Promise.await_exn first), show (Eio.Promise.await_exn second));
  Alcotest.(check int) "ran once" 1 !runs;
  ignore (I.run t ~scope:"p" ~key:"e" ~fingerprint:"f" ~keep (fun () -> 503));
  Alcotest.(check string) "a server error runs again" "fresh 200" (show (I.run t ~scope:"p" ~key:"e" ~fingerprint:"f" ~keep (fun () -> 200)))

let test_web_sessions () =
  with_server @@ fun ~sw ~server ~token ~data ->
  let admin, bob_c = setup ~sw ~server ~token in
  let pw = "correct horse battery" in
  (* Passwords: humans only, one's own or anyone's as a server admin. *)
  expect_api 400 (C.set_password admin ilias "short");
  expect_api 400 (C.set_password admin bob "agents have none");
  expect_api 403 (C.set_password bob_c ilias "not yours to set");
  ok (C.set_password admin ilias pw);
  let registry = read_file (Filename.concat data "registry.json") in
  Alcotest.(check bool) "argon2id hash stored" true (contains registry "$argon2id$v=19$");
  Alcotest.(check bool) "password not stored" false (contains registry pw);
  (* Failed logins look alike. *)
  status_is "wrong password" 401 (login ~sw ~server "ilias" "wrong password");
  status_is "unknown handle" 401 (login ~sw ~server "nobody" pw);
  status_is "agent" 401 (login ~sw ~server "bob" pw);
  status_is "malformed" 400
    (request ~sw ~meth:`POST ~body:"{}" ~headers:[ ("content-type", "application/json") ] (server ^ "/api/v1/session"));
  (* Login: the cookie's flags, and the session in the body. *)
  let b, session, set_cookie = web_login ~sw ~server "ilias" pw in
  Alcotest.(check string) "principal" "ilias" (Handle.to_string session.principal.handle);
  List.iter
    (fun flag -> Alcotest.(check bool) ("cookie has " ^ flag) true (contains set_cookie flag))
    [ "coalesce_session=cos_"; "; HttpOnly"; "; SameSite=Strict"; "; Path=/api"; "; Max-Age=604800" ];
  Alcotest.(check bool) "not Secure over http" false (contains set_cookie "Secure");
  let id = String.sub b.cookie (String.length "coalesce_session=") (String.length b.cookie - String.length "coalesce_session=") in
  Alcotest.(check bool) "session id not stored" false (contains (read_file (Filename.concat data "sessions.json")) id);
  (* Behind a TLS proxy, the cookie is Secure. *)
  let _, _, secure = web_login ~sw ~server ~headers:[ ("x-forwarded-proto", "https") ] "ilias" pw in
  Alcotest.(check bool) "Secure behind https" true (contains secure "; Secure");
  (* The page token (jttk1nm8): given once, at sign-in, stored nowhere
     but hashed; the cookie alone opens nothing, reads included. *)
  Alcotest.(check bool) "page token not stored" false (contains (read_file (Filename.concat data "sessions.json")) b.page);
  let ((_, _, body) as r) = web ~sw ~server ~page:false b "whoami" in
  status_is "a read by the cookie alone" 403 r;
  Alcotest.(check bool) "reason page_token" true (contains body {|"reason":"page_token"|});
  let ((_, _, me) as r) = web ~sw ~server b "whoami" in
  status_is "whoami by cookie and page token" 200 r;
  Alcotest.(check bool) "whoami is ilias" true (contains me {|"handle":"ilias"|});
  status_is "GET session by the cookie alone" 403 (web ~sw ~server ~page:false b "session");
  let ((_, header, current) as r) = web ~sw ~server b "session" in
  status_is "GET session" 200 r;
  Alcotest.(check (option string)) "GET session: no page token in it" None (Result.get_ok (J.decode V1.Session.of_json current)).page_token;
  Alcotest.(check (option string)) "not cached" (Some "no-store") (header "cache-control");
  (* Another session's page token, with this cookie: refused. *)
  let other, _, _ = web_login ~sw ~server "ilias" pw in
  status_is "another session's page token" 403 (web ~sw ~server { b with page = other.page } "whoami");
  status_is "GET session without cookie" 401 (request ~sw (server ^ "/api/v1/session"));
  status_is "no credentials" 401 (request ~sw (server ^ "/api/v1/whoami"));
  status_is "unknown session" 401
    (request ~sw ~headers:[ ("cookie", "coalesce_session=cos_forged") ] (server ^ "/api/v1/whoami"));
  (* Writes too. The old header opens nothing either. *)
  let ((_, _, body) as r) = web ~sw ~server ~page:false ~meth:`POST ~body:new_task_body b "projects/demo/tasks" in
  status_is "write without the page token" 403 r;
  Alcotest.(check bool) "reason page_token" true (contains body {|"reason":"page_token"|});
  status_is "write with a wrong page token" 403
    (request ~sw ~meth:`POST ~body:new_task_body
       ~headers:[ ("cookie", b.cookie); ("x-coalesce-page-token", "cop_" ^ String.make 64 '0'); ("content-type", "application/json") ]
       (server ^ "/api/v1/projects/demo/tasks"));
  status_is "write with the old CSRF header" 403
    (request ~sw ~meth:`POST ~body:new_task_body
       ~headers:[ ("cookie", b.cookie); ("x-csrf-token", b.page); ("content-type", "application/json") ]
       (server ^ "/api/v1/projects/demo/tasks"));
  let ((_, _, created) as r) = web ~sw ~server ~meth:`POST ~body:new_task_body b "projects/demo/tasks" in
  status_is "write with the page token" 200 r;
  Alcotest.(check bool) "created by ilias" true (contains created {|"created_by":"ilias"|});
  (* The live stream: the cookie alone opens nothing; with the page token
     (the page reads it with fetch). Logging out ends it. *)
  Eio.Switch.run (fun sw ->
      let http = Cohttp_eio.Client.make ~https:None (Eio.Stdenv.net (env ())) in
      let resp, stream =
        Cohttp_eio.Client.call http ~sw
          ~headers:(Http.Header.of_list [ ("cookie", b.cookie); ("x-coalesce-page-token", b.page); ("accept", "text/event-stream") ])
          `GET
          (Uri.of_string (server ^ "/api/v1/events"))
      in
      Alcotest.(check int) "events by cookie" 200 (Http.Status.to_int (Http.Response.status resp));
      let buf = Buffer.create 256 and chunk = Cstruct.create 4096 in
      let read () =
        match Eio.Flow.single_read stream chunk with
        | n ->
            Buffer.add_string buf (Cstruct.to_string ~len:n chunk);
            true
        | exception End_of_file -> false
      in
      let within what f =
        match Eio.Time.with_timeout (Eio.Stdenv.clock (env ())) 5. (fun () -> Ok (f ())) with
        | Ok () -> ()
        | Error `Timeout -> Alcotest.failf "%s: timed out" what
      in
      within "hello" (fun () ->
          while (not (contains (Buffer.contents buf) "event: hello")) && read () do
            ()
          done);
      Alcotest.(check bool) "hello received" true (contains (Buffer.contents buf) "event: hello");
      status_is "logout without the page token" 403 (web ~sw ~server ~page:false ~meth:`DELETE b "session");
      let ((_, header, _) as r) = web ~sw ~server ~meth:`DELETE b "session" in
      status_is "logout" 200 r;
      Alcotest.(check bool) "cookie cleared" true (contains (Option.get (header "set-cookie")) "Max-Age=0");
      within "end of stream" (fun () -> while read () do () done));
  status_is "events by the cookie alone" 403 (web ~sw ~server ~page:false other "events");
  status_is "after logout" 401 (web ~sw ~server b "whoami");
  status_is "events after logout" 401 (web ~sw ~server b "events");
  (* Expiry. *)
  let b, _, _ = web_login ~sw ~server "ilias" pw in
  status_is "fresh session" 200 (web ~sw ~server b "whoami");
  let app = Option.get !app_ref in
  Sessions.expire_all app.sessions ~at:(Timestamp.of_string_exn "2026-01-01T00:00:00Z");
  status_is "expired session" 401 (web ~sw ~server b "whoami");
  (* Bearer tokens need no CSRF token, cookie or not. *)
  ignore (create admin "By token")

let test_password_change () =
  with_server @@ fun ~sw ~server ~token ~data ->
  let admin, _ = setup ~sw ~server ~token in
  let pw1 = "first password" and pw2 = "second password" and pw3 = "third password" in
  ok (C.set_password admin ilias pw1);
  let b1, _, _ = web_login ~sw ~server "ilias" pw1 in
  let b2, _, _ = web_login ~sw ~server "ilias" pw1 in
  let change ?current b password =
    web ~sw ~server ~meth:`PUT b "principals/ilias/password"
      ~body:(J.to_string (J.obj J.[ "password" @: string password; opt "current_password" string current ]))
  in
  (* From a session, the current password is required. *)
  let ((_, _, body) as r) = change b1 pw2 in
  status_is "without current password" 403 r;
  Alcotest.(check bool) "reason" true (contains body {|"reason":"current_password"|});
  status_is "wrong current password" 403 (change ~current:"not it at all" b1 pw2);
  status_is "with current password" 200 (change ~current:pw1 b1 pw2);
  (* The other sessions end; this one goes on. *)
  status_is "this session" 200 (web ~sw ~server b1 "whoami");
  status_is "other session" 401 (web ~sw ~server b2 "whoami");
  status_is "old password" 401 (login ~sw ~server "ilias" pw1);
  let b3, _, _ = web_login ~sw ~server "ilias" pw2 in
  (* With a token, no current password; every session ends. *)
  ok (C.set_password admin ilias pw3);
  status_is "session after a token change" 401 (web ~sw ~server b1 "whoami");
  status_is "other session after a token change" 401 (web ~sw ~server b3 "whoami");
  ignore (web_login ~sw ~server "ilias" pw3);
  Alcotest.(check bool) "sessions.json written" true (Sys.file_exists (Filename.concat data "sessions.json"))

let test_session_restart () =
  let data = Filename.concat (Filename.temp_dir "coalesce-server" "") "data" in
  Fun.protect ~finally:(fun () -> rm_rf (Filename.dirname data)) @@ fun () ->
  let pw = "persistent password" in
  let b =
    with_server ~data @@ fun ~sw ~server ~token ~data:_ ->
    let admin = client ~sw ~server (Option.get token) in
    ok (C.set_password admin ilias pw);
    let b, _, _ = web_login ~sw ~server "ilias" pw in
    b
  in
  with_server ~data @@ fun ~sw ~server ~token:_ ~data:_ ->
  status_is "session after restart" 200 (web ~sw ~server b "whoami");
  status_is "write after restart" 201 (web ~sw ~server ~meth:`POST ~body:{|{"id": "demo", "name": "Demo"}|} b "projects")

let test_login_rate_limit () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  let carol = h "carol" in
  ignore (ok (C.add_principal admin ~handle:carol ~kind:Human ~display_name:"Carol" ()));
  ok (C.set_password admin carol "carol's password");
  ok (C.set_password admin ilias "ilias's password");
  for i = 1 to Sessions.Limiter.max_failures do
    status_is (Printf.sprintf "failure %d" i) 401 (login ~sw ~server "carol" "guess")
  done;
  (* Even the right password is refused now, without being checked. *)
  let ((_, header, body) as r) = login ~sw ~server "carol" "carol's password" in
  status_is "limited" 429 r;
  Alcotest.(check bool) "code" true (contains body {|"code":"rate_limited"|});
  Alcotest.(check bool) "Retry-After" true (Option.is_some (header "retry-after"));
  (* Other handles are not affected. *)
  ignore (web_login ~sw ~server "ilias" "ilias's password")

(* An agent's tokens, managed by its sponsor (r63bnzvn): listed, revoked
   and created by it, besides server admins; the agent lists and revokes
   its own but never creates one; nobody else, and only the tokens of the
   principal in the path. *)
let test_sponsor_tokens () =
  with_server @@ fun ~sw ~server ~token ~data:_ ->
  let admin, _ = setup ~sw ~server ~token in
  let carol = h "carol" and frank = h "frank" and dave = h "dave" and erin = h "erin" in
  ignore (ok (C.add_principal admin ~handle:carol ~kind:Human ()));
  ignore (ok (C.add_principal admin ~handle:frank ~kind:Human ()));
  ignore (ok (C.add_principal admin ~handle:dave ~kind:Agent ~sponsor:carol ()));
  ignore (ok (C.add_principal admin ~handle:erin ~kind:Agent ~sponsor:ilias ()));
  let client_of who = let _, tk = ok (C.create_token admin who ~name:"t" ()) in (client ~sw ~server tk, tk) in
  let carol_c, _ = client_of carol and dave_c, _ = client_of dave and erin_c, _ = client_of erin in
  ignore (client_of frank);
  let ids who = List.map (fun (x : V1.Token_info.t) -> x.id) (ok (C.tokens admin who)) in
  (* carol, dave's sponsor: lists and revokes dave's tokens. *)
  let d1, d1_secret = ok (C.create_token admin dave ~name:"d1" ()) in
  Alcotest.(check bool) "the sponsor lists them" true (List.exists (fun (x : V1.Token_info.t) -> x.id = d1) (ok (C.tokens carol_c dave)));
  ok (C.revoke_token carol_c dave d1);
  expect_api 401 (C.whoami (client ~sw ~server d1_secret));
  (* Not another sponsor's agent, nor a human. *)
  expect_api 403 (C.tokens carol_c erin);
  expect_api 403 (C.revoke_token carol_c erin (List.hd (ids erin)));
  expect_api 403 (C.tokens carol_c frank);
  (* Only the tokens of the principal in the path: erin's id under dave's
     path is not found, and erin's token still works. *)
  expect_api 404 (C.revoke_token carol_c dave (List.hd (ids erin)));
  ignore (ok (C.whoami erin_c));
  (* An agent: its own tokens, not another agent's. *)
  ignore (ok (C.tokens dave_c dave));
  let d2, d2_secret = ok (C.create_token admin dave ~name:"d2" ()) in
  ok (C.revoke_token dave_c dave d2);
  expect_api 401 (C.whoami (client ~sw ~server d2_secret));
  expect_api 403 (C.tokens dave_c erin);
  (* Who issued each (977ecf8w): a sponsor's for its agent names the
     sponsor; one the admin made, the admin; admin init's, the admin. *)
  let d3, _ = ok (C.create_token carol_c dave ~name:"d3" ()) in
  let issuer who id = (List.find (fun (x : V1.Token_info.t) -> x.id = id) (ok (C.tokens admin who))).issued_by in
  Alcotest.(check (option string)) "issued by its sponsor" (Some "carol") (Option.map Handle.to_string (issuer dave d3));
  Alcotest.(check (option string)) "issued by the admin" (Some "ilias")
    (Option.map Handle.to_string (issuer erin (List.hd (ids erin))));
  Alcotest.(check (list (option string))) "admin init's: the admin"
    [ Some "ilias" ]
    (List.filter_map
       (fun (x : V1.Token_info.t) -> if x.name = "admin init" then Some (Option.map Handle.to_string x.issued_by) else None)
       (ok (C.tokens admin ilias)));
  expect_api 403 (C.revoke_token dave_c erin (List.hd (ids erin)));
  (* Creating (Ilias on r63bnzvn): the sponsor for its agent; never an
     agent for itself. *)
  let d3, d3_secret = ok (C.create_token carol_c dave ~name:"from carol" ()) in
  ignore (ok (C.whoami (client ~sw ~server d3_secret)));
  expect_api 403 (C.create_token dave_c dave ~name:"mine" ());
  expect_api 403 (C.create_token carol_c erin ~name:"not mine" ());
  ignore (ok (C.create_token carol_c carol ~name:"a human, for itself" ()));
  (* Every token revoked by the sponsor: the agent can do nothing, not
     even mint itself another. *)
  List.iter (fun id -> ok (C.revoke_token carol_c dave id)) (List.map (fun (x : V1.Token_info.t) -> x.id) (ok (C.tokens carol_c dave)));
  ignore d3;
  expect_api 401 (C.whoami dave_c);
  expect_api 401 (C.create_token dave_c dave ~name:"again" ());
  (* A former sponsor: no longer. *)
  ignore (ok (C.set_sponsor admin dave (Some ilias)));
  expect_api 403 (C.tokens carol_c dave)

(* The registry's integrity rules (Registry), one by one, without HTTP:
   each refused change leaves the registry as it was. *)
let test_registry_rules () =
  let module R = Registry in
  let data = Filename.concat (Filename.temp_dir "coalesce-registry" "") "data" in
  Fun.protect ~finally:(fun () -> rm_rf (Filename.dirname data)) @@ fun () ->
  Unix.mkdir data 0o755;
  let r = R.empty (Datadir.v data) in
  let principal ?(kind = V1.Principal.Human) ?sponsor ?profile ?github handle =
    { V1.Principal.handle = h handle; kind; display_name = handle; sponsor; disabled = false; server_admin = false; profile; github }
  in
  let profile name = Result.get_ok (V1.Profile.make ~name ~runtime:Sandbox ~agent:"claude" ~permissions:`Auto ()) in
  let refused what expected result =
    match result with
    | Ok _ -> Alcotest.failf "%s: accepted" what
    | Error e -> Alcotest.(check bool) what true (e = expected)
  in
  let ok what = function Ok x -> x | Error _ -> Alcotest.failf "%s: refused" what in
  ok "ilias" (R.add_principal r (principal "ilias"));
  refused "a handle taken" R.Principal_exists (R.add_principal r (principal "ilias"));
  refused "a human with a profile" R.Profile_for_non_agent (R.add_principal r (principal ~profile:"p" "bob"));
  refused "an agent with no such profile" (R.No_such_profile "p")
    (R.add_principal r (principal ~kind:Agent ~sponsor:ilias ~profile:"p" "claude"));
  Alcotest.(check bool) "a new profile" false (ok "a profile" (R.put_profile r (profile "p")));
  ok "an agent with its profile" (R.add_principal r (principal ~kind:Agent ~sponsor:ilias ~profile:"p" "claude"));
  (* An agent's sponsor: one, existing, human, enabled. *)
  refused "an agent without a sponsor" R.No_sponsor (R.add_principal r (principal ~kind:Agent "a1"));
  refused "a human with a sponsor" R.Sponsor_for_non_agent (R.add_principal r (principal ~sponsor:ilias "h1"));
  refused "a sponsor that is nobody" (R.Sponsor_unknown (h "nobody"))
    (R.add_principal r (principal ~kind:Agent ~sponsor:(h "nobody") "a1"));
  refused "an agent's sponsor an agent" (R.Sponsor_not_human (h "claude"))
    (R.add_principal r (principal ~kind:Agent ~sponsor:(h "claude") "a1"));
  ok "an agent sponsored" (R.add_principal r (principal ~kind:Agent ~sponsor:ilias "a1"));
  refused "its sponsor removed" R.No_sponsor (R.update_principal r (principal ~kind:Agent "a1"));
  (* A sponsor disabled later: its agents stay, named; acceptable as they
     are, but no agent gets a disabled sponsor. *)
  ok "carol" (R.add_principal r (principal "carol"));
  ok "a2, carol's" (R.add_principal r (principal ~kind:Agent ~sponsor:(h "carol") "a2"));
  Alcotest.(check (list string)) "carol's agents" [ "a2" ] (List.map Handle.to_string (R.unsponsored r (h "carol")));
  ok "carol disabled" (R.disable r (h "carol"));
  ok "a2 edited, its sponsor unchanged" (R.update_principal r (principal ~kind:Agent ~sponsor:(h "carol") ~github:"a2-gh" "a2"));
  refused "a disabled sponsor given" (R.Sponsor_disabled (h "carol"))
    (R.update_principal r (principal ~kind:Agent ~sponsor:(h "carol") "a1"));
  ok "a2 re-sponsored" (R.update_principal r (principal ~kind:Agent ~sponsor:ilias ~github:"a2-gh" "a2"));
  (* GitHub logins: one principal's, whatever the case. *)
  ok "a login" (R.update_principal r (principal ~github:"Ilias-GH" "ilias"));
  ok "bob" (R.add_principal r (principal "bob"));
  refused "a login taken, in another case" (R.Github_taken { login = "ilias-gh"; by = ilias })
    (R.update_principal r (principal ~github:"ilias-gh" "bob"));
  refused "no such principal" R.No_such_principal (R.update_principal r (principal "nobody"));
  (* Profiles: removed only when nobody uses them. *)
  refused "a profile in use" (R.Profile_in_use [ h "claude" ]) (R.delete_profile r "p");
  refused "no such profile" R.Profile_not_found (R.delete_profile r "q");
  (* Projects: an id once; a project keeps an enabled admin. *)
  let project = { R.id = "demo"; name = "Demo"; branch = "coalesce"; members = Handle.Map.singleton ilias V1.Role.Admin } in
  ok "a project" (R.create_project r project);
  refused "a project id taken" (R.Project_exists "demo") (R.create_project r project);
  let demo () = Option.get (R.find_project r "demo") in
  refused "the last admin demoted" R.Last_admin (R.member_change r (demo ()) ilias (Some V1.Role.Member));
  refused "the last admin removed" R.Last_admin (R.member_change r (demo ()) ilias None);
  refused "a role for nobody" R.No_such_principal (R.member_change r (demo ()) (h "nobody") (Some V1.Role.Member));
  ok "removing nobody" (R.member_change r (demo ()) (h "nobody") None) ();
  (* Checked now, done later: nothing changes until the commit. *)
  let commit = ok "bob an admin" (R.member_change r (demo ()) (h "bob") (Some V1.Role.Admin)) in
  Alcotest.(check bool) "not yet" false (Handle.Map.mem (h "bob") (demo ()).members);
  commit ();
  Alcotest.(check bool) "done" true (Handle.Map.find_opt (h "bob") (demo ()).members = Some V1.Role.Admin);
  ok "now ilias may go" (R.member_change r (demo ()) ilias None) ();
  (* A disabled admin does not count. *)
  ok "bob disabled" (R.disable r (h "bob"));
  refused "disabling nobody" R.No_such_principal (R.disable r (h "nobody"));
  refused "only a disabled admin left" R.Last_admin (R.member_change r (demo ()) (h "bob") None)

let () =
  Eio_main.run @@ fun env ->
  env_ref := Some env;
  Alcotest.run ~and_exit:false "coalesce.server"
    [
      ( "server",
        [
          Alcotest.test_case "directories made as a path needs them (5bmqx0tx)" `Quick test_dirs;
          Alcotest.test_case "basics and auth" `Quick test_basics;
          Alcotest.test_case "random bytes and hex" `Quick test_random;
          Alcotest.test_case "the registry's integrity rules" `Quick test_registry_rules;
          Alcotest.test_case "a sponsor manages its agent's tokens" `Quick test_sponsor_tokens;
          Alcotest.test_case "tasks and notifications" `Quick test_tasks_and_notifications;
          Alcotest.test_case "a request's link rels" `Quick test_link_rels;
          Alcotest.test_case "blank texts at the edge" `Quick test_blank_texts;
          Alcotest.test_case "log and context" `Quick test_log_and_context;
          Alcotest.test_case "questions" `Quick test_questions;
          Alcotest.test_case "questions on a done task (dncsnw0y)" `Quick test_questions_done;
          Alcotest.test_case "idempotency keys" `Quick test_idempotency;
          Alcotest.test_case "project repository" `Quick test_repository;
          Alcotest.test_case "leases and presence" `Quick test_leases;
          Alcotest.test_case "restart catch-up" `Quick test_restart_catch_up;
          Alcotest.test_case "the host's mark" `Quick test_host_mark;
          Alcotest.test_case "the host's question" `Quick test_host_question;
          Alcotest.test_case "a request's body" `Quick test_request_body;
          Alcotest.test_case "a project without a store" `Quick test_project_without_store;
          Alcotest.test_case "the server's identity" `Quick test_server_identity;
          Alcotest.test_case "what a 404 did not find" `Quick test_not_found_what;
          Alcotest.test_case "roles and tokens" `Quick test_roles;
          Alcotest.test_case "a DELETE without a body" `Quick test_bodyless_delete;
          Alcotest.test_case "profiles" `Quick test_profiles;
          Alcotest.test_case "profiles: checked, a stored invalid one" `Quick test_profile_stored_invalid;
          Alcotest.test_case "registry.json: its own format, strict" `Quick test_registry_file;
          Alcotest.test_case "GitHub logins" `Quick test_github_logins;
          Alcotest.test_case "reviewers" `Quick test_reviewers;
          Alcotest.test_case "leaving a project" `Quick test_leaving;
          Alcotest.test_case "malformed bodies: 400" `Quick test_malformed_bodies;
          Alcotest.test_case "restricted tokens" `Quick test_restricted_tokens;
          Alcotest.test_case "restricted tokens: every route" `Quick test_restricted_routes;
          Alcotest.test_case "concurrent claim" `Quick test_concurrent_claim;
          Alcotest.test_case "validated pushes" `Quick test_push;
          Alcotest.test_case "the server's sizes" `Quick test_sizes_setting;
          Alcotest.test_case "a raised size" `Quick test_sizes_raised;
          Alcotest.test_case "a size lowered over what is there" `Quick test_sizes_lowered;
          Alcotest.test_case "the bundle at the corners" `Quick test_bundle_corners;
          Alcotest.test_case "the bundle at the defaults" `Quick test_bundle_defaults;
          Alcotest.test_case "the timeline paged" `Quick test_timeline_pages;
          Alcotest.test_case "notification kinds" `Quick test_notification_kinds;
          Alcotest.test_case "readiness" `Quick test_readiness;
          Alcotest.test_case "a damaged publication cursor" `Quick test_damaged_cursor;
          Alcotest.test_case "projects that cannot be opened" `Quick test_broken_projects;
          Alcotest.test_case "a cursor the store cannot start from" `Quick test_unusable_cursor;
          Alcotest.test_case "the bundle bounded at the source" `Quick test_bounded_context;
          Alcotest.test_case "hook upgrade" `Quick test_hook_upgrade;
          Alcotest.test_case "web UI" `Quick test_web_ui;
          Alcotest.test_case "SSE decoder" `Quick test_sse_decoder;
          Alcotest.test_case "live events" `Quick test_live_events;
          Alcotest.test_case "web sessions" `Quick test_web_sessions;
          Alcotest.test_case "sessions.json, its format" `Quick test_sessions_file;
          Alcotest.test_case "the allowed hosts" `Quick test_allowed_hosts;
          Alcotest.test_case "the host's fields, its host's only" `Quick test_host_fields_rule;
          Alcotest.test_case "the host's value: O14's road" `Quick test_hosted_road;
          Alcotest.test_case "an agent's rights, through the API" `Quick test_rights_api;
          Alcotest.test_case "one notion of membership" `Quick test_membership;
          Alcotest.test_case "an agent's writes, limited at the server" `Quick test_write_limits;
          Alcotest.test_case "password change" `Quick test_password_change;
          Alcotest.test_case "sessions survive a restart" `Quick test_session_restart;
          Alcotest.test_case "failed login limit" `Quick test_login_rate_limit;
        ] );
    ]
