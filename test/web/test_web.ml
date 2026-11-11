(* Native tests of the web UI's pure update/view logic (web/task_list.ml),
   on the sample tasks shipped in web/index.html. The same code runs in the
   browser; test/web/dom_test.js checks the DOM side under node. *)

open Coalesce_core
open Coalesce_api
module T = Coalesce_web.Task_list

let id = Id.of_string_exn
let now () = Timestamp.of_string_exn "2026-11-11T18:00:00Z"

let sample =
  lazy
    (let html = In_channel.with_open_bin "../../web/index.html" In_channel.input_all in
     let start_tag = {|<script type="application/json" id="sample-tasks">|} in
     let find_from i sub =
       let n = String.length sub in
       let rec go i =
         if i + n > String.length html then Alcotest.failf "%S not found in index.html" sub
         else if String.sub html i n = sub then i
         else go (i + 1)
       in
       go i
     in
     let start = find_from 0 start_tag + String.length start_tag in
     let stop = find_from start "</script>" in
     match J.decode (J.get_list V1.Task_view.of_json) (String.sub html start (stop - start)) with
     | Ok tasks -> tasks
     | Error e -> Alcotest.failf "sample tasks: %s" e)

let model () = T.init (Lazy.force sample)
let find (m : T.model) i = List.find (fun (v : V1.Task_view.t) -> Id.equal v.task.id i) m.tasks

let status m i =
  let v = find m i in
  (Eff.to_string v.effective_status, v.readiness)

let pair = Alcotest.(pair string (option string))

(* Ids of the sample: aaaa0001 is a ready in_progress leaf with dependents
   bbbb0002 and cccc0003, children of pppp0000; eeee0005 depends on
   pppp0000; dddd0004 is a ready root; ffff0006 is done. *)
let a = id "aaaa0001"
let b = id "bbbb0002"
let c = id "cccc0003"
let d = id "dddd0004"
let e = id "eeee0005"
let f = id "ffff0006"
let p = id "pppp0000"

let test_sample () =
  let m = model () in
  Alcotest.(check int) "tasks" 7 (List.length m.tasks);
  Alcotest.check pair "a" ("in_progress", Some "ready") (status m a);
  Alcotest.check pair "b" ("todo", Some "blocked") (status m b)

let test_complete () =
  let m = model () in
  let m' = T.update ~now m (T.Complete a) in
  Alcotest.(check (option string)) "no error" None m'.error;
  Alcotest.check pair "a done" ("done", None) (status m' a);
  Alcotest.check pair "b ready" ("todo", Some "ready") (status m' b);
  Alcotest.check pair "c ready" ("todo", Some "ready") (status m' c);
  Alcotest.check pair "p in progress" ("in_progress", None) (status m' p);
  Alcotest.check pair "e still blocked" ("todo", Some "blocked") (status m' e);
  (* Unchanged views stay physically equal: Vdom.memo skips their rows. *)
  List.iter
    (fun i -> Alcotest.(check bool) (Id.to_string i ^ " shared") true (find m i == find m' i))
    [ d; e; f; p ];
  List.iter
    (fun i -> Alcotest.(check bool) (Id.to_string i ^ " replaced") false (find m i == find m' i))
    [ a; b; c ]

let test_complete_rejected () =
  let m = model () in
  let m' = T.update ~now m (T.Complete b) in
  Alcotest.(check bool) "error" true (Option.is_some m'.error);
  Alcotest.(check bool) "tasks unchanged" true (m.tasks == m'.tasks);
  let m'' = T.update ~now m' (T.Complete d) in
  Alcotest.(check (option string)) "error cleared" None m''.error

let test_replace () =
  let m = model () in
  let v = { (find m d) with etag = "new" } in
  let m' = T.update ~now m (T.Replace v) in
  Alcotest.(check bool) "replaced" true (find m' d == v);
  List.iter
    (fun i -> Alcotest.(check bool) (Id.to_string i) true (find m i == find m' i))
    [ a; b; c; e; f; p ]

let count s sub =
  let n = String.length sub in
  let rec go i acc =
    if i + n > String.length s then acc
    else go (i + 1) (if String.sub s i n = sub then acc + 1 else acc)
  in
  go 0 0

let test_view () =
  let m = model () in
  let html = Vdom.to_html (T.view m) in
  Alcotest.(check int) "summary" 1 (count html "7 tasks, 1 closed");
  Alcotest.(check int) "rows" 7 (count html "<li ");
  Alcotest.(check int) "row d" 1 (count html {|data-id="dddd0004"|});
  Alcotest.(check int) "blocked: b, c, e" 3 (count html "todo · blocked");
  let html' = Vdom.to_html (T.view (T.update ~now m (T.Complete a))) in
  Alcotest.(check int) "summary after" 1 (count html' "7 tasks, 2 closed");
  Alcotest.(check int) "blocked: e" 1 (count html' "todo · blocked");
  Alcotest.(check int) "ready: b, c, d" 3 (count html' "todo · ready")

let () =
  Alcotest.run "web"
    [
      ( "task_list",
        [
          Alcotest.test_case "sample decodes" `Quick test_sample;
          Alcotest.test_case "complete" `Quick test_complete;
          Alcotest.test_case "complete rejected" `Quick test_complete_rejected;
          Alcotest.test_case "replace" `Quick test_replace;
          Alcotest.test_case "view" `Quick test_view;
        ] );
    ]
