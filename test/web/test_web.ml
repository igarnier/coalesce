(* Native tests of the web UI's pure logic (web/): routes, requests, the
   task tree, and the whole application driven through its messages, with
   the HTTP commands answered by a fake server. The same code runs in the
   browser; dom_test.js checks the DOM side under node. *)

open Coalesce_core
open Coalesce_api
open Coalesce_web

let id = Id.of_string_exn
let read file = In_channel.with_open_bin file In_channel.input_all
let sample_json = lazy (read "sample_tasks.json")

let sample =
  lazy
    (match J.decode (J.get_list V1.Task_view.of_json) (Lazy.force sample_json) with
    | Ok tasks -> tasks
    | Error e -> Alcotest.failf "sample tasks: %s" e)

let count s sub =
  let n = String.length sub in
  let rec go i acc =
    if i + n > String.length s then acc else go (i + 1) (if String.sub s i n = sub then acc + 1 else acc)
  in
  go 0 0

(* Ids of the sample: pppp0000 (internal, in progress) has children
   aaaa0001 (ready, in progress), bbbb0002 and cccc0003 (blocked on a,
   owned by claude, labelled web); dddd0004 is a ready root; eeee0005
   depends on p; ffff0006 is done. *)
let a = id "aaaa0001"
let b = id "bbbb0002"
let c = id "cccc0003"
let d = id "dddd0004"
let e = id "eeee0005"
let p = id "pppp0000"

(* ---------- Routes and requests ---------- *)

let test_routes () =
  let check h r =
    Alcotest.(check bool) ("parse " ^ h) true (Route.equal (Route.of_hash h) r);
    Alcotest.(check string) ("print " ^ h) h (Route.to_hash r)
  in
  check "#/" Route.Home;
  check "#/inbox" Route.Inbox;
  check "#/p/demo" (Route.Tree "demo");
  check "#/p/demo/ready" (Route.Ready "demo");
  check "#/p/demo/tasks/aaaa0001" (Route.Task ("demo", a));
  Alcotest.(check bool) "empty" true (Route.of_hash "" = Route.Home);
  Alcotest.(check bool) "bad id" true (Route.of_hash "#/p/demo/tasks/xyz" = Route.Unknown "#/p/demo/tasks/xyz")

let test_requests () =
  let r = Api.request Api.GET [ "projects"; "demo"; "tasks"; "x1"; "artifacts"; "notes/a b.md" ] ~query:[ ("label", "a&b") ] in
  Alcotest.(check string) "url" "/api/v1/projects/demo/tasks/x1/artifacts/notes/a%20b.md?label=a%26b" (Api.url r);
  let conflict =
    {|{"error":{"code":"conflict","message":"the task is not ready","details":{"reason":"not_ready","unsatisfied":[{"id":"aaaa0001","state":"pending"}]}}}|}
  in
  (match Api.decode J.get_string { status = 409; text = conflict } with
  | Error e ->
      Alcotest.(check string) "409" "the task is not ready (reason: not_ready; unsatisfied: aaaa0001 pending)" (Api.describe e)
  | Ok _ -> Alcotest.fail "409 decoded");
  (match Api.decode J.get_string { status = 0; text = "TypeError" } with
  | Error e -> Alcotest.(check int) "unreachable" 0 e.status
  | Ok _ -> Alcotest.fail "status 0 decoded");
  match Api.decode J.get_string { status = 502; text = "Bad gateway" } with
  | Error e -> Alcotest.(check string) "non-JSON error" "HTTP 502: Bad gateway" (Api.describe e)
  | Ok _ -> Alcotest.fail "502 decoded"

(* ---------- Tree ---------- *)

let tree () = Tree.init ~project:"demo" (Lazy.force sample)

let rows (t : Tree.t) =
  List.map
    (fun (r : Tree.row) -> Printf.sprintf "%s%s%s" (String.make (2 * r.depth) ' ') (Id.to_string r.view.task.id) (if r.dim then " (dim)" else ""))
    t.rows

let strings = Alcotest.(list string)

let test_tree_default () =
  let t = tree () in
  (* "open" hides the done ffff0006. *)
  Alcotest.check strings "rows" [ "pppp0000"; "  aaaa0001"; "  bbbb0002"; "  cccc0003"; "dddd0004"; "eeee0005" ] (rows t);
  Alcotest.(check string) "summary" "6 of 7 tasks match" (Tree.summary t);
  Alcotest.check strings "owners" [ "agent-1"; "claude"; "ilias" ] t.owners;
  Alcotest.check strings "labels" [ "ui"; "web" ] t.labels;
  let all = Tree.update t (Tree.Set_filter (Status, "")) in
  Alcotest.(check int) "any status" 7 (List.length all.rows)

let test_tree_filters () =
  let t = tree () in
  let f field v = Tree.update t (Tree.Set_filter (field, v)) in
  Alcotest.check strings "owner claude" [ "pppp0000 (dim)"; "  bbbb0002"; "  cccc0003" ] (rows (f Owner "claude"));
  Alcotest.check strings "label ui" [ "pppp0000 (dim)"; "  cccc0003" ] (rows (f Label "ui"));
  Alcotest.check strings "ready" [ "pppp0000 (dim)"; "  aaaa0001"; "dddd0004" ] (rows (f Readiness "ready"));
  Alcotest.check strings "blocked" [ "pppp0000 (dim)"; "  bbbb0002"; "  cccc0003"; "eeee0005" ] (rows (f Readiness "blocked"));
  Alcotest.check strings "in progress" [ "pppp0000"; "  aaaa0001" ] (rows (f Status "in_progress"));
  Alcotest.check strings "text" [ "dddd0004" ] (rows (f Text "USER"));
  Alcotest.check strings "id prefix" [ "eeee0005" ] (rows (f Text "eeee"));
  Alcotest.check strings "nothing" [] (rows (f Owner "nobody"));
  let t' = Tree.update (f Owner "claude") Tree.Clear_filters in
  Alcotest.(check int) "reset" 6 (List.length t'.rows)

let test_tree_toggle () =
  let t = Tree.update (tree ()) (Tree.Toggle p) in
  Alcotest.check strings "collapsed" [ "pppp0000"; "dddd0004"; "eeee0005" ] (rows t);
  Alcotest.(check string) "collapsing hides no match" "6 of 7 tasks match" (Tree.summary t);
  (match t.rows with r :: _ -> Alcotest.(check bool) "toggle" true (r.toggle = Tree.Collapsed) | [] -> ());
  Alcotest.(check int) "expanded again" 6 (List.length (Tree.update t (Tree.Toggle p)).rows);
  let t = Tree.update t Tree.Expand_all in
  Alcotest.(check int) "expand all" 6 (List.length t.rows);
  Alcotest.check strings "collapse all" [ "pppp0000"; "dddd0004"; "eeee0005" ] (rows (Tree.update t Tree.Collapse_all))

let test_tree_reuse () =
  let t = tree () in
  (* The same tasks again (a refetch): every row is reused, physically. *)
  let fresh = match J.decode (J.get_list V1.Task_view.of_json) (Lazy.force sample_json) with Ok l -> l | Error e -> failwith e in
  let t' = Tree.set_tasks t fresh in
  List.iter2 (fun (r : Tree.row) r' -> Alcotest.(check bool) "row reused" true (r == r')) t.rows t'.rows;
  (* One task changed: only its row is new. *)
  let fresh = List.map (fun (v : V1.Task_view.t) -> if Id.equal v.task.id d then { v with task = { v.task with title = "New" } } else v) fresh in
  let t'' = Tree.set_tasks t' fresh in
  List.iter2
    (fun (r : Tree.row) (r' : Tree.row) ->
      Alcotest.(check bool) (Id.to_string r.view.task.id) (not (Id.equal r.view.task.id d)) (r == r'))
    t'.rows t''.rows;
  let html = Vdom.to_html (Tree.view t'') in
  Alcotest.(check int) "new title" 1 (count html ">New<");
  Alcotest.(check int) "links to the task page" 2 (count html {|href="#/p/demo/tasks/dddd0004"|})

(* ---------- The application, against a fake server ---------- *)

let rec flatten : App.msg Vdom.Cmd.t -> App.msg Vdom.Cmd.t list = function
  | Vdom.Cmd.Batch l -> List.concat_map flatten l
  | c -> [ c ]

type harness = {
  mutable model : App.model;
  mutable pending : (Api.request * (Api.response -> App.msg)) list;
  mutable log : string list;  (** requests and effects, most recent first *)
  mutable token : string option;
  server : Api.request -> Api.response;
}

let json status text : Api.response = { status; text }

let rec perform h cmd =
  List.iter
    (function
      | Api.Http (r, k) ->
          h.log <- (Api.meth_to_string r.meth ^ " " ^ Api.url r) :: h.log;
          h.pending <- h.pending @ [ (r, k) ]
      | Effects.Save_token t ->
          h.token <- t;
          h.log <- "save token" :: h.log
      | Effects.Remember_project p -> h.log <- ("remember " ^ p) :: h.log
      | Effects.Set_route r ->
          (* The browser changes the fragment, then reports it. *)
          h.log <- ("route " ^ Route.to_hash r) :: h.log;
          send h (App.Route_changed r)
      | _ -> Alcotest.fail "unknown command")
    (flatten cmd)

and send h msg =
  let m, cmd = App.update h.model msg in
  h.model <- m;
  perform h cmd

(* Answer the pending requests, and those they cause, in order. *)
let rec settle h =
  match h.pending with
  | [] -> ()
  | (r, k) :: rest ->
      h.pending <- rest;
      let resp = if h.token = None then json 401 {|{"error":{"code":"unauthenticated","message":"no token"}}|} else h.server r in
      send h (k resp);
      settle h

let start ?(token = Some "tok") ?(hash = "") server =
  let m, cmd = App.init { has_token = token <> None; last_project = None; hash } in
  let h = { model = m; pending = []; log = []; token; server } in
  perform h cmd;
  h

let whoami = {|{"handle":"ilias","kind":"human","display_name":"Ilias","disabled":false,"server_admin":true}|}
let projects = {|[{"id":"demo","name":"Demo","role":"admin"},{"id":"other","name":"Other","role":"viewer"}]|}

let server (r : Api.request) : Api.response =
  match (r.meth, r.path) with
  | Api.GET, [ "whoami" ] -> json 200 whoami
  | Api.GET, [ "projects" ] -> json 200 projects
  | Api.GET, [ "projects"; "demo"; "tasks" ] -> json 200 (Lazy.force sample_json)
  | Api.GET, [ "projects"; "other"; "tasks" ] -> json 200 "[]"
  | _ -> json 404 {|{"error":{"code":"not_found","message":"no such thing"}}|}

let html h = Vdom.to_html (App.view h.model)
let log h = List.rev h.log

let test_app_sign_in () =
  let h = start ~token:None server in
  Alcotest.(check int) "token screen" 1 (count (html h) "token-input");
  send h (App.Token_input " secret ");
  send h App.Token_submit;
  Alcotest.(check (option string)) "token saved, trimmed" (Some "secret") h.token;
  settle h;
  Alcotest.check strings "requests"
    [ "save token"; "GET /api/v1/whoami"; "GET /api/v1/projects"; "route #/p/demo"; "GET /api/v1/projects/demo/tasks"; "remember demo" ]
    (log h);
  let page = html h in
  Alcotest.(check int) "signed in" 1 (count page {|class="me">ilias|});
  Alcotest.(check int) "rows" 6 (count page {|<li class="row|});
  Alcotest.(check int) "project selector" 1 (count page {|<option value="other"|})

let test_app_unauthenticated () =
  let h = start ~hash:"#/p/demo" (fun _ -> json 401 {|{"error":{"code":"unauthenticated","message":"unknown token"}}|}) in
  settle h;
  Alcotest.(check (option string)) "token forgotten" None h.token;
  (match h.model.auth with
  | App.No_token { error = Some _; _ } -> ()
  | _ -> Alcotest.fail "expected the token screen with an error");
  Alcotest.(check int) "error shown" 1 (count (html h) {|class="error"|})

let test_app_navigation () =
  let h = start ~hash:"#/p/demo" server in
  settle h;
  Alcotest.check strings "deep link" [ "GET /api/v1/whoami"; "GET /api/v1/projects"; "GET /api/v1/projects/demo/tasks"; "remember demo" ] (log h);
  send h (App.Tree_msg (Tree.Set_filter (Owner, "claude")));
  Alcotest.(check int) "filtered" 3 (count (html h) {|<li class="row|});
  (* Another project, then back: the tree keeps its filters and is refreshed. *)
  h.log <- [];
  send h (App.Select_project "other");
  settle h;
  Alcotest.(check int) "other: empty" 0 (count (html h) {|<li class="row|});
  send h (App.Route_changed (Route.Tree "demo"));
  settle h;
  Alcotest.check strings "requests"
    [ "route #/p/other"; "GET /api/v1/projects/other/tasks"; "remember other"; "GET /api/v1/projects/demo/tasks"; "remember demo" ]
    (log h);
  Alcotest.(check int) "demo again" 6 (count (html h) {|<li class="row|});
  (* A server error is shown in place of the tree. *)
  let h = start ~hash:"#/p/nope" server in
  settle h;
  Alcotest.(check int) "error" 1 (count (html h) "no such thing")

let () =
  Alcotest.run "web"
    [
      ("basics", [ Alcotest.test_case "routes" `Quick test_routes; Alcotest.test_case "requests" `Quick test_requests ]);
      ( "tree",
        [
          Alcotest.test_case "default" `Quick test_tree_default;
          Alcotest.test_case "filters" `Quick test_tree_filters;
          Alcotest.test_case "toggle" `Quick test_tree_toggle;
          Alcotest.test_case "reuse" `Quick test_tree_reuse;
        ] );
      ( "app",
        [
          Alcotest.test_case "sign in" `Quick test_app_sign_in;
          Alcotest.test_case "unauthenticated" `Quick test_app_unauthenticated;
          Alcotest.test_case "navigation" `Quick test_app_navigation;
        ] );
    ]
