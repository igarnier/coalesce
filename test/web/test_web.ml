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
  check "#/agents" Route.Agents;
  check "#/agents/principals" Route.Principals;
  check "#/agents/profiles" Route.Profiles;
  Alcotest.(check bool) "the old principals link" true (Route.equal (Route.of_hash "#/principals") Route.Principals);
  check "#/p/demo" (Route.Tree "demo");
  check "#/p/demo/ready" (Route.Ready "demo");
  check "#/p/demo/settings" (Route.Settings "demo");
  check "#/p/demo/tasks/aaaa0001" (Route.Task ("demo", a));
  check "#/p/demo/new" (Route.New_task ("demo", None));
  check "#/p/demo/tasks/aaaa0001/new" (Route.New_task ("demo", Some a));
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
  Alcotest.(check int) "any status" 7 (List.length all.rows);
  (* In review (frpf4jfv): a status of its own in the filter. *)
  let reviewed =
    List.map
      (fun (v : V1.Task_view.t) -> if Id.to_string v.task.id = "aaaa0001" then { v with effective_status = Eff.In_review } else v)
      (Lazy.force sample)
  in
  let t = Tree.update (Tree.init ~project:"demo" reviewed) (Tree.Set_filter (Status, "in_review")) in
  Alcotest.(check bool) "in review: its task shown" true
    (List.exists (fun (r : Tree.row) -> Id.to_string r.view.task.id = "aaaa0001" && not r.dim) t.rows);
  Alcotest.(check bool) "in review: no other match" true
    (List.for_all (fun (r : Tree.row) -> Id.to_string r.view.task.id = "aaaa0001" || r.dim) t.rows)

(* Presence (§9.2): a task in progress by an agent whose host is not
   running says so; the others do not. *)
let test_tree_offline () =
  let t = tree () in
  let offline_rows t = List.filter (fun (r : Tree.row) -> r.offline) t.Tree.rows in
  Alcotest.(check int) "nobody offline" 0 (List.length (offline_rows t));
  let t = Tree.set_offline t (Handle.Set.singleton (Handle.of_string_exn "agent-1")) in
  Alcotest.(check (list string)) "agent-1's task in progress" [ "aaaa0001" ]
    (List.map (fun (r : Tree.row) -> Id.to_string r.view.task.id) (offline_rows t));
  Alcotest.(check int) "shown" 1 (count (Vdom.to_html (Tree.view t)) "agent-1 · offline")

(* A title is a one-line value (n230e9a9): every invisible or control
   character escaped, a bidi override included, wherever it is shown. And
   no web module renders text but through Dom (which escapes). *)
let test_untrusted_titles () =
  let contains s sub = count s sub > 0 in
  let views = Lazy.force sample in
  let evil = "Evil\226\128\174txt.exe\243\160\129\129" in
  let views = match views with (v : V1.Task_view.t) :: rest -> { v with task = { v.task with title = evil } } :: rest | [] -> [] in
  let html = Vdom.to_html (Tree.view (Tree.init ~project:"demo" views)) in
  Alcotest.(check bool) "escaped" true (contains html "Evil⟨U+202E⟩txt.exe⟨U+E0041⟩");
  Alcotest.(check bool) "never raw" false (contains html "\226\128\174");
  let sources = List.filter (fun f -> Filename.check_suffix f ".ml") (Array.to_list (Sys.readdir "../../web")) in
  let raw =
    List.filter
      (fun f -> (not (List.mem f [ "dom.ml"; "main.ml"; "transport.ml" ])) && contains (In_channel.with_open_bin (Filename.concat "../../web" f) In_channel.input_all) "Vdom.")
      sources
  in
  Alcotest.(check (list string)) "web modules render through Dom" [] raw

(* A task of thousands of entries (n230e9a9, j8kjmqq1): its latest 300
   fetched at first (the server pages), with a button that fetches the
   earlier ones; once shown, kept across a live update. *)
let test_long_timeline () =
  let v = List.hd (Lazy.force sample) in
  let entries ?(from = 0) n =
    List.init (n - from) (fun k ->
        let k = k + from in
        V1.Timeline.Entry
          (Entry.stored ~author:(Handle.of_string_exn "ilias") ~at:(Timestamp.of_string_exn "2026-11-24T10:00:00Z") ~kind:Message
             ~choices:[] ~resolves:false (Printf.sprintf "Entry %d." k)))
  in
  (* What the server sends: the latest [page] of [n] items, or all. *)
  let ctx ?page n =
    let from = match page with Some p -> max 0 (n - p) | None -> 0 in
    { V1.Context.task = v; ancestors = []; prerequisites = []; dependents = []; children = []; ancestors_total = 0; ancestors_described = 0; prerequisites_total = 0; dependents_total = 0; children_total = 0; timeline = entries ~from n; timeline_total = n; timeline_earlier = (if from > 0 then Some "e:cursor" else None); timeline_pinned = []; artifacts = []; artifacts_total = 0 }
  in
  let html m = Vdom.to_html (Task_page.view ~me:(Handle.of_string_exn "ilias") m) in
  let shown m = count (html m) {|class="entry kind-message"|} in
  let m, _ = Task_page.init ~project:"demo" v.task.id in
  let m, _ = Task_page.update m (Task_page.Loaded (Ok (ctx ~page:300 1000))) in
  Alcotest.(check int) "the latest 300" 300 (shown m);
  Alcotest.(check bool) "the latest, not the first" true (count (html m) "Entry 999." = 1 && count (html m) "Entry 0." = 0);
  Alcotest.(check bool) "a button for the rest" true (count (html m) "Show the 700 earlier" = 1);
  (* A live update before: still the latest 300, the count moved. *)
  let m, _ = Task_page.update m (Task_page.Loaded (Ok (ctx ~page:300 1001))) in
  Alcotest.(check bool) "updated" true (shown m = 300 && count (html m) "Show the 701 earlier" = 1);
  let m, cmds = Task_page.update m Task_page.Show_earlier in
  Alcotest.(check int) "asked: fetched, not revealed" 1 (List.length cmds);
  let m, _ = Task_page.update m (Task_page.Loaded (Ok (ctx 1001))) in
  Alcotest.(check int) "all, once fetched" 1001 (shown m);
  let m, _ = Task_page.update m (Task_page.Loaded (Ok (ctx 1002))) in
  Alcotest.(check int) "kept across a live update" 1002 (shown m);
  let m, _ = Task_page.init ~project:"demo" v.task.id in
  let m, _ = Task_page.update m (Task_page.Loaded (Ok (ctx 20))) in
  Alcotest.(check bool) "a short timeline: no button" true (shown m = 20 && count (html m) "earlier" = 0)

(* Prerequisite and move resolution (frpf4jfv): from the ids last fetched,
   refetched at each refresh; a full id passes straight to the server, so
   a task made since the last fetch is found; an unknown prefix says the
   full id works. *)
let test_task_page_resolution () =
  let v = List.hd (Lazy.force sample) in
  let ctx = { V1.Context.task = v; ancestors = []; prerequisites = []; dependents = []; children = []; ancestors_total = 0; ancestors_described = 0; prerequisites_total = 0; dependents_total = 0; children_total = 0; timeline = []; timeline_total = 0; timeline_earlier = None; timeline_pinned = []; artifacts = []; artifacts_total = 0 } in
  let paths cmds = List.filter_map (function Api.Http (r, _) -> Some (String.concat "/" r.Api.path) | _ -> None) cmds in
  let m, _ = Task_page.init ~project:"demo" v.task.id in
  let m, _ = Task_page.update m (Task_page.Loaded (Ok ctx)) in
  let m, _ = Task_page.update m (Task_page.Got_ids (Ok (Lazy.force sample))) in
  (* A task made since the ids were fetched, by its full id: sent. *)
  let m, _ = Task_page.update m (Task_page.Prereq_input "zzzz9999") in
  let m', cmds = Task_page.update m Task_page.Add_prereq in
  Alcotest.(check bool) "a full id, unknown here: sent to the server" true
    (List.exists (fun p -> p = "projects/demo/tasks/" ^ Id.to_string v.task.id ^ "/deps/zzzz9999") (paths cmds));
  Alcotest.(check (option string)) "no error" None m'.error;
  (* An unknown prefix: the message says the full id works. *)
  let m, _ = Task_page.update m (Task_page.Prereq_input "zzz") in
  let m, cmds = Task_page.update m Task_page.Add_prereq in
  Alcotest.(check int) "an unknown prefix: nothing sent" 0 (List.length cmds);
  Alcotest.(check bool) "its message: the full id works" true
    (match m.error with Some e -> count e "its full id works" = 1 | None -> false);
  (* A refresh (a revision of the project) refetches the ids. *)
  let _, cmds = Task_page.update m Task_page.Refresh in
  Alcotest.(check bool) "a refresh refetches the ids" true (List.mem "projects/demo/tasks" (paths cmds))

(* A refresh that fails once the page is loaded (frpf4jfv): said above
   what was shown, which stays; cleared by the next success. *)
let test_task_page_stale () =
  let v = List.hd (Lazy.force sample) in
  let ctx = { V1.Context.task = v; ancestors = []; prerequisites = []; dependents = []; children = []; ancestors_total = 0; ancestors_described = 0; prerequisites_total = 0; dependents_total = 0; children_total = 0; timeline = []; timeline_total = 0; timeline_earlier = None; timeline_pinned = []; artifacts = []; artifacts_total = 0 } in
  let html m = Vdom.to_html (Task_page.view ~me:(Handle.of_string_exn "ilias") m) in
  let m, _ = Task_page.init ~project:"demo" v.task.id in
  let m, _ = Task_page.update m (Task_page.Loaded (Ok ctx)) in
  Alcotest.(check int) "loaded: no warning" 0 (count (html m) "Could not refresh");
  let m, _ = Task_page.update m (Task_page.Loaded (Error (V1.Api_error.make 404 "not_found" "no such task"))) in
  Alcotest.(check int) "a failed refresh: said" 1 (count (html m) "Could not refresh this page: no such task");
  Alcotest.(check bool) "what was shown: still there" true (count (html m) v.task.title > 0);
  let m, _ = Task_page.update m (Task_page.Loaded (Ok ctx)) in
  Alcotest.(check int) "the next success: cleared" 0 (count (html m) "Could not refresh")

(* A custom field whose value has a line break (frpf4jfv): not in the
   KEY=VALUE editor, shown read-only beside it, and in no patch at all (not
   even "the same value"), so that a change by someone else stands. *)
let test_task_page_multi_line_field () =
  let v = List.hd (Lazy.force sample) in
  let fields = Task.String_map.(empty |> add "a" "1" |> add "notes" "line one\nline two") in
  let v = { v with task = { v.task with fields } } in
  let ctx = { V1.Context.task = v; ancestors = []; prerequisites = []; dependents = []; children = []; ancestors_total = 0; ancestors_described = 0; prerequisites_total = 0; dependents_total = 0; children_total = 0; timeline = []; timeline_total = 0; timeline_earlier = None; timeline_pinned = []; artifacts = []; artifacts_total = 0 } in
  let html m = Vdom.to_html (Task_page.view ~me:(Handle.of_string_exn "ilias") m) in
  let m, _ = Task_page.init ~project:"demo" v.task.id in
  let m, _ = Task_page.update m (Task_page.Loaded (Ok ctx)) in
  let m, _ = Task_page.update m Task_page.Edit in
  Alcotest.(check (option string)) "the editor: the one-line field only" (Some "a=1") (Option.map (fun (f : Task_page.form) -> f.fields) m.form);
  Alcotest.(check int) "shown read-only" 1 (count (html m) "untouched-fields");
  let m, _ = Task_page.update m (Task_page.Set_form (Fields, "a=2")) in
  let _, cmds = Task_page.update m Task_page.Save in
  let bodies = List.filter_map (function Api.Http (r, _) -> (match r.Api.body with Api.Json j -> Some (J.to_string j) | _ -> None) | _ -> None) cmds in
  Alcotest.(check int) "a patch" 1 (List.length bodies);
  Alcotest.(check bool) "it sets a" true (count (List.hd bodies) {|"a":"2"|} = 1);
  Alcotest.(check int) "it names notes nowhere" 0 (count (List.hd bodies) "notes")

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
  mutable session : bool;  (** the browser holds a session cookie (a CSRF token was set) *)
  mutable live : ((V1.Live.t -> App.msg) * (Api.response -> App.msg)) option;  (** the open stream *)
  mutable timers : (int * App.msg) list;
  server : Api.request -> Api.response;
}

let json status text : Api.response = { status; text }

let rec perform h cmd =
  List.iter
    (function
      | Api.Http (r, k) ->
          let body = match r.body with Api.Json j -> " " ^ J.to_string j | Api.Blob _ -> " <blob>" | Api.No_body -> "" in
          let if_match = match r.if_match with Some e -> " if-match:" ^ e | None -> "" in
          h.log <- (Api.meth_to_string r.meth ^ " " ^ Api.url r ^ if_match ^ body) :: h.log;
          h.pending <- h.pending @ [ (r, k) ]
      | Api.Download (r, name, k) ->
          h.log <- ("download " ^ Api.url r ^ " as " ^ name) :: h.log;
          h.pending <- h.pending @ [ (r, k) ]
      | Effects.Save_token t ->
          h.token <- t;
          h.log <- "save token" :: h.log
      | Effects.Remember_project p -> h.log <- ("remember " ^ p) :: h.log
      | Effects.Set_route r ->
          (* The browser changes the fragment, then reports it. *)
          h.log <- ("route " ^ Route.to_hash r) :: h.log;
          send h (App.Route_changed r)
      | Effects.Live_open { on_event; on_closed } ->
          h.log <- "live open" :: h.log;
          h.live <- Some (on_event, on_closed)
      | Effects.Live_close ->
          h.log <- "live close" :: h.log;
          h.live <- None
      | Effects.Copy text -> h.log <- ("copy " ^ text) :: h.log
      | Effects.Set_caret { selector; caret } -> h.log <- Printf.sprintf "caret %s %d" selector caret :: h.log
      | Effects.Set_page_token c ->
          h.session <- c <> None;
          h.log <- (match c with Some c -> "page token " ^ c | None -> "page token cleared") :: h.log
      | Effects.After (ms, msg) ->
          h.log <- Printf.sprintf "after %d" ms :: h.log;
          h.timers <- h.timers @ [ (ms, msg) ]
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
      (* No token and no session: only the session endpoints are reached. *)
      let resp =
        if h.token = None && (not h.session) && r.path <> [ "session" ] then
          json 401 {|{"error":{"code":"unauthenticated","message":"no token"}}|}
        else h.server r
      in
      send h (k resp);
      settle h

let start ?(token = Some "tok") ?(hash = "") ?(token_kept = true) server =
  let m, cmd = App.init { has_token = token <> None; token_kept; last_project = None; hash; origin = "http://coalesce.test" } in
  let h = { model = m; pending = []; log = []; token; session = false; live = None; timers = []; server } in
  perform h cmd;
  h

let whoami = {|{"handle":"ilias","kind":"human","display_name":"Ilias","disabled":false,"server_admin":true}|}
let projects = {|[{"id":"demo","name":"Demo","role":"admin"},{"id":"other","name":"Other","role":"viewer"}]|}

(* What GET .../tasks?waiting_on= answers: nothing, unless a test sets it. *)
let waiting_json = ref "[]"

let server (r : Api.request) : Api.response =
  match (r.meth, r.path) with
  | Api.GET, [ "whoami" ] -> json 200 whoami
  | Api.GET, [ "projects" ] -> json 200 projects
  | Api.GET, [ "projects"; _; "tasks" ] when List.mem_assoc "waiting_on" r.query -> json 200 !waiting_json
  | Api.GET, [ "projects"; "demo"; "tasks" ] -> json 200 (Lazy.force sample_json)
  | Api.GET, [ "projects"; "other"; "tasks" ] -> json 200 "[]"
  | Api.GET, [ "projects"; "demo"; "members" ] ->
      json 200
        {|[{"handle":"ilias","role":"admin"},{"handle":"agent-1","role":"member"},{"handle":"claude","role":"member"},{"handle":"guest","role":"viewer"}]|}
  | _ -> json 404 {|{"error":{"code":"not_found","message":"no such thing"}}|}

let html h = Vdom.to_html (App.view h.model)
(* The requests and effects so far. The fetches of the questions waiting
   on the caller (made at sign-in and after revisions) are left out, except
   with [~waiting:true]. *)
let log ?(waiting = false) h =
  List.rev h.log
  |> List.filter (fun l -> waiting || not (String.ends_with ~suffix:"?waiting_on=ilias" l))
  (* Presence is fetched at sign-in and every 30 s (§9.2): not shown here. *)
  |> List.filter (fun l -> l <> "GET /api/v1/presence" && l <> "after 30000")

(* Signing in with a pasted token: no session at load, the token form
   behind its link, then the project list (#/). *)
let test_app_sign_in () =
  let h = start ~token:None server in
  settle h;
  Alcotest.(check int) "login form" 1 (count (html h) "login-handle");
  Alcotest.(check int) "token form behind a link" 0 (count (html h) "token-input");
  send h (App.Use_token true);
  Alcotest.(check int) "token form" 1 (count (html h) "token-input");
  h.log <- [];
  send h (App.Token_input " secret ");
  send h App.Token_submit;
  Alcotest.(check (option string)) "token saved, trimmed" (Some "secret") h.token;
  settle h;
  Alcotest.check strings "requests"
    [
      "save token";
      "GET /api/v1/whoami";
      "GET /api/v1/projects";
      "live open";
      "GET /api/v1/projects/demo/tasks";
      "GET /api/v1/projects/other/tasks";
      (* The questions waiting on ilias, for the header's count. *)
      "GET /api/v1/projects/demo/tasks?waiting_on=ilias";
      "GET /api/v1/projects/other/tasks?waiting_on=ilias";
    ]
    (log ~waiting:true h);
  let page = html h in
  Alcotest.(check int) "signed in" 1 (count page {|href="#/me" class="nav">ilias</a>|});
  Alcotest.(check int) "the project list" 2 (count page "project-entry");
  Alcotest.(check int) "open tasks counted" 1 (count page "· 6 open");
  Alcotest.(check int) "project selector" 1 (count page {|<option value="other"|});
  (* A project, from the list. *)
  send h (App.Route_changed (Route.Tree "demo"));
  settle h;
  Alcotest.(check int) "rows" 6 (count (html h) {|<li class="row|})

(* Signing in with a password: a web session (SPEC §9.2), its CSRF token
   kept for writes; a wrong password and the rate limit say so; signing
   out ends the session on the server. A live session at load signs in
   without the form. *)
let test_app_login () =
  let session = {|{"principal":|} ^ whoami ^ {|,"page_token":"page-1","expires_at":"2026-11-28T00:00:00Z"}|} in
  let attempts = ref 0 in
  let srv (r : Api.request) =
    match (r.meth, r.path, r.body) with
    | Api.GET, [ "session" ], _ -> json 401 {|{"error":{"code":"unauthenticated","message":"no session cookie"}}|}
    | Api.POST, [ "session" ], Api.Json (`Assoc l) ->
        incr attempts;
        if !attempts > 2 then json 429 {|{"error":{"code":"rate_limited","message":"too many failed attempts; retry later","details":{"retry_after":600}}}|}
        else if List.assoc_opt "password" l = Some (`String "right") then json 201 session
        else json 401 {|{"error":{"code":"unauthenticated","message":"wrong handle or password"}}|}
    | Api.DELETE, [ "session" ], _ -> json 200 "{}"
    | _ -> server r
  in
  let h = start ~token:None srv in
  settle h;
  let error () = match h.model.auth with App.No_token { error; _ } -> error | _ -> None in
  send h App.Login_submit;
  Alcotest.(check (option string)) "both required" (Some "Your handle and password, please.") (error ());
  send h (App.Login_handle " ilias ");
  send h (App.Login_password "wrong");
  send h App.Login_submit;
  settle h;
  Alcotest.(check (option string)) "wrong password" (Some "Wrong handle or password.") (error ());
  h.log <- [];
  send h (App.Login_password "right");
  send h App.Login_submit;
  settle h;
  Alcotest.(check bool) "signed in" true (match h.model.auth with App.Signed_in _ -> true | _ -> false);
  (* Any token stored is dropped: the session is who the page acts as. *)
  Alcotest.check strings "login, then as with a token"
    [ {|POST /api/v1/session {"handle":"ilias","password":"right"}|}; "save token"; "page token page-1"; "GET /api/v1/projects"; "live open" ]
    (List.filteri (fun i _ -> i < 5) (log h));
  Alcotest.(check (option string)) "no token stored" None h.token;
  h.log <- [];
  send h App.Sign_out;
  Alcotest.check strings "signed out on the server" [ "DELETE /api/v1/session"; "save token"; "page token cleared"; "live close" ] (log h);
  (* The rate limit. *)
  send h (App.Login_handle "ilias");
  send h (App.Login_password "again");
  send h App.Login_submit;
  settle h;
  Alcotest.(check (option string)) "rate limited" (Some "Too many failed attempts: try again in 10 minutes.") (error ());
  (* A live session at load: no form. *)
  let h = start ~token:None (fun (r : Api.request) -> match (r.meth, r.path) with Api.GET, [ "session" ] -> json 200 session | _ -> server r) in
  settle h;
  Alcotest.(check bool) "signed in at load" true (match h.model.auth with App.Signed_in _ -> true | _ -> false);
  (* The caller's page: the password, the current one required. *)
  send h (App.Route_changed Route.Me);
  Alcotest.(check int) "password form" 1 (count (html h) "current-password");
  send h (App.Me_msg (Me.Set (New, "new-password")));
  send h (App.Me_msg (Me.Set (Again, "new-password")));
  send h (App.Me_msg Me.Submit);
  Alcotest.(check (option string)) "current required" (Some "Your current password is required.")
    (match h.model.me_page with Some mp -> mp.error | None -> None)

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
  (* Remembered once the projects say it is one of the caller's
     (frpf4jfv), so after they came. *)
  Alcotest.check strings "deep link" [ "GET /api/v1/whoami"; "GET /api/v1/projects"; "GET /api/v1/projects/demo/tasks"; "live open"; "remember demo" ] (log h);
  (* A project not the caller's (mistyped, or another's): never remembered. *)
  let h2 = start ~hash:"#/p/nosuch" server in
  settle h2;
  Alcotest.(check bool) "an unknown project: not remembered" false (List.exists (fun l -> String.starts_with ~prefix:"remember" l) (log h2));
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


(* ---------- Task page ---------- *)

let sample_obj i =
  match Yojson.Safe.from_string (Lazy.force sample_json) with
  | `List l -> List.find (fun j -> J.member "id" j = Some (`String i)) l
  | _ -> assert false

let context_a =
  lazy
    (Yojson.Safe.to_string
       (`Assoc
          [
            ("task", sample_obj "aaaa0001");
            ("ancestors", `List [ sample_obj "pppp0000" ]);
            ("prerequisites", `List [ sample_obj "ffff0006" ]);
            ("dependents", `List [ sample_obj "bbbb0002"; sample_obj "cccc0003" ]);
            ("children", `List []);
            ( "timeline",
              `List
                [
                  Yojson.Safe.from_string
                    {|{"type":"revision","revision":"c0ffee","at":"2026-11-11T09:00:00Z","actor":"ilias","op":"create","summary":"create: aaaa0001 Spike: ocaml-vdom"}|};
                  Yojson.Safe.from_string
                    {|{"type":"entry","entry":{"author":"agent-1","at":"2026-11-11T10:00:00Z","kind":"note","body":"Spike works."}}|};
                  Yojson.Safe.from_string
                    {|{"type":"revision","revision":"c0ffe2","at":"2026-11-11T11:00:00Z","actor":"ilias","op":"reopen","summary":"reopen: aaaa0001 Spike: ocaml-vdom","reason":"Not yet: <script>alert(1)</script> the <b>build</b>."}|};
                ] );
            ("artifacts", `List [ `Assoc [ ("path", `String "notes/result.md") ] ]);
          ]))

(* A server for the task page: [writes] answers non-GET requests. *)
let task_server ?(writes = fun (_ : Api.request) -> json 200 {|{"revision":"r2","task":null}|}) (r : Api.request) =
  match (r.meth, r.path) with
  | Api.GET, [ "projects"; "demo"; "tasks"; "aaaa0001"; "context" ] -> json 200 (Lazy.force context_a)
  | Api.GET, [ "projects"; "demo"; "tasks"; "aaaa0001" ] -> json 200 (Yojson.Safe.to_string (sample_obj "aaaa0001"))
  | Api.GET, _ -> server r
  | _ -> writes r

let open_a ?writes () =
  let h = start ~hash:"#/p/demo/tasks/aaaa0001" (task_server ?writes) in
  settle h;
  h.log <- [];
  h

let page h = match h.model.task_page with Some tp -> tp | None -> Alcotest.fail "no task page"
let task_msg h m = send h (App.Task_msg m)

let test_task_view () =
  let h = open_a () in
  let html = html h in
  Alcotest.(check int) "title" 1 (count html {|<span class="task-title">Spike: ocaml-vdom</span>|});
  Alcotest.(check int) "breadcrumb to the parent" 1 (count html {|<a href="#/p/demo/tasks/pppp0000">M5: web UI</a>|});
  Alcotest.(check int) "prerequisite, satisfied" 1 (count html {|prereq-satisfied|});
  Alcotest.(check int) "dependents" 2 (count html {|<li class="task-line st-|} - 1);
  Alcotest.(check int) "timeline entry" 1 (count html "Spike works.");
  Alcotest.(check int) "timeline revision" 1 (count html {|create: <a href="#/p/demo/tasks/aaaa0001" class="id-ref">aaaa0001</a>|});
  (* A revision's reason (ba0yx3ht): shown under it, through the entries'
     text block, whose markup stays in text nodes (Markdown's own test;
     to_html here does not escape text nodes, the browser's are inert). *)
  Alcotest.(check int) "a revision's reason" 1 (count html {|<div class="text md body reason" dir="auto"><p>Not yet: <script>alert(1)</script> the <b>build</b>.</p></div>|});
  Alcotest.(check int) "artifact" 1 (count html "notes/result.md");
  (* ilias does not own a, which agent-1 has in progress. *)
  Alcotest.(check int) "steal" 1 (count html ">Steal<");
  Alcotest.(check int) "no start" 0 (count html ">Start<");
  (* Coming back to the same task refreshes it. *)
  send h (App.Route_changed (Route.Task ("demo", a)));
  (* The ids too, so that a task made since resolves (frpf4jfv). *)
  Alcotest.check strings "refresh"
    [ "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300"; "GET /api/v1/projects/demo/tasks" ]
    (log h)

(* A late answer reaches only the page that asked for it (84jyqfmf §5):
   a's context, asked first and answered last, does not replace b's page,
   whose actions would then act on b while showing a. *)
let test_late_answer () =
  let context_b =
    Yojson.Safe.to_string
      (`Assoc
         [
           ("task", sample_obj "bbbb0002");
           ("ancestors", `List []);
           ("prerequisites", `List []);
           ("dependents", `List []);
           ("children", `List []);
           ("timeline", `List []);
           ("artifacts", `List []);
         ])
  in
  let srv (r : Api.request) =
    match (r.meth, r.path) with
    | Api.GET, [ "projects"; "demo"; "tasks"; "bbbb0002"; "context" ] -> json 200 context_b
    | _ -> task_server r
  in
  let h = start ~hash:"#/p/demo/tasks/aaaa0001" srv in
  settle h;
  send h (App.Route_changed (Route.Task ("demo", a)));
  send h (App.Route_changed (Route.Task ("demo", Id.of_string_exn "bbbb0002")));
  (* a's request answered after b's. *)
  (match h.pending with first :: rest -> h.pending <- rest @ [ first ] | [] -> ());
  settle h;
  let html = html h in
  let title_of i = (List.find (fun (v : V1.Task_view.t) -> Id.to_string v.task.id = i) (Lazy.force sample)).task.title in
  Alcotest.(check bool) "b's page" true (count html ({|<span class="task-title">|} ^ title_of "bbbb0002") = 1);
  Alcotest.(check int) "not a's" 0 (count html ({|<span class="task-title">|} ^ title_of "aaaa0001"))

(* The reverse: a write on a, away before its answer, back to a (the same
   page, refreshed): the answer reaches it, which is no longer busy. *)
let test_answer_after_return () =
  let h = open_a () in
  task_msg h Task_page.Edit;
  task_msg h (Task_page.Set_form (Title, "Away"));
  task_msg h Task_page.Save;
  Alcotest.(check bool) "busy" true (page h).busy;
  let write = List.hd h.pending in
  h.pending <- List.tl h.pending;
  send h (App.Route_changed (Route.Tree "demo"));
  settle h;
  send h (App.Route_changed (Route.Task ("demo", a)));
  settle h;
  let r, k = write in
  send h (k (task_server r));
  settle h;
  Alcotest.(check bool) "no longer busy" false (page h).busy

(* Nor after a sign-out: the page asked for while signed in stays gone. *)
let test_late_answer_signed_out () =
  let h = open_a () in
  send h (App.Route_changed (Route.Task ("demo", a)));
  send h App.Sign_out;
  (* The context request, answered (by the server, as it was asked with
     the token) once signed out. *)
  (match List.find_opt (fun ((r : Api.request), _) -> List.mem "context" r.path) h.pending with
  | Some (r, k) ->
      h.pending <- [];
      send h (k (task_server r))
  | None -> Alcotest.fail "no context request");
  Alcotest.(check bool) "signed out" true (match h.model.auth with App.No_token _ -> true | _ -> false);
  Alcotest.(check bool) "no task page" true (h.model.task_page = None);
  (* A request in flight answering 401 once signed out: the login form
     stays as the user is filling it. *)
  send h (App.Login_handle "ilias");
  send h (App.Response ({ status = 401; text = "{}" }, fun _ -> App.Sign_out));
  Alcotest.(check bool) "the form kept" true
    (match h.model.auth with App.No_token { handle = "ilias"; error = None; _ } -> true | _ -> false)

(* Smaller fixes of the review (84jyqfmf §5, qw6m1vyf), one case each. *)

(* #/agents by its URL: every project's tasks, once the projects came. *)
let test_agents_by_url () =
  let h = start ~hash:"#/agents" server in
  settle h;
  let l = log h in
  Alcotest.(check bool) "demo's tasks" true (List.mem "GET /api/v1/projects/demo/tasks" l);
  Alcotest.(check bool) "other's tasks" true (List.mem "GET /api/v1/projects/other/tasks" l)

(* The settings page: a load that succeeds clears an earlier failure. *)
let test_settings_error_cleared () =
  let st, _ = Settings.init ~project:"demo" in
  let err : Api.error = { status = 500; code = "internal"; message = "down"; details = [] } in
  let st, _ = Settings.update st (Settings.Got_info (Error err)) in
  Alcotest.(check bool) "failed" true (st.load_error <> None);
  let info = match J.decode V1.Project_info.of_json {|{"id":"demo","name":"Demo","role":"admin","problems":[]}|} with Ok i -> i | Error e -> failwith e in
  let st, _ = Settings.update st (Settings.Got_info (Ok info)) in
  Alcotest.(check bool) "then loaded" true (st.load_error = None)

(* The settings page's two forms (frpf4jfv): saving one keeps the other's
   unsaved input; a refresh leaves a form being edited alone. *)
let test_settings_two_forms () =
  let info json = match J.decode V1.Project_info.of_json json with Ok i -> i | Error e -> failwith e in
  let fetched =
    info {|{"id":"demo","name":"Demo","role":"admin","problems":[],"repository":{"kind":"git","url":"git@x:a.git","branch":"main"},"reviewers":["bob"]}|}
  in
  let st, _ = Settings.init ~project:"demo" in
  let st, _ = Settings.update st (Settings.Got_info (Ok fetched)) in
  let st, _ = Settings.update st (Settings.Set_url "git@x:b.git") in
  let st, _ = Settings.update st (Settings.Set_reviewers "bob, carol") in
  (* The reviewers saved: the repository form keeps its typed URL. *)
  let saved = info {|{"id":"demo","name":"Demo","role":"admin","problems":[],"repository":{"kind":"git","url":"git@x:a.git","branch":"main"},"reviewers":["bob","carol"]}|} in
  let st, _ = Settings.update st (Settings.Saved (Settings.Reviewers, "Reviewers saved.", Ok saved)) in
  Alcotest.(check string) "the other form's URL, kept" "git@x:b.git" st.url;
  Alcotest.(check string) "the saved form, from the answer" "bob, carol" st.reviewers;
  (* A refresh meanwhile: the URL being edited stays. *)
  let st, _ = Settings.update st (Settings.Got_info (Ok saved)) in
  Alcotest.(check string) "a refresh: the edited URL stays" "git@x:b.git" st.url;
  (* The other way round. *)
  let st, _ = Settings.update st (Settings.Set_reviewers "bob") in
  let moved = info {|{"id":"demo","name":"Demo","role":"admin","problems":[],"repository":{"kind":"git","url":"git@x:b.git","branch":"main"},"reviewers":["bob","carol"]}|} in
  let st, _ = Settings.update st (Settings.Saved (Settings.Repository, "Saved.", Ok moved)) in
  Alcotest.(check string) "the reviewers' input, kept" "bob" st.reviewers;
  Alcotest.(check string) "the repository, from the answer" "git@x:b.git" st.url

(* A select the server refused (frpf4jfv): each refusal (and the members
   page's cancel) bumps the key its selects are made with, so they are made
   again from the stored value. (That the DOM then shows it is checked in a
   browser.) *)
let test_selects_after_refusal () =
  let err : Api.error = { status = 409; code = "conflict"; message = "refused"; details = [] } in
  let mb, _ = Members.init ~project:"demo" ~admin:true in
  let mb, _ = Members.update mb (Members.Done (Error err)) in
  Alcotest.(check int) "members: a refusal" 1 mb.refused;
  let mb, _ = Members.update mb Members.Leaving_cancel in
  Alcotest.(check int) "members: a cancel" 2 mb.refused;
  let me = match J.decode V1.Principal.of_json {|{"handle":"ilias","kind":"human","display_name":"Ilias","disabled":false,"server_admin":true}|} with Ok p -> p | Error e -> failwith e in
  let pr, _ = Principals.init ~me ~origin:"http://x" ~project:None () in
  let pr, _ = Principals.update pr (Principals.Membership_done ("demo", Error err)) in
  Alcotest.(check int) "principals: a membership refused" 1 pr.refused;
  let pr, _ = Principals.update pr (Principals.Profile_set (Error err)) in
  Alcotest.(check int) "principals: a profile refused" 2 pr.refused

(* The Principals tab, a member becoming a viewer or leaving (frpf4jfv):
   asked who takes the open tasks, offered only those the server accepts
   (a member or admin of that project, not disabled, not the one
   leaving); the choice sent as reassign_to; a refusal kept beside it. *)
let test_principals_leaving () =
  let dec f s = match J.decode f s with Ok x -> x | Error e -> failwith e in
  let principal s = dec V1.Principal.of_json s in
  let me = principal {|{"handle":"ilias","kind":"human","display_name":"Ilias","disabled":false,"server_admin":true}|} in
  let pr, _ = Principals.init ~me ~origin:"http://x" ~project:None () in
  let pr, _ =
    Principals.update pr
      (Principals.Got_principals
         (Ok
            [
              me;
              principal {|{"handle":"bob","kind":"human","display_name":"Bob","disabled":false,"server_admin":false}|};
              principal {|{"handle":"carol","kind":"human","display_name":"Carol","disabled":false,"server_admin":false}|};
              principal {|{"handle":"dave","kind":"human","display_name":"Dave","disabled":true,"server_admin":false}|};
              principal {|{"handle":"erin","kind":"human","display_name":"Erin","disabled":false,"server_admin":false}|};
            ]))
  in
  let member h r = dec V1.Member.of_json (Printf.sprintf {|{"handle":"%s","role":"%s"}|} h r) in
  let pr, _ =
    Principals.update pr
      (Principals.Got_members ("demo", Ok [ member "ilias" "admin"; member "bob" "member"; member "carol" "member"; member "dave" "member"; member "erin" "viewer" ]))
  in
  let bob = Handle.of_string_exn "bob" in
  let pr, cmds = Principals.update pr (Principals.Set_membership ("demo", bob, "viewer")) in
  Alcotest.(check int) "asked first, nothing sent" 0 (List.length cmds);
  Alcotest.(check (list string)) "offered: members and admins, not disabled, not bob" [ "ilias"; "carol" ]
    (List.map Handle.to_string (Principals.eligible pr "demo" bob));
  let pr, _ = Principals.update pr (Principals.Leaving_choose "carol") in
  let pr, cmds = Principals.update pr Principals.Leaving_confirm in
  let bodies = List.filter_map (function Api.Http (r, _) -> (match r.Api.body with Api.Json j -> Some (J.to_string j) | _ -> None) | _ -> None) cmds in
  Alcotest.(check (list string)) "sent with reassign_to" [ {|{"role":"viewer","reassign_to":"carol"}|} ] bodies;
  let err : Api.error = { status = 400; code = "bad_request"; message = "carol cannot take bob's tasks"; details = [] } in
  let pr, _ = Principals.update pr (Principals.Membership_done ("demo", Error err)) in
  Alcotest.(check bool) "refused: the prompt stays, the error beside it" true (pr.leaving <> None && pr.error <> None);
  let pr, _ = Principals.update pr Principals.Leaving_cancel in
  Alcotest.(check bool) "cancelled: closed" true (pr.leaving = None)

(* An open edit form, its title edited; someone else changes the title
   meanwhile: said beside Save until the form closes, whatever else the
   page does meanwhile; not overwritten silently. *)
let test_form_conflicts () =
  let h = open_a () in
  task_msg h Task_page.Edit;
  task_msg h (Task_page.Set_form (Title, "Mine"));
  let changed =
    Yojson.Safe.to_string
      (match Yojson.Safe.from_string (Lazy.force context_a) with
      | `Assoc l ->
          `Assoc
            (List.map
               (fun (k, v) ->
                 if k = "task" then
                   ( k,
                     match v with
                     | `Assoc t -> `Assoc (List.map (fun (k, v) -> if k = "title" then (k, `String "Theirs") else (k, v)) t)
                     | v -> v )
                 else (k, v))
               l)
      | j -> j)
  in
  let c = match J.decode V1.Context.of_json changed with Ok c -> c | Error e -> failwith e in
  task_msg h (Task_page.Loaded (Ok c));
  let said () = count (html h) "Changed meanwhile by someone else: title" = 1 in
  Alcotest.(check bool) "said" true (said ());
  Alcotest.(check bool) "the edit kept" true (match (page h).form with Some f -> f.title = "Mine" | None -> false);
  (* Another action of the page (a post) does not clear it. *)
  task_msg h (Task_page.Composer_input ("A note.", 7));
  task_msg h Task_page.Post;
  (* Right away (its refetch, settled below, would find it again). *)
  Alcotest.(check bool) "still said after a post" true (said ());
  settle h;
  task_msg h Task_page.Edit_cancel;
  Alcotest.(check bool) "gone with the form" false (said ())

let test_task_actions () =
  let views = Lazy.force sample in
  let v i = List.find (fun (v : V1.Task_view.t) -> Id.equal v.task.id i) views in
  let labels ~me i = List.map Task_page.action_label (Task_page.actions ~me:(Handle.of_string_exn me) (v i)) in
  Alcotest.check strings "d, mine, ready" [ "Start"; "Done"; "Assign…"; "Cancel…" ] (labels ~me:"ilias" d);
  Alcotest.check strings "e, mine, blocked" [ "Start"; "Done (force)…"; "Assign…"; "Cancel…" ] (labels ~me:"ilias" e);
  Alcotest.check strings "b, not mine" [ "Claim"; "Take"; "Assign…"; "Cancel…" ] (labels ~me:"ilias" b);
  Alcotest.check strings "a, in progress elsewhere" [ "Steal"; "Assign…"; "Cancel…" ] (labels ~me:"ilias" a);
  Alcotest.check strings "a, mine" [ "Done"; "Give back"; "Assign…"; "Cancel…" ] (labels ~me:"agent-1" a);
  Alcotest.check strings "f, done" [ "Reopen…" ] (labels ~me:"ilias" (id "ffff0006"));
  Alcotest.check strings "p, internal" [ "Assign…"; "Cancel…" ] (labels ~me:"ilias" p)

let test_task_edit () =
  let h = open_a () in
  task_msg h Task_page.Edit;
  Alcotest.(check int) "form" 1 (count (html h) {|<form class="edit"|});
  task_msg h (Task_page.Set_form (Title, "  New title "));
  task_msg h (Task_page.Set_form (Labels, "web, ui web"));
  task_msg h (Task_page.Set_form (Due, "2026-12-01"));
  task_msg h Task_page.Save;
  settle h;
  Alcotest.check strings "PATCH with If-Match, only the changed fields, then a refetch"
    [
      {|PATCH /api/v1/projects/demo/tasks/aaaa0001 if-match:sample {"title":"New title","labels":["ui","web"],"due":"2026-12-01"}|};
      "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300";
    ]
    (log h);
  Alcotest.(check bool) "form closed" true ((page h).form = None);
  (* Nothing changed: no request. *)
  h.log <- [];
  task_msg h Task_page.Edit;
  task_msg h Task_page.Save;
  Alcotest.check strings "no-op" [] (log h);
  (* A bad date is caught before sending. *)
  task_msg h Task_page.Edit;
  task_msg h (Task_page.Set_form (Due, "tomorrow"));
  task_msg h Task_page.Save;
  Alcotest.check strings "bad date" [] (log h);
  Alcotest.(check bool) "error" true ((page h).error <> None)

let test_task_edit_conflict () =
  let h =
    open_a
      ~writes:(fun _ -> json 412 {|{"error":{"code":"precondition_failed","message":"etag mismatch","details":{"etag":"new"}}}|})
      ()
  in
  task_msg h Task_page.Edit;
  task_msg h (Task_page.Set_form (Title, "Mine"));
  task_msg h Task_page.Save;
  settle h;
  let tp = page h in
  Alcotest.(check bool) "edits kept" true (match tp.form with Some f -> f.title = "Mine" | None -> false);
  Alcotest.(check bool) "explained" true (match tp.error with Some e -> count e "changed meanwhile" = 1 | None -> false);
  Alcotest.(check int) "refetched" 1 (count (String.concat "\n" (log h)) "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300");
  Alcotest.(check bool) "not busy" false tp.busy;
  (* The refetch shows that someone changed the priority: the form follows
     it, keeps the edited title, and saving again sends only the title. *)
  let c = match J.decode V1.Context.of_json (Lazy.force context_a) with Ok c -> c | Error e -> failwith e in
  let c = { c with task = { c.task with task = { c.task.task with priority = Task.P0 }; etag = "new" } } in
  task_msg h (Task_page.Loaded (Ok c));
  (match (page h).form with
  | Some f ->
      Alcotest.(check string) "edit kept" "Mine" f.title;
      Alcotest.(check string) "priority follows" "p0" f.priority
  | None -> Alcotest.fail "form closed");
  h.log <- [];
  task_msg h Task_page.Save;
  Alcotest.check strings "save again" [ {|PATCH /api/v1/projects/demo/tasks/aaaa0001 if-match:new {"title":"Mine"}|} ] (log h)

let test_task_operations () =
  let h =
    open_a
      ~writes:(fun r ->
        match r.path with
        | [ _; _; _; _; "claim" ] ->
            json 409 {|{"error":{"code":"conflict","message":"aaaa0001 is in progress by agent-1","details":{"reason":"steal_required","owner":"agent-1"}}}|}
        | _ -> json 200 {|{"revision":"r3","task":null}|})
      ()
  in
  task_msg h (Task_page.Act Task_page.Claim);
  settle h;
  Alcotest.(check (option string)) "409 shown"
    (Some "Cannot claim: aaaa0001 is in progress by agent-1 (reason: steal_required; owner: agent-1)")
    (page h).error;
  Alcotest.(check int) "error in the page" 1 (count (html h) "steal_required");
  h.log <- [];
  task_msg h (Task_page.Ask_reason Task_page.Cancel);
  Alcotest.(check int) "reason prompt" 1 (count (html h) "reason-input");
  task_msg h Task_page.Reason_confirm;
  Alcotest.(check (option string)) "reason required" (Some "A reason is required.") (page h).error;
  task_msg h (Task_page.Reason_input " duplicate ");
  task_msg h Task_page.Reason_confirm;
  settle h;
  Alcotest.check strings "cancel"
    [ {|POST /api/v1/projects/demo/tasks/aaaa0001/cancel {"reason":"duplicate"}|}; "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300" ]
    (log h);
  Alcotest.(check bool) "prompt closed" true ((page h).reason = None);
  Alcotest.(check (option string)) "no error" None (page h).error

(* A verdict names its round (4dpmaecz): the one shown at the click; changes
   requested, the one shown when the prompt opened, whatever was loaded while
   the person wrote. Refused, what was typed stays. *)
let test_verdict_round () =
  let refuse = ref false in
  let h =
    open_a
      ~writes:(fun _ ->
        if !refuse then json 409 {|{"error":{"code":"conflict","message":"round 2 is under review now","details":{"reason":"precondition","field":"round"}}}|}
        else json 200 {|{"revision":"r3","task":null}|})
      ()
  in
  let load round =
    let c = Option.get (page h).ctx in
    task_msg h (Task_page.Loaded (Ok { c with task = { c.task with task = { c.task.task with round } } }))
  in
  let sent () = List.filter (String.starts_with ~prefix:"POST") (log h) in
  let review body = [ "POST /api/v1/projects/demo/tasks/aaaa0001/review " ^ body ] in
  load 2;
  h.log <- [];
  task_msg h (Task_page.Act Task_page.Approve);
  settle h;
  Alcotest.check strings "approve: the round shown" (review {|{"verdict":"approve","round":2}|}) (sent ());
  load 1;
  h.log <- [];
  refuse := true;
  task_msg h (Task_page.Ask_reason Task_page.Request_changes);
  task_msg h (Task_page.Reason_input "Darker.");
  load 2;
  task_msg h Task_page.Reason_confirm;
  task_msg h Task_page.Reason_confirm;
  settle h;
  Alcotest.check strings "changes: the round shown when it opened, sent once"
    (review {|{"verdict":"request_changes","body":"Darker.","round":1}|})
    (sent ());
  Alcotest.(check bool) "refused: said" true ((page h).error <> None);
  Alcotest.(check bool) "  what was typed kept" true ((page h).reason = Some (Task_page.Request_changes, "Darker."))

(* Prerequisites: a direct one can be removed; one is added by its id or a
   unique prefix (aaaa0001 waits for ffff0006). *)
let test_task_prereqs () =
  let h = open_a () in
  Alcotest.(check int) "a remove button for the direct prerequisite" 1 (count (html h) "remove-prereq");
  Alcotest.(check int) "the add field" 1 (count (html h) "add-prereq-input");
  task_msg h (Task_page.Remove_prereq (id "ffff0006"));
  settle h;
  Alcotest.check strings "removed, then a refetch"
    [ "DELETE /api/v1/projects/demo/tasks/aaaa0001/deps/ffff0006"; "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300" ]
    (log h);
  h.log <- [];
  task_msg h (Task_page.Prereq_input " DDDD ");
  task_msg h Task_page.Add_prereq;
  settle h;
  Alcotest.check strings "added by a unique prefix"
    [ "PUT /api/v1/projects/demo/tasks/aaaa0001/deps/dddd0004"; "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300" ]
    (log h);
  Alcotest.(check string) "the field cleared" "" (page h).prereq_input;
  h.log <- [];
  let refused input expected =
    task_msg h (Task_page.Prereq_input input);
    task_msg h Task_page.Add_prereq;
    Alcotest.check strings ("nothing sent: " ^ input) [] (log h);
    Alcotest.(check (option string)) input (Some expected) (page h).error
  in
  refused "aaaa0001" "A task cannot wait for itself.";
  refused "zz" "No task of this project starts with zz (as of the page's last refresh); its full id works for a task made since."

(* Every operation the web UI offers (Surface, over Operations: 24k5vpe0)
   works: its page opened and its steps replayed, the request it names goes
   out. Each Via names an offered operation. *)
let test_surface () =
  Alcotest.(check (list string)) "consistent" [] (Operations.check Surface.surface);
  let ex =
    {
      Surface.project = "demo";
      task = a;
      prereq = id "ffff0006";
      other = d;
      artifact = "notes/result.md";
      me = Handle.of_string_exn "ilias";
      agent = Handle.of_string_exn "claude";
      profile = "default";
      token_id = "t1";
      notification = "n1";
      (* Never read: the request carries it as a blob the harness doesn't open. *)
      file = Obj.magic ();
    }
  in
  List.iter
    (fun (name, (o : Surface.offer Operations.offer)) ->
      match o with
      | Offered o ->
          let h = start ~hash:(Route.to_hash (o.route ex)) task_server in
          settle h;
          List.iter
            (fun m ->
              send h m;
              settle h)
            (o.steps ex);
          let want = o.request ex in
          (* The request, with or without a query or a body after it. *)
          let sent l = l = want || String.starts_with ~prefix:(want ^ " ") l || String.starts_with ~prefix:(want ^ "?") l in
          if not (List.exists sent h.log) then
            Alcotest.failf "%s (%s): no %S among:\n%s" name o.where want (String.concat "\n" (List.rev h.log))
      | Via _ | Withheld _ -> ())
    (Operations.to_list Surface.surface)

(* Assign: a member other than the current owner; aaaa0001 is agent-1's
   task in progress, so assigning it steals it. *)
let test_task_assign () =
  let h = open_a () in
  Alcotest.(check int) "assign button" 1 (count (html h) ">Assign…<");
  task_msg h Task_page.Ask_assign;
  settle h;
  Alcotest.check strings "members fetched" [ "GET /api/v1/projects/demo/members" ] (log h);
  List.iter
    (fun (who, n) -> Alcotest.(check int) ("candidate " ^ who) n (count (html h) (Printf.sprintf {|<option value="%s" selected|} who)))
    [ ("ilias", 1); ("claude", 1); ("agent-1", 0) (* the owner *); ("guest", 0) (* a viewer *) ];
  Alcotest.(check int) "steal warning" 1 (count (html h) "agent-1 has it in progress");
  h.log <- [];
  task_msg h Task_page.Assign_confirm;
  Alcotest.(check (option string)) "choice required" (Some "Choose the new owner.") (page h).error;
  task_msg h (Task_page.Assign_pick "claude");
  task_msg h Task_page.Assign_confirm;
  settle h;
  Alcotest.check strings "assign"
    [
      {|POST /api/v1/projects/demo/tasks/aaaa0001/assign {"owner":"claude","steal":true}|};
      "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300";
    ]
    (log h);
  Alcotest.(check bool) "prompt closed" true ((page h).assign = None)

(* Creating a subtask of a: the form, its checks, the request, then the
   new task's page. *)
let test_new_task () =
  let created = {|{"revision":"r9","task":|} ^ Yojson.Safe.to_string (sample_obj "bbbb0002") ^ "}" in
  let h = open_a ~writes:(fun _ -> json 201 created) () in
  Alcotest.(check int) "add subtask link" 1 (count (html h) {|href="#/p/demo/tasks/aaaa0001/new"|});
  send h (App.Route_changed (Route.New_task ("demo", Some a)));
  settle h;
  Alcotest.check strings "parent and members fetched"
    [ "GET /api/v1/projects/demo/members"; "GET /api/v1/projects/demo/tasks/aaaa0001" ]
    (log h);
  (* Owners: the members and admins, not viewers; "" (the default) is you. *)
  List.iter
    (fun (value, n) ->
      Alcotest.(check int) ("owner option " ^ value) n (count (html h) (Printf.sprintf {|<option value="%s" selected|} value)))
    [ ("", 1); ("agent-1", 1); ("claude", 1); ("ilias", 0) (* you: the "" option *); ("guest", 0) ];
  Alcotest.(check int) "form" 1 (count (html h) "New subtask");
  Alcotest.(check int) "parent title" 1 (count (html h) ">Spike: ocaml-vdom</a>");
  let nt () = match h.model.new_task with Some nt -> nt | None -> Alcotest.fail "no form" in
  let msg x = send h (App.New_task_msg x) in
  h.log <- [];
  msg New_task.Submit;
  Alcotest.(check (option string)) "title required" (Some "A title is required.") (nt ()).error;
  msg (New_task.Set (Title, "  Write tests "));
  msg New_task.Submit;
  Alcotest.(check (option string)) "description required" (Some "A description is required.") (nt ()).error;
  msg (New_task.Set (Description, "Unit tests for the spike."));
  msg (New_task.Set (Owner, "claude"));
  msg New_task.Submit;
  settle h;
  Alcotest.check strings "created, then its page"
    [
      {|POST /api/v1/projects/demo/tasks {"title":"Write tests","description":"Unit tests for the spike.","priority":"p2","parent":"aaaa0001","owner":"claude"}|};
      "route #/p/demo/tasks/bbbb0002";
      "GET /api/v1/projects/demo/tasks/bbbb0002/context?limit=300";
      "GET /api/v1/projects/demo/tasks";
    ]
    (List.filter (fun l -> not (String.starts_with ~prefix:"remember" l)) (log h));
  Alcotest.(check bool) "form dropped" true (h.model.new_task = None);
  (* At the root, from the tree. *)
  let h = start ~hash:"#/p/demo" server in
  settle h;
  Alcotest.(check int) "new task link" 1 (count (html h) {|href="#/p/demo/new"|});
  send h (App.Route_changed (Route.New_task ("demo", None)));
  settle h;
  Alcotest.(check int) "root form" 1 (count (html h) "At the root of demo")

(* Done, as a parent by its subtasks. *)
let ended_obj id =
  match sample_obj id with
  | `Assoc l -> `Assoc (List.map (function "effective_status", _ -> ("effective_status", `String "done") | x -> x) l)
  | j -> j

(* An open question with choices, waiting on ilias: its choices are buttons
   that post the answer. On a done task too (dncsnw0y: [ended]). *)
let test_answer_box ?(ended = false) () =
  let task =
    match if ended then ended_obj "aaaa0001" else sample_obj "aaaa0001" with
    | `Assoc l ->
        `Assoc
          (l
          @ [
              ( "waiting",
                `Assoc
                  [
                    ("on", `List [ `String "ilias" ]);
                    ("by", `String "agent-1");
                    ("since", `String "2026-11-11T10:00:00Z");
                    ("entry", `String "20261111T100000Z-0000");
                    ("turn", `String "on");
                    ("choices", `List [ `String "Allow once"; `String "Reject" ]);
                  ] );
            ])
    | j -> j
  in
  let question =
    {|{"type":"entry","entry":{"author":"agent-1","at":"2026-11-11T10:00:00Z","kind":"question","body":"May I run git commit?","choices":["Allow once","Reject"]}}|}
  in
  let context =
    Yojson.Safe.to_string
      (`Assoc
         [
           ("task", task);
           ("ancestors", `List []);
           ("prerequisites", `List []);
           ("dependents", `List []);
           ("children", `List []);
           ("timeline", `List [ Yojson.Safe.from_string question ]);
           ("artifacts", `List []);
         ])
  in
  let server (r : Api.request) =
    match (r.meth, r.path) with
    | Api.GET, [ "projects"; "demo"; "tasks"; "aaaa0001"; "context" ] -> json 200 context
    | Api.GET, _ -> server r
    | _ -> json 200 {|{"revision":"r2","task":null}|}
  in
  let h = start ~hash:"#/p/demo/tasks/aaaa0001" server in
  settle h;
  Alcotest.(check int) "choices listed" 1 (count (html h) "Choices: Allow once · Reject");
  Alcotest.(check int) "buttons" 2 (count (html h) {|class="choice"|});
  Alcotest.(check int) "whose turn" 1 (count (html h) "Question by agent-1, open since 2026-11-11 10:00 UTC; your turn.");
  (* ilias is asked: may close it in their own words. *)
  Alcotest.(check int) "post and close" 1 (count (html h) "Post and close");
  h.log <- [];
  task_msg h (Task_page.Answer "Allow once");
  settle h;
  Alcotest.check strings "answer posted"
    [
      {|POST /api/v1/projects/demo/tasks/aaaa0001/entries {"kind":"message","body":"Allow once"}|};
      "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300";
    ]
    (log h)

(* The asker (or the task's owner) can post and close the question. *)
let test_post_and_close () =
  let task =
    match sample_obj "aaaa0001" with
    | `Assoc l ->
        `Assoc
          (l
          @ [
              ( "waiting",
                `Assoc
                  [
                    ("on", `List [ `String "agent-1" ]);
                    ("by", `String "ilias");
                    ("since", `String "2026-11-11T10:00:00Z");
                    ("entry", `String "20261111T100000Z-0000");
                    ("turn", `String "by");
                  ] );
            ])
    | j -> j
  in
  let context =
    Yojson.Safe.to_string
      (`Assoc
         [
           ("task", task); ("ancestors", `List []); ("prerequisites", `List []); ("dependents", `List []);
           ("children", `List []); ("timeline", `List []); ("artifacts", `List []);
         ])
  in
  let server (r : Api.request) =
    match (r.meth, r.path) with
    | Api.GET, [ "projects"; "demo"; "tasks"; "aaaa0001"; "context" ] -> json 200 context
    | Api.GET, _ -> server r
    | _ -> json 200 {|{"revision":"r2","task":null}|}
  in
  let h = start ~hash:"#/p/demo/tasks/aaaa0001" server in
  settle h;
  Alcotest.(check int) "replied: ilias's turn" 1 (count (html h) "Question by ilias, open since 2026-11-11 10:00 UTC; your turn.");
  Alcotest.(check int) "post and close offered" 1 (count (html h) "Post and close");
  h.log <- [];
  task_msg h (Task_page.Composer_input ("Thanks, settled.", 16));
  task_msg h Task_page.Post_and_close;
  settle h;
  Alcotest.check strings "posted, closing"
    [
      {|POST /api/v1/projects/demo/tasks/aaaa0001/entries {"kind":"message","body":"Thanks, settled.","resolve":true}|};
      "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300";
    ]
    (log h)

(* Mentions (e6mqzxka): the token at the caret, by core's own parser; the
   members a mention notifies; a pick that core reads as a mention; offsets
   in UTF-16 at the boundary. *)
let test_mentions () =
  let module M = Coalesce_web.Mentions in
  let tok text = Option.map (fun (t : M.token) -> (t.start, t.prefix)) (M.token ~text ~caret:(String.length text)) in
  let check what want text = Alcotest.(check (option (pair int string))) what want (tok text) in
  check "at the end" (Some (4, "al")) "Ask @al";
  check "just the @" (Some (4, "")) "Ask @";
  check "after punctuation" (Some (1, "cl")) "(@cl";
  check "upper case typed: lower case prefix" (Some (0, "cl")) "@Cl";
  check "after a word's character: not a mention" None "a@b";
  check "a space before the caret: none" None "@al ";
  Alcotest.(check (option (pair int string))) "in a closed code span: none" None
    (Option.map (fun (t : M.token) -> (t.start, t.prefix)) (M.token ~text:"see `@al x`" ~caret:8));
  (* An unclosed backtick is no span for core: a mention there, so one here. *)
  check "after an unclosed backtick, as core reads it" (Some (5, "al")) "see `@al";
  check "in a fenced block: none" None "```\n@al";
  check "after the span closed: one" (Some (6, "al")) "`x` a @al";
  Alcotest.(check (option (pair int string))) "the caret inside a word" (Some (0, "cl"))
    (Option.map (fun (t : M.token) -> (t.start, t.prefix)) (M.token ~text:"@claude" ~caret:3));
  let h = Handle.of_string_exn in
  let members = [ h "claude"; h "claude-abscind"; h "coalesce-e8"; h "ilias" ] in
  Alcotest.(check (list string)) "matches by prefix" [ "claude"; "claude-abscind" ] (List.map Handle.to_string (M.matches members ~prefix:"cl"));
  Alcotest.(check int) "at most 8" 8 (List.length (M.matches (List.init 12 (fun i -> h (Printf.sprintf "a%d" i))) ~prefix:"a"));
  Alcotest.(check (list string)) "who a mention notifies: works there, not disabled"
    [ "agent-2"; "ilias" ]
    (List.map Handle.to_string
       (M.notified
          [ { V1.Member.handle = h "ilias"; role = V1.Role.Admin }; { handle = h "agent-1"; role = V1.Role.Member };
            { handle = h "agent-2"; role = V1.Role.Member }; { handle = h "guest"; role = V1.Role.Viewer } ]
          [ { V1.Principal.handle = h "agent-1"; kind = Agent; display_name = ""; sponsor = None; disabled = true; server_admin = false; profile = None; github = None } ]));
  (* A picked suggestion notifies: core finds the handle in the result. *)
  List.iter
    (fun (text, caret) ->
      match M.token ~text ~caret with
      | None -> Alcotest.failf "no token in %S" text
      | Some t ->
          let out, c = M.insert ~text t (h "claude") in
          Alcotest.(check bool) ("core reads the pick in " ^ String.escaped text) true (Handle.Set.mem (h "claude") (Entry.mentions out));
          Alcotest.(check string) ("  the caret after the space, in " ^ String.escaped text) " " (String.sub out (c - 1) 1))
    [ ("@", 1); ("Ask @cl", 7); ("(@cl) please", 4); ("@cl and more", 3); ("line one\n@c", 11); ("`code` @c", 9); ("x\n```\ny\n```\n@c", 16) ];
  (* UTF-16 at the boundary. *)
  Alcotest.(check (pair int int)) "é is one unit, two bytes" (2, 1) (M.utf16_to_byte "\xc3\xa9x" 1, M.byte_to_utf16 "\xc3\xa9x" 2);
  Alcotest.(check (pair int int)) "an emoji is two units, four bytes" (4, 2) (M.utf16_to_byte "\xf0\x9f\x99\x82x" 2, M.byte_to_utf16 "\xf0\x9f\x99\x82x" 4)

(* The task page's composer: members loaded once at the first token, the
   suggestions shown, a pick in place of the token and the caret set after
   it, in UTF-16; the project log's composer the same. *)
let test_composer_mentions () =
  let principals = {|[{"handle":"agent-1","kind":"agent","display_name":"","sponsor":"ilias","disabled":true,"server_admin":false}]|} in
  let srv (r : Api.request) = match (r.meth, r.path) with Api.GET, [ "principals" ] -> json 200 principals | _ -> server r in
  let tsrv (r : Api.request) = match (r.meth, r.path) with Api.GET, [ "principals" ] -> srv r | _ -> task_server r in
  let h = start ~hash:"#/p/demo/tasks/aaaa0001" tsrv in
  settle h;
  h.log <- [];
  task_msg h (Task_page.Composer_input ("Ask @", 5));
  settle h;
  Alcotest.check strings "the members, then the principals, once" [ "GET /api/v1/projects/demo/members"; "GET /api/v1/principals" ] (log h);
  let html () = html h in
  Alcotest.(check (list int)) "every one who works there, no viewer, none disabled" [ 1; 1; 0; 0 ]
    (List.map (fun s -> count (html ()) (">@" ^ s ^ "<")) [ "claude"; "ilias"; "agent-1"; "guest" ]);
  h.log <- [];
  task_msg h (Task_page.Composer_input ("Ask @c", 6));
  Alcotest.(check int) "narrowed" 0 (count (html ()) ">@ilias<");
  task_msg h (Task_page.Pick_mention (Handle.of_string_exn "claude"));
  Alcotest.(check string) "picked in place" "Ask @claude " (page h).composer;
  Alcotest.check strings "not loaded again; the caret after the space" [ "caret textarea.composer-body 12" ] (log h);
  Alcotest.(check int) "no suggestion after the space" 0 (count (html ()) "mention-suggestions");
  (* UTF-16 offsets: an é (1 unit) and an emoji (2) before the token. *)
  List.iter
    (fun (text, units, want) ->
      h.log <- [];
      task_msg h (Task_page.Composer_input (text, units));
      task_msg h (Task_page.Pick_mention (Handle.of_string_exn "claude"));
      Alcotest.(check string) ("picked after " ^ String.escaped text) want (page h).composer;
      Alcotest.check strings ("  the caret in UTF-16 after " ^ String.escaped text)
        [ Printf.sprintf "caret textarea.composer-body %d" (units - 3 + 8) ] (log h))
    [ ("\xc3\xa9 @cl", 5, "\xc3\xa9 @claude "); ("\xf0\x9f\x99\x82 @cl", 6, "\xf0\x9f\x99\x82 @claude ") ];
  task_msg h Task_page.Post;
  settle h;
  Alcotest.(check int) "posted: no suggestion" 0 (count (html ()) "mention-suggestions");
  (* The project log's composer. *)
  let h = start ~hash:"#/p/demo/log" srv in
  settle h;
  h.log <- [];
  send h (App.Project_log_msg (Project_log.Composer_input ("Hello @il", 9)));
  settle h;
  Alcotest.(check int) "the project log's suggestion" 1 (count (Vdom.to_html (App.view h.model)) ">@ilias<");
  h.log <- [];
  send h (App.Project_log_msg (Project_log.Pick_mention (Handle.of_string_exn "ilias")));
  Alcotest.check strings "  picked, the caret set" [ "caret textarea.composer-input 13" ] (log h)

let test_task_log () =
  let h = open_a () in
  let timeline () = match (page h).ctx with Some c -> c.timeline | None -> [] in
  let before = timeline () in
  task_msg h (Task_page.Composer_input ("Looks good @claude", 18));
  task_msg h (Task_page.Composer_kind "note");
  task_msg h Task_page.Post;
  settle h;
  Alcotest.check strings "post"
    [
      (* The members a mention notifies, loaded at the first "@" typed
         (e6mqzxka). *)
      "GET /api/v1/projects/demo/members";
      {|POST /api/v1/projects/demo/tasks/aaaa0001/entries {"kind":"note","body":"Looks good @claude"}|};
      "GET /api/v1/principals";
      "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300";
    ]
    (log h);
  Alcotest.(check string) "composer cleared" "" (page h).composer;
  (* The refetched timeline reuses the unchanged items. *)
  Alcotest.(check bool) "timeline items reused" true (List.for_all2 ( == ) before (timeline ()));
  h.log <- [];
  task_msg h (Task_page.Download "notes/result.md");
  Alcotest.check strings "download" [ "download /api/v1/projects/demo/tasks/aaaa0001/artifacts/notes/result.md as result.md" ] (log h);
  settle h;
  Alcotest.(check bool) "download failure shown" true (match (page h).upload with Some s -> count s "Cannot download" = 1 | None -> false)


(* ---------- Live updates, inbox, ready ---------- *)

let notif ?(project = "demo") ?(task = "aaaa0001") n kind =
  Printf.sprintf
    {|{"id":"c%d-0","project":"%s","revision":"c%d","at":"2026-11-11T12:00:00Z","kind":"%s","message":"%s is ready","task":"%s"}|}
    n project n kind task task

let decode_notif s = match J.decode V1.Notification.of_json s with Ok n -> n | Error e -> failwith e

let live_server inbox (r : Api.request) =
  match (r.meth, r.path) with
  | Api.GET, [ "inbox" ] -> json 200 ("[" ^ String.concat "," !inbox ^ "]")
  | Api.POST, [ "inbox"; "ack" ] -> json 200 {|{"acked":1}|}
  | _ -> task_server r

let event h e =
  match h.live with
  | Some (on_event, _) -> send h (on_event e)
  | None -> Alcotest.fail "no live stream open"

let closed h status =
  match h.live with
  | Some (_, on_closed) ->
      h.live <- None;
      send h (on_closed { status; text = "" })
  | None -> Alcotest.fail "no live stream open"

let fire_timers h =
  let t = h.timers in
  h.timers <- [];
  List.iter (fun (_, msg) -> send h msg) t

let revision ?(project = "demo") rev =
  V1.Live.Revision { project; revision = rev; actor = None; op = None; tasks = [ a ]; project_changed = false }

let hello heads = V1.Live.Hello (List.map (fun (project, revision) -> { V1.Live.project; revision }) heads)

(* Questions waiting on ilias: the header's count, the Waiting view, the
   badge in the tree; refetched after a revision of their project. *)
let test_waiting () =
  let waiting_task =
    match sample_obj "aaaa0001" with
    | `Assoc l ->
        `Assoc (l @ [ ("waiting", `Assoc [ ("on", `List [ `String "ilias" ]); ("by", `String "agent-1"); ("since", `String "2026-11-17T21:00:00Z"); ("entry", `String "20261117T210000Z-0000") ]) ])
    | j -> j
  in
  waiting_json := Yojson.Safe.to_string (`List [ waiting_task ]);
  Fun.protect ~finally:(fun () -> waiting_json := "[]") @@ fun () ->
  let h = start ~hash:"#/p/demo" server in
  settle h;
  Alcotest.(check int) "count in the header" 1 (count (html h) {|<span class="count waiting-count">2</span>|});
  (* The badge, as the tree and the task page show it. *)
  let v = V1.Task_view.of_json waiting_task in
  Alcotest.(check int) "badge" 1 (count (Vdom.to_html (Common.waiting_badge v)) ">waiting on ilias<");
  Alcotest.(check int) "on a done task too (dncsnw0y)" 1
    (count (Vdom.to_html (Common.waiting_badge { v with effective_status = Eff.Done })) ">waiting on ilias<");
  (* Both projects answer with the same task here: two entries. *)
  send h (App.Route_changed Route.Waiting);
  settle h;
  Alcotest.(check int) "rows" 2 (count (html h) {|class="row waiting-row"|});
  Alcotest.(check int) "asked by" 2 (count (html h) {|<span class="owner">agent-1</span>|});
  Alcotest.(check int) "one section per project" 2 (count (html h) {|class="waiting-project"|});
  Alcotest.(check int) "headed by the project's name" 1 (count (html h) {|<a href="#/p/other">Other</a>|});
  (* Answered: after the next revision, the count is gone. *)
  waiting_json := "[]";
  h.log <- [];
  event h (revision "r9");
  fire_timers h;
  settle h;
  Alcotest.check strings "refetched" [ "after 200"; "GET /api/v1/projects/demo/tasks?waiting_on=ilias" ] (log ~waiting:true h);
  Alcotest.(check int) "one left (other project)" 1 (count (html h) {|class="row waiting-row"|});
  Alcotest.(check int) "its section only" 1 (count (html h) {|class="waiting-project"|})

let test_live_refetch () =
  let inbox = ref [ notif 1 "task_ready" ] in
  let h = start ~hash:"#/p/demo" (live_server inbox) in
  settle h;
  Alcotest.(check bool) "connecting" true (h.model.live = App.Connecting);
  h.log <- [];
  event h (hello [ ("demo", "r1"); ("other", "o1") ]);
  settle h;
  Alcotest.check strings "hello: inbox fetched" [ "GET /api/v1/inbox" ] (log h);
  Alcotest.(check bool) "connected" true (h.model.live = App.Connected);
  Alcotest.(check int) "inbox count in the header" 1 (count (html h) {|<span class="count">1</span>|});
  (* Two revisions of the project on screen: one refetch, after a short delay. *)
  h.log <- [];
  event h (revision "r2");
  event h (revision "r3");
  event h (revision ~project:"other" "o2");
  Alcotest.check strings "one timer" [ "after 200" ] (log h);
  fire_timers h;
  settle h;
  Alcotest.check strings "refetch" [ "after 200"; "GET /api/v1/projects/demo/tasks" ] (log h);
  (* Another project only: nothing to refetch. *)
  h.log <- [];
  event h (revision ~project:"other" "o3");
  fire_timers h;
  Alcotest.check strings "other project" [ "after 200" ] (log h);
  (* Notifications: added once, whatever the number of deliveries. *)
  event h (V1.Live.Notification (decode_notif (notif 2 "owner_changed")));
  event h (V1.Live.Notification (decode_notif (notif 2 "owner_changed")));
  Alcotest.(check int) "two unread" 2 (List.length h.model.inbox);
  (* The task page is refreshed too. *)
  send h (App.Route_changed (Route.Task ("demo", a)));
  settle h;
  h.log <- [];
  event h (revision "r4");
  fire_timers h;
  Alcotest.check strings "task page"
    [ "after 200"; "GET /api/v1/projects/demo/tasks/aaaa0001/context?limit=300"; "GET /api/v1/projects/demo/tasks" ]
    (log h)

(* A 401 on the live stream (frpf4jfv): told by how the page signed in,
   as for any response; a session user is not told to paste a token. *)
let test_live_refused () =
  let session = {|{"principal":|} ^ whoami ^ {|,"page_token":"page-1","expires_at":"2026-11-28T00:00:00Z"}|} in
  let error h = match h.model.auth with App.No_token { error; _ } -> error | _ -> None in
  let h = start ~token:None (fun (r : Api.request) -> match (r.meth, r.path) with Api.GET, [ "session" ] -> json 200 session | _ -> server r) in
  settle h;
  closed h 401;
  Alcotest.(check (option string)) "a session: its end, said"
    (Some "Your session has ended (it expired, or you signed out elsewhere). Sign in again.") (error h);
  let h = start server in
  settle h;
  closed h 401;
  Alcotest.(check (option string)) "a token: rejected, said"
    (Some "The server rejected the token (unknown, expired or revoked). Sign in again.") (error h)

(* A hello after a reconnect naming a project the page does not know (made,
   or joined, while disconnected): the project list again (frpf4jfv); one it
   knows, not. *)
let test_live_hello_unknown () =
  let h = start ~hash:"#/p/demo" (live_server (ref [])) in
  settle h;
  h.log <- [];
  event h (hello [ ("demo", "r1") ]);
  settle h;
  Alcotest.(check bool) "known projects: the list not fetched" false (List.mem "GET /api/v1/projects" (log h));
  h.log <- [];
  event h (hello [ ("demo", "r1"); ("newer", "n1") ]);
  settle h;
  Alcotest.(check bool) "an unknown one: the list fetched again" true (List.mem "GET /api/v1/projects" (log h))

(* A notification arriving on the stream while the inbox's GET is in
   flight (frpf4jfv): the answer, asked before it came, lacks it; it is
   kept, not dropped until the next fetch. *)
let test_live_inbox_race () =
  let inbox = ref [ notif 1 "task_ready" ] in
  let h = start ~hash:"#/p/demo" (live_server inbox) in
  settle h;
  event h (hello [ ("demo", "r1") ]);
  settle h;
  Alcotest.(check int) "one" 1 (List.length h.model.inbox);
  (* The inbox asked for (a reconnect's hello), then a notification on the
     stream before the answer, which does not have it. *)
  event h (hello [ ("demo", "r1") ]);
  event h (V1.Live.Notification (decode_notif (notif 2 "owner_changed")));
  settle h;
  Alcotest.(check (list string)) "both, the late one kept" [ "c1-0"; "c2-0" ]
    (List.map (fun (n : V1.Notification.t) -> n.id) h.model.inbox)

(* A pasted token the browser will not keep (its storage blocked,
   frpf4jfv): said at sign-in, not left to a reload to show; with storage,
   nothing said. *)
let test_token_unkept () =
  let sign_in ~token_kept =
    let h = start ~token:None ~token_kept server in
    settle h;
    send h (App.Use_token true);
    send h (App.Token_input "tok");
    send h App.Token_submit;
    settle h;
    h
  in
  let h = sign_in ~token_kept:false in
  Alcotest.(check bool) "signed in" true (match h.model.auth with App.Signed_in _ -> true | _ -> false);
  Alcotest.(check int) "storage blocked: said" 1 (count (html h) "token-unkept");
  let h = sign_in ~token_kept:true in
  Alcotest.(check int) "storage: nothing said" 0 (count (html h) "token-unkept")

(* Who may take a leaving member's open tasks (frpf4jfv): one rule,
   V1.Member.may_take_tasks, read by the server (Registry.may_take_tasks,
   Membership.can_leave) and by the Principals tab's offer. Every
   combination of role, disabled and leaving, against SPEC's statement (a
   member or admin, not disabled, not the one leaving), for the rule and
   for the offer built on it. *)
let test_may_take_tasks () =
  let dec f s = match J.decode f s with Ok x -> x | Error e -> failwith e in
  let leaving = Handle.of_string_exn "leaver" in
  List.iter
    (fun role ->
      List.iter
        (fun disabled ->
          List.iter
            (fun is_leaving ->
              let k = if is_leaving then leaving else Handle.of_string_exn "kay" in
              let expected = (role = V1.Role.Member || role = V1.Role.Admin) && (not disabled) && not is_leaving in
              let what = Printf.sprintf "%s, %s, %s" (V1.Role.to_string role) (if disabled then "disabled" else "enabled") (if is_leaving then "leaving" else "staying") in
              Alcotest.(check bool) ("the rule: " ^ what) expected (V1.Member.may_take_tasks ~leaving k ~role ~disabled);
              let me = dec V1.Principal.of_json {|{"handle":"ilias","kind":"human","display_name":"Ilias","disabled":false,"server_admin":true}|} in
              let pr, _ = Principals.init ~me ~origin:"http://x" ~project:None () in
              let principal =
                dec V1.Principal.of_json
                  (Printf.sprintf {|{"handle":"%s","kind":"human","display_name":"K","disabled":%b,"server_admin":false}|} (Handle.to_string k) disabled)
              in
              let pr, _ = Principals.update pr (Principals.Got_principals (Ok [ me; principal ])) in
              let pr, _ = Principals.update pr (Principals.Got_members ("demo", Ok [ { V1.Member.handle = k; role } ])) in
              Alcotest.(check bool) ("the offer: " ^ what) expected (List.exists (Handle.equal k) (Principals.eligible pr "demo" leaving)))
            [ false; true ])
        [ false; true ])
    [ V1.Role.Viewer; V1.Role.Member; V1.Role.Admin ]

let test_live_reconnect () =
  let h = start ~hash:"#/p/demo" (live_server (ref [])) in
  settle h;
  event h (hello [ ("demo", "r1") ]);
  settle h;
  h.log <- [];
  (* The stream drops: retry after 1 s, then 2 s, 4 s... *)
  closed h 0;
  Alcotest.(check bool) "waiting" true (h.model.live = App.Waiting 1000);
  Alcotest.(check int) "shown" 1 (count (html h) "offline, retrying in 1 s");
  fire_timers h;
  Alcotest.(check bool) "reconnecting" true (h.model.live = App.Connecting);
  closed h 503;
  Alcotest.(check bool) "backoff" true (h.model.live = App.Waiting 2000);
  fire_timers h;
  closed h 0;
  Alcotest.(check bool) "backoff 2" true (h.model.live = App.Waiting 4000);
  fire_timers h;
  Alcotest.check strings "log" [ "after 1000"; "live open"; "after 2000"; "live open"; "after 4000"; "live open" ] (log h);
  (* Connected again: the head of demo moved meanwhile, so the tree is refetched. *)
  h.log <- [];
  event h (hello [ ("demo", "r9") ]);
  fire_timers h;
  settle h;
  Alcotest.check strings "resync" [ "GET /api/v1/inbox"; "after 200"; "GET /api/v1/projects/demo/tasks" ] (log h);
  Alcotest.(check int) "failures reset" 0 h.model.live_failures;
  (* A rejected token ends the session. *)
  closed h 401;
  Alcotest.(check bool) "signed out" true (match h.model.auth with App.No_token _ -> true | _ -> false);
  Alcotest.(check (option string)) "token forgotten" None h.token;
  (* A 403 for the page token (jttk1nm8: missing or wrong) means the same:
     sign in again; another 403 does not. *)
  let h = start ~hash:"#/p/demo" (live_server (ref [])) in
  settle h;
  (match h.live with
  | Some (_, on_closed) ->
      h.live <- None;
      send h (on_closed { status = 403; text = {|{"error":{"code":"forbidden","message":"x","details":{"reason":"role"}}}|} })
  | None -> Alcotest.fail "no live stream open");
  Alcotest.(check bool) "another 403: still signed in" true (match h.model.auth with App.No_token _ -> false | _ -> true);
  let h = start ~hash:"#/p/demo" (live_server (ref [])) in
  settle h;
  (match h.live with
  | Some (_, on_closed) ->
      h.live <- None;
      send h (on_closed { status = 403; text = {|{"error":{"code":"forbidden","message":"x","details":{"reason":"page_token"}}}|} })
  | None -> Alcotest.fail "no live stream open");
  Alcotest.(check bool) "page token refused: signed out" true (match h.model.auth with App.No_token _ -> true | _ -> false);
  (* Sign-out closes the stream. *)
  let h = start ~hash:"#/p/demo" (live_server (ref [])) in
  settle h;
  h.log <- [];
  send h App.Sign_out;
  Alcotest.check strings "close" [ "save token"; "page token cleared"; "live close" ] (log h)

let test_inbox () =
  let inbox = ref [ notif 1 "task_ready"; notif ~task:"bbbb0002" 2 "mentioned" ] in
  let h = start ~hash:"#/inbox" (live_server inbox) in
  settle h;
  Alcotest.check strings "requests" [ "GET /api/v1/whoami"; "GET /api/v1/projects"; "GET /api/v1/inbox"; "live open" ] (log h);
  let page = html h in
  Alcotest.(check int) "two notifications" 2 (count page {|<li class="notification|});
  Alcotest.(check int) "newest first" 1 (count page {|<ul class="notifications"><li class="notification kind-mentioned"|});
  Alcotest.(check int) "link to the task" 1 (count page {|href="#/p/demo/tasks/bbbb0002"|});
  h.log <- [];
  send h (App.Inbox_msg (Inbox.Ack [ "c1-0" ]));
  settle h;
  Alcotest.check strings "ack" [ {|POST /api/v1/inbox/ack {"ids":["c1-0"]}|} ] (log h);
  Alcotest.(check int) "one left" 1 (List.length h.model.inbox);
  h.log <- [];
  send h (App.Inbox_msg Inbox.Ack_all);
  settle h;
  Alcotest.check strings "ack all" [ {|POST /api/v1/inbox/ack {"all":true}|} ] (log h);
  Alcotest.(check int) "empty" 1 (count (html h) "No unread notifications.")

let test_ready () =
  let h = start ~hash:"#/p/demo/ready" (live_server (ref [])) in
  settle h;
  Alcotest.(check bool) "mine" true (List.mem "GET /api/v1/projects/demo/tasks?readiness=ready&owner=ilias" (log h));
  Alcotest.(check int) "rows" 7 (count (html h) {|<li class="row|});
  h.log <- [];
  send h (App.Ready_scope true);
  settle h;
  Alcotest.check strings "everyone's" [ "GET /api/v1/projects/demo/tasks?readiness=ready" ] (log h);
  Alcotest.(check int) "scope button" 1 (count (html h) ">Only mine<");
  (* Live: the ready list is refetched too. *)
  event h (hello [ ("demo", "r1") ]);
  settle h;
  h.log <- [];
  event h (revision "r2");
  fire_timers h;
  Alcotest.check strings "live" [ "after 200"; "GET /api/v1/projects/demo/tasks?readiness=ready" ] (log h)

(* Task ids in text link to their pages: ids with a digit always, words
   that merely look like ids ("strength") only when the page knows them. *)
let test_linkify () =
  let html ?known t = String.concat "" (List.map Vdom.to_html (Common.linkify ?known "demo" t)) in
  Alcotest.(check string) "with a digit"
    {|see <a href="#/p/demo/tasks/kbk549c0" class="id-ref">kbk549c0</a>, then|}
    (html "see kbk549c0, then");
  Alcotest.(check string) "plain word" "strength abcdefgh" (html "strength abcdefgh");
  Alcotest.(check string) "known word"
    {|<a href="#/p/demo/tasks/abcdefgh" class="id-ref">abcdefgh</a>|}
    (html ~known:(Coalesce_core.Id.Set.singleton (Coalesce_core.Id.of_string_exn "abcdefgh")) "abcdefgh");
  Alcotest.(check string) "longer word" "kbk549c0x xkbk549c0 kbk549c" (html "kbk549c0x xkbk549c0 kbk549c");
  Alcotest.(check string) "uppercase" "KBK549C0" (html "KBK549C0")

(* Minimal markdown (r052cqgd): blocks, inline marks, links, no HTML. *)
let test_markdown () =
  let md s = String.concat "" (List.map Vdom.to_html (Markdown.render ~text:(fun t -> [ Vdom.text t ]) s)) in
  let check name expected s = Alcotest.(check string) name expected (md s) in
  check "paragraphs and breaks" "<p>one<br/>two</p><p>three</p>" "one\ntwo\n\nthree";
  check "lists" "<p>Steps:</p><ul><li>a</li><li>b <code>c</code></li></ul><ol><li>x</li><li>y</li></ol>"
    "Steps:\n- a\n- b `c`\n\n1. x\n2. y";
  check "marks" "<p><strong>bold</strong>, <em>it</em>, <em>it</em>, snake_case_name, 2 * 3 * 4</p>"
    "**bold**, *it*, _it_, snake_case_name, 2 * 3 * 4";
  check "code block" "<pre><code>let x = 1\n\n*not* markup</code></pre>" "```ocaml\nlet x = 1\n\n*not* markup\n```";
  check "heading and quote" {|<h4 class="md-h">State</h4><blockquote>quoted</blockquote>|} "# State\n> quoted";
  check "links"
    {|<p><a href="https://x.org/a" rel="noopener noreferrer" target="_blank">site<bdi class="link-host" dir="ltr"> (x.org)</bdi></a> and <a href="https://y.org/b" rel="noopener noreferrer" target="_blank">https://y.org/b</a>.</p>|}
    "[site](https://x.org/a) and https://y.org/b.";
  check "unsafe link stays text" "<p>[x](javascript:alert(1))</p>" "[x](javascript:alert(1))";
  (* Untrusted text, shown to people (n230e9a9): escaped after parsing,
     code included; what is ordinary in people's text kept. *)
  check "a link that says one address and goes to another"
    {|<p><a href="https://evil.example/x" rel="noopener noreferrer" target="_blank">https://good.example<bdi class="link-host" dir="ltr"> (evil.example)</bdi></a></p>|}
    "[https://good.example](https://evil.example/x)";
  check "the host connected to: no userinfo, no port"
    {|<p><a href="https://good.example@evil.example:8443/x" rel="noopener noreferrer" target="_blank">docs<bdi class="link-host" dir="ltr"> (evil.example)</bdi></a></p>|}
    "[docs](https://good.example@evil.example:8443/x)";
  check "an override in a label: escaped, the host apart"
    {|<p><a href="https://evil.example/x" rel="noopener noreferrer" target="_blank">⟨U+202E⟩docs<bdi class="link-host" dir="ltr"> (evil.example)</bdi></a></p>|}
    "[\226\128\174docs](https://evil.example/x)";
  check "tag characters escaped" "<p>a⟨U+E0041⟩⟨U+E0042⟩b</p>" "a\243\160\129\129\243\160\129\130b";
  check "in code too" "<p><code>x⟨U+E0041⟩</code></p><pre><code>⟨U+001B⟩[2J</code></pre>" "`x\243\160\129\129`\n\n```\n\027[2J\n```";
  check "an emoji sequence and a bidi mark kept" "<p>👩\226\128\141💻 \226\128\143שלום</p>" "👩\226\128\141💻 \226\128\143שלום";
  check "not assembled across markup" "<p><strong>\226\128\174x</strong></p>" "**\226\128\174x**";
  (* Unmatched delimiters, many of them: rendered in about linear time
     (each used to scan to the end of the text: s958jbcb). *)
  let long = String.concat "" (List.init 40_000 (fun _ -> "[*_`")) ^ "](x" in
  let t0 = Unix.gettimeofday () in
  ignore (md long);
  Alcotest.(check bool) "unmatched delimiters, fast" true (Unix.gettimeofday () -. t0 < 2.0);
  (* A bare URL's _ and * are its own, not emphasis (84jyqfmf §5). *)
  check "a bare URL taken whole"
    {|<p>see <a href="https://x.org/a_b_c/*d*" rel="noopener noreferrer" target="_blank">https://x.org/a_b_c/*d*</a> and <em>this</em></p>|}
    "see https://x.org/a_b_c/*d* and _this_";
  check "emphasis closing right after a URL"
    {|<p><em>see <a href="https://x.org/a" rel="noopener noreferrer" target="_blank">https://x.org/a</a></em> <strong><a href="https://y.org" rel="noopener noreferrer" target="_blank">https://y.org</a></strong></p>|}
    "*see https://x.org/a* **https://y.org**";
  (* Tables (GitHub's): alignment, inline markup in cells, escaped and
     code pipes, short rows padded; the paragraph before ends at the table. *)
  check "table"
    ({|<p>Results:</p><div class="md-table"><table><thead><tr><th style="text-align:left">Name</th><th style="text-align:right">Count</th><th>Note</th></tr></thead>|}
    ^ {|<tbody><tr><td style="text-align:left"><strong>a</strong></td><td style="text-align:right">1</td><td>x | y</td></tr>|}
    ^ {|<tr><td style="text-align:left"><code>b|c</code></td><td style="text-align:right">2</td><td/></tr></tbody></table></div><p>after</p>|})
    "Results:\n| Name | Count | Note |\n|:-----|------:|------|\n| **a** | 1 | x \\| y |\n| `b|c` | 2 |\n\nafter";
  check "a pipe in a paragraph is not a table" "<p>a | b</p>" "a | b";
  (* Markup in the source stays inside text nodes (wrapped in <t> here; the
     native to_html does not escape them, the browser's text nodes are inert). *)
  let marked s = String.concat "" (List.map Vdom.to_html (Markdown.render ~text:(fun t -> [ Vdom.elt "t" [ Vdom.text t ] ]) s)) in
  Alcotest.(check string) "no html" "<p><t><script>alert(1)</script> <b></t></p>" (marked "<script>alert(1)</script> <b>");
  check "unclosed marks" "<p>**open `tick [link</p>" "**open `tick [link";
  (* Task ids link through [text], but not inside code. *)
  let html = String.concat "" (List.map Vdom.to_html (Markdown.render ~text:(Common.linkify "demo") "see kbk549c0, `kbk549c0`")) in
  Alcotest.(check string) "ids"
    {|<p>see <a href="#/p/demo/tasks/kbk549c0" class="id-ref">kbk549c0</a>, <code>kbk549c0</code></p>|} html

(* The agents page (#/agents): agents only, those the viewer sponsors
   first; presence; each workstream (a task at the top of a subtree of the
   agent's own) with its members and the work pushed. *)
let test_agents () =
  let h = Handle.of_string_exn in
  let tasks = Lazy.force sample in
  (* claude holds bbbb0002 and cccc0003, below ilias's pppp0000: two
     workstreams; agent-1 holds aaaa0001. *)
  Alcotest.(check (list string)) "claude's workstreams" [ "bbbb0002"; "cccc0003" ]
    (List.map (fun (r, _) -> Id.to_string r) (Agents.workstreams (h "claude") tasks));
  Alcotest.(check (list string)) "agent-1's" [ "aaaa0001" ]
    (List.map (fun (r, _) -> Id.to_string r) (Agents.workstreams (h "agent-1") tasks));
  (* A subtask of agent-1's below its own task joins that workstream. *)
  let sub =
    let j = sample_obj "dddd0004" in
    let j = match j with `Assoc l -> `Assoc (List.map (function ("owner", _) -> ("owner", `String "agent-1") | ("parent", _) -> ("parent", `String "aaaa0001") | x -> x) (if List.mem_assoc "parent" l then l else ("parent", `String "aaaa0001") :: l)) | j -> j in
    Result.get_ok (J.decode V1.Task_view.of_json (Yojson.Safe.to_string j))
  in
  Alcotest.(check (list (pair string (list string)))) "one workstream, two members"
    [ ("aaaa0001", [ "aaaa0001"; "dddd0004" ]) ]
    (List.map
       (fun (r, ms) -> (Id.to_string r, List.map (fun (v : V1.Task_view.t) -> Id.to_string v.task.id) ms))
       (Agents.workstreams (h "agent-1") (tasks @ [ sub ])));
  let principal handle kind sponsor =
    { V1.Principal.handle = h handle; kind; display_name = ""; sponsor = Option.map h sponsor; disabled = false; server_admin = false; profile = None; github = None }
  in
  let t =
    Agents.set_tasks
      (Agents.set_principals Agents.empty
         [ principal "claude" Agent (Some "bob"); principal "agent-1" Agent (Some "ilias"); principal "ilias" Human None ])
      "demo" tasks
  in
  let ts = Coalesce_core.Timestamp.of_string_exn "2026-11-20T10:00:00Z" in
  let presence =
    [
      { V1.Presence.handle = h "agent-1"; online = true; host = "box (pid 1)"; since = ts; last_seen = ts; offers = None };
      { V1.Presence.handle = h "claude"; online = false; host = "box (pid 2)"; since = ts; last_seen = ts; offers = None };
    ]
  in
  let html = Vdom.to_html (Agents.view ~me:(h "ilias") ~presence t) in
  Alcotest.(check int) "agents only" 2 (count html "<section class=\"agent\"");
  Alcotest.(check bool) "the viewer's agents first" true
    (let i s = let n = String.length s in let rec at k = if String.sub html k n = s then k else at (k + 1) in at 0 in
     i "data-handle=\"agent-1\"" < i "data-handle=\"claude\"");
  Alcotest.(check int) "online" 1 (count html "online: box (pid 1)");
  Alcotest.(check int) "offline" 1 (count html "offline since");
  Alcotest.(check int) "workstreams" 3 (count html "class=\"workstream\"")

(* The project's settings: its repository, changed by admins (PATCH, the
   server's errors as is), read-only for others, refreshed by revisions
   without losing what is being typed. *)
let test_settings () =
  let repo = ref {|null|} in
  let info id role =
    Printf.sprintf {|{"id":"%s","name":"%s","role":"%s","problems":[],"warnings":["aaaa0001: owner dave is not a member of the project"]%s}|} id (String.capitalize_ascii id) role
      (if !repo = "null" then "" else {|,"repository":|} ^ !repo)
  in
  let server (r : Api.request) =
    match (r.meth, r.path, r.body) with
    | Api.GET, [ "projects"; "demo" ], _ -> json 200 (info "demo" "admin")
    | Api.GET, [ "projects"; "other" ], _ -> json 200 (info "other" "viewer")
    | Api.PATCH, [ "projects"; "demo" ], Api.Json (`Assoc [ ("repository", `Null) ]) ->
        repo := "null";
        json 200 (info "demo" "admin")
    | Api.PATCH, [ "projects"; "demo" ], Api.Json (`Assoc [ ("repository", (`Assoc l as j)) ]) ->
        if List.assoc_opt "url" l = Some (`String "not a url") then
          json 400 {|{"error":{"code":"bad_request","message":"invalid repository url not a url","details":{"field":"repository"}}}|}
        else (
          repo := Yojson.Safe.to_string j;
          json 200 (info "demo" "admin"))
    | _ -> server r
  in
  let h = start ~hash:"#/p/demo" server in
  settle h;
  Alcotest.(check int) "nav link" 1 (count (html h) {|href="#/p/demo/settings"|});
  h.log <- [];
  send h (App.Route_changed (Route.Settings "demo"));
  settle h;
  (* Its warnings, for its admins (SPEC §3.6). *)
  Alcotest.(check int) "warnings shown" 1 (count (html h) "owner dave is not a member");
  Alcotest.check strings "fetched, with the members" [ "GET /api/v1/projects/demo?warnings=true"; "GET /api/v1/projects/demo/members"; "GET /api/v1/principals" ] (log h);
  let page = html h in
  Alcotest.(check int) "none yet" 1 (count page "No repository.");
  Alcotest.(check int) "admin: the form" 1 (count page "repository-form");
  Alcotest.(check int) "nothing to remove" 0 (count page "remove-repository");
  Alcotest.(check int) "the artifact limit shown (the default)" 1 (count page "At most 1000 a task");
  let msg x = send h (App.Settings_msg x) in
  let st () = match h.model.settings with Some s -> s | None -> Alcotest.fail "no settings" in
  h.log <- [];
  msg Settings.Save;
  Alcotest.(check (option string)) "url required" (Some "A URL is required.") (st ()).error;
  msg (Settings.Set_url "not a url");
  msg Settings.Save;
  settle h;
  Alcotest.(check (option string)) "the server's error" (Some "invalid repository url not a url") (st ()).error;
  msg (Settings.Set_url " git@example.com:o/r.git ");
  msg (Settings.Set_branch "");
  msg Settings.Save;
  settle h;
  Alcotest.check strings "requests"
    [
      {|PATCH /api/v1/projects/demo {"repository":{"kind":"git","url":"not a url","branch":"main"}}|};
      {|PATCH /api/v1/projects/demo {"repository":{"kind":"git","url":"git@example.com:o/r.git","branch":"main"}}|};
    ]
    (log h);
  let page = html h in
  Alcotest.(check int) "shown" 1 (count page "<code>git@example.com:o/r.git</code>");
  Alcotest.(check int) "saved" 1 (count page "Saved.");
  Alcotest.(check int) "removable" 1 (count page "remove-repository");
  (* A revision while typing: refetched, the typing kept. *)
  msg (Settings.Set_branch "dev");
  h.log <- [];
  send h (App.Route_changed (Route.Settings "demo"));
  settle h;
  Alcotest.check strings "refetched" [ "GET /api/v1/projects/demo?warnings=true"; "GET /api/v1/projects/demo/members"; "GET /api/v1/principals" ] (List.filter (fun l -> not (String.starts_with ~prefix:"remember" l)) (log h));
  Alcotest.(check string) "typing kept" "dev" (st ()).branch;
  msg Settings.Remove;
  settle h;
  Alcotest.(check int) "removed" 1 (count (html h) "No repository.");
  Alcotest.(check string) "form reset" "main" (st ()).branch;
  (* A viewer: read-only. *)
  send h (App.Route_changed (Route.Settings "other"));
  settle h;
  let page = html h in
  Alcotest.(check int) "no form" 0 (count page "repository-form");
  Alcotest.(check int) "read-only" 1 (count page "Only the project's admins can change it.")


(* The principals page: a server admin adds an agent with its sponsor,
   makes it a member of the current project and creates its token, shown
   once with its config file and copied; tokens listed by id and revoked;
   the server's errors as is. Without the admin role: no controls but
   one's own tokens. *)
let test_principals () =
  let principals =
    ref
      [
        {|{"handle":"ilias","kind":"human","display_name":"Ilias","disabled":false,"server_admin":true}|};
        {|{"handle":"agent-1","kind":"agent","display_name":"","sponsor":"ilias","disabled":false,"server_admin":false}|};
      ]
  in
  let tokens = ref [] in
  let server (r : Api.request) =
    match (r.meth, r.path, r.body) with
    | Api.GET, [ "principals" ], _ -> json 200 ("[" ^ String.concat "," !principals ^ "]")
    | Api.POST, [ "principals" ], Api.Json (`Assoc l) ->
        if List.assoc_opt "handle" l = Some (`String "agent-1") then
          json 409 {|{"error":{"code":"conflict","message":"principal exists","details":{"reason":"already_exists"}}}|}
        else
          let p =
            Printf.sprintf {|{"handle":%s,"kind":"agent","display_name":"","sponsor":"ilias","disabled":false,"server_admin":false}|}
              (Yojson.Safe.to_string (List.assoc "handle" l))
          in
          principals := !principals @ [ p ];
          json 201 p
    | Api.PUT, [ "projects"; "demo"; "members"; _ ], _ -> json 200 {|{"handle":"bot","role":"member"}|}
    | Api.GET, [ "principals"; _; "tokens" ], _ ->
        (* t1 restricted (wq8n4gkc): its restriction is listed with it. *)
        json 200
          ("["
          ^ String.concat ","
              (List.map
                 (fun id ->
                   Printf.sprintf {|{"id":"%s","name":"","created_at":"2026-11-21T10:00:00Z"%s}|} id
                     (if id = "t1" then {|,"projects":["demo"],"role_cap":"member"|} else ""))
                 !tokens)
          ^ "]")
    | Api.POST, [ "principals"; _; "tokens" ], _ ->
        tokens := !tokens @ [ "t1" ];
        json 201 {|{"id":"t1","token":"SECRET-1"}|}
    | Api.DELETE, [ "principals"; _; "tokens"; id ], _ ->
        tokens := List.filter (( <> ) id) !tokens;
        json 204 ""
    | _ -> server r
  in
  let h = start ~hash:"#/p/demo" server in
  settle h;
  Alcotest.(check int) "one Agents entry in the header" 0 (count (html h) {|href="#/agents/principals"|});
  send h (App.Route_changed Route.Principals);
  settle h;
  let page = html h in
  Alcotest.(check int) "listed" 2 (count page {|class="principal"|});
  Alcotest.(check int) "sponsor shown" 1 (count page "sponsored by ilias");
  let msg x = send h (App.Principals_msg x) in
  let pp () = match h.model.principals with Some p -> p | None -> Alcotest.fail "no page" in
  msg Principals.Open_add;
  Alcotest.(check int) "form" 1 (count (html h) "add-principal");
  Alcotest.(check int) "sponsor: the humans" 1 (count (html h) {|<option value="ilias" selected|});
  msg Principals.Add;
  Alcotest.(check (option string)) "handle required" (Some "A handle is required.") (pp ()).error;
  msg (Principals.Set (Handle, "agent-1"));
  msg Principals.Add;
  settle h;
  Alcotest.(check (option string)) "the server's error" (Some "principal exists (reason: already_exists)") (pp ()).error;
  h.log <- [];
  msg (Principals.Set (Handle, "bot"));
  msg Principals.Add;
  settle h;
  Alcotest.check strings "added"
    [ {|POST /api/v1/principals {"handle":"bot","kind":"agent","sponsor":"ilias"}|}; "GET /api/v1/principals" ]
    (log h);
  Alcotest.(check int) "next steps" 1 (count (html h) "bot is added.");
  let bot = Result.get_ok (Handle.of_string "bot") in
  h.log <- [];
  msg (Principals.Create_token bot);
  settle h;
  Alcotest.check strings "requests"
    [
      "POST /api/v1/principals/bot/tokens {}";
      "GET /api/v1/principals/bot/tokens";
    ]
    (log h);
  let cfg = "server = \"http://coalesce.test\"\ntoken = \"SECRET-1\"\nproject = \"demo\"\n" in
  let page = html h in
  Alcotest.(check int) "shown once" 1 (count page "SECRET-1");
  Alcotest.(check int) "as a config" 1 (count page "class=\"config\">server = ");
  Alcotest.(check int) "listed by id" 1 (count page "<code>t1</code>");
  Alcotest.(check int) "with its restriction" 1 (count page "restricted to projects demo, at most member");
  h.log <- [];
  msg (Principals.Copy cfg);
  Alcotest.check strings "copied" [ "copy " ^ cfg ] (log h);
  (* The config's project: chosen from a list; without one, a commented
     line says to set it (the MCP server needs it). *)
  Alcotest.(check int) "a project list" 1 (count (html h) "config-project-select");
  msg (Principals.Set_config_project "other");
  Alcotest.(check int) "another project" 1 (count (html h) "project = \"other\"");
  msg (Principals.Set_config_project "");
  Alcotest.(check int) "none: said, commented" 1 (count (html h) "# project = ");
  msg Principals.Dismiss_secret;
  Alcotest.(check int) "never again" 0 (count (html h) "SECRET-1");
  msg (Principals.Revoke (bot, "t1"));
  settle h;
  Alcotest.(check int) "revoked" 1 (count (html h) "No token.");
  (* Not a server admin: no add button, tokens only for oneself. *)
  let h = start ~hash:"#/principals" (fun r ->
    match (r.meth, r.path) with
    | Api.GET, [ "whoami" ] -> json 200 {|{"handle":"agent-1","kind":"agent","display_name":"","sponsor":"ilias","disabled":false,"server_admin":false}|}
    | _ -> server r) in
  settle h;
  let page = html h in
  Alcotest.(check int) "no add" 0 (count page "open-add");
  Alcotest.(check int) "own tokens only" 1 (count page "show-tokens")


(* Siblings follow the dependencies (nsmpa851): the server's order
   (priority, then id) unless a task in one sibling's subtree depends on
   a task in another's; nested dependencies order the siblings that
   contain them; a cycle keeps the server's order. *)
let test_tree_topological () =
  let mk ?parent ?(deps = []) i =
    match sample_obj "pppp0000" with
    | `Assoc l ->
        `Assoc
          (List.map
             (function
               | "id", _ -> ("id", `String i)
               | "title", _ -> ("title", `String ("T" ^ i))
               | "depends_on", _ -> ("depends_on", `List (List.map (fun d -> `String d) deps))
               | "effective_status", _ -> ("effective_status", `String "todo")
               | x -> x)
             (List.filter (fun (k, _) -> k <> "parent") l)
          @ match parent with Some p -> [ ("parent", `String p) ] | None -> [])
    | j -> j
  in
  let order tasks =
    let views = List.map (fun j -> Result.get_ok (J.decode V1.Task_view.of_json (Yojson.Safe.to_string j))) tasks in
    let t = Tree.init ~project:"demo" views in
    List.map (fun (r : Tree.row) -> Id.to_string r.view.task.id) t.rows
  in
  (* Server order a, b, c; c must come before a. *)
  Alcotest.(check (list string)) "roots" [ "bbbb0002"; "cccc0003"; "aaaa0001" ]
    (order [ mk ~deps:[ "cccc0003" ] "aaaa0001"; mk "bbbb0002"; mk "cccc0003" ]);
  Alcotest.(check (list string)) "untouched without dependencies" [ "aaaa0001"; "bbbb0002"; "cccc0003" ]
    (order [ mk "aaaa0001"; mk "bbbb0002"; mk "cccc0003" ]);
  (* A child of p depends on a child of q: q before p; inside p, its
     children keep their order. *)
  Alcotest.(check (list string)) "nested"
    [ "qqqq0002"; "qqqq0012"; "pppp0001"; "pppp0011"; "pppp0021" ]
    (order
       [
         mk "pppp0001"; mk ~parent:"pppp0001" ~deps:[ "qqqq0012" ] "pppp0011"; mk ~parent:"pppp0001" "pppp0021";
         mk "qqqq0002"; mk ~parent:"qqqq0002" "qqqq0012";
       ]);
  (* Within one parent: a dependency between siblings' subtrees. *)
  Alcotest.(check (list string)) "siblings"
    [ "pppp0000"; "bbbb0002"; "cccc0003"; "aaaa0001" ]
    (order [ mk "pppp0000"; mk ~parent:"pppp0000" ~deps:[ "cccc0003" ] "aaaa0001"; mk ~parent:"pppp0000" "bbbb0002"; mk ~parent:"pppp0000" "cccc0003" ]);
  (* A chain c <- b <- a. *)
  Alcotest.(check (list string)) "chain" [ "cccc0003"; "bbbb0002"; "aaaa0001" ]
    (order [ mk ~deps:[ "bbbb0002" ] "aaaa0001"; mk ~deps:[ "cccc0003" ] "bbbb0002"; mk "cccc0003" ]);
  Alcotest.(check (list string)) "cycle: the server's order" [ "aaaa0001"; "bbbb0002" ]
    (order [ mk ~deps:[ "bbbb0002" ] "aaaa0001"; mk ~deps:[ "aaaa0001" ] "bbbb0002" ])


(* The Agents area's Profiles tab (§9.2, Profiles): listed with who uses
   them; a server admin creates one (checked first), edits it and cannot
   delete one in use; an agent's profile is chosen when adding it and
   changed on its row. *)
let test_profiles_tab () =
  let profiles = ref [ {|{"name":"dev","runtime":"sandbox","agent":"claude","image":"img","permissions":"auto","egress_allow":[],"open_egress":false}|} ] in
  let principals =
    ref
      [
        {|{"handle":"ilias","kind":"human","display_name":"Ilias","disabled":false,"server_admin":true}|};
        {|{"handle":"agent-1","kind":"agent","display_name":"","sponsor":"ilias","disabled":false,"server_admin":false,"profile":"dev"}|};
      ]
  in
  let server (r : Api.request) =
    match (r.meth, r.path, r.body) with
    | Api.GET, [ "profiles" ], _ -> json 200 ("[" ^ String.concat "," !profiles ^ "]")
    | Api.GET, [ "principals" ], _ -> json 200 ("[" ^ String.concat "," !principals ^ "]")
    | Api.PUT, [ "profiles"; _ ], Api.Json j ->
        profiles := !profiles @ [ Yojson.Safe.to_string j ];
        json 201 (Yojson.Safe.to_string j)
    | Api.DELETE, [ "profiles"; "dev" ], _ ->
        json 409 {|{"error":{"code":"conflict","message":"the profile is in use by agent-1","details":{"reason":"in_use"}}}|}
    | Api.GET, [ "presence" ], _ ->
        json 200
          {|[{"handle":"agent-1","online":true,"host":"box","since":"2026-11-22T10:00:00Z","last_seen":"2026-11-22T10:00:00Z","offers":{"image":"localhost/abscind-agent-claude:latest","images":["localhost/abscind-agent-claude:latest","localhost/abscind-coalesce-dev:latest"],"agents":[{"name":"claude","models":[{"id":"default","name":"Default"},{"id":"opus","name":"Opus"},{"id":"claude-sonnet-5-5","name":"Claude Sonnet 5.5"}],"default_model":"default","models_source":"api","injectable":["CLAUDE_CODE_OAUTH_TOKEN"]},{"name":"mock","injectable":[]}]}}]|}
    | Api.PATCH, [ "principals"; "agent-1" ], Api.Json (`Assoc [ ("profile", `String p) ]) ->
        json 200 (Printf.sprintf {|{"handle":"agent-1","kind":"agent","display_name":"","sponsor":"ilias","disabled":false,"server_admin":false,"profile":"%s"}|} p)
    | _ -> server r
  in
  let h = start ~hash:"#/agents/profiles" server in
  settle h;
  let page = html h in
  Alcotest.(check int) "the tabs" 1 (count page "agents-tabs");
  Alcotest.(check int) "listed" 1 (count page {|class="profile"|});
  Alcotest.(check int) "who uses it" 1 (count page "Used by agent-1.");
  Alcotest.(check int) "in use: not deletable" 1 (count page {|class="link delete-profile" disabled|});
  let msg x = send h (App.Profiles_msg x) in
  let pf () = match h.model.profiles with Some p -> p | None -> Alcotest.fail "no tab" in
  msg Profiles.New;
  msg (Profiles.Set (Name, "Bad Name"));
  msg Profiles.Save;
  Alcotest.(check bool) "checked before sending" true ((pf ()).error <> None);
  (* The control planes' offers (presence): lists, not free text. *)
  let page = html h in
  Alcotest.(check int) "agent kinds offered" 1 (count page ">mock</option>");
  Alcotest.(check int) "images offered, the default named" 1 (count page "(the control plane's: localhost/abscind-agent-claude:latest)");
  Alcotest.(check int) "the agent's models" 1 (count page ">Claude Sonnet 5.5</option>");
  (* Where a policy is chosen, what it is worth (dcx2smsd). *)
  Alcotest.(check int) "permissions: a courtesy, said" 1 (count page "Permission questions are a courtesy, not a boundary");
  (* Refused in the form, by the same check (csdm1w1t): nothing sent. *)
  msg (Profiles.Set (Name, "strict"));
  msg (Profiles.Set (Image, "has a space"));
  h.log <- [];
  msg Profiles.Save;
  Alcotest.(check bool) "an image with a space: refused, said" true
    (match (pf ()).error with Some e -> count e "image" > 0 | None -> false);
  Alcotest.check strings "nothing sent" [] (log h);
  msg (Profiles.Set (Image, ""));
  msg (Profiles.Set (Model, "opus"));
  msg (Profiles.Set (Permissions, "ask"));
  msg (Profiles.Set (Egress_allow, "opam.ocaml.org\n\n*.github.com"));
  h.log <- [];
  msg Profiles.Save;
  settle h;
  Alcotest.(check bool) "sent whole" true
    (List.mem
       {|PUT /api/v1/profiles/strict {"name":"strict","runtime":"sandbox","agent":"claude","permissions":"ask","egress_allow":["opam.ocaml.org","*.github.com"],"open_egress":false,"model":"opus"}|}
       (log h));
  Alcotest.(check int) "two now" 2 (count (html h) {|class="profile"|});
  msg (Profiles.Delete "dev");
  settle h;
  Alcotest.(check (option string)) "in use: the server says" (Some "the profile is in use by agent-1 (reason: in_use)") (pf ()).error;
  (* An agent's profile, on its row. *)
  send h (App.Route_changed Route.Principals);
  settle h;
  Alcotest.(check int) "a select on the agent's row" 1 (count (html h) "set-profile");
  h.log <- [];
  send h (App.Principals_msg (Principals.Set_profile (Result.get_ok (Handle.of_string "agent-1"), "strict")));
  settle h;
  Alcotest.(check bool) "changed" true (List.mem {|PATCH /api/v1/principals/agent-1 {"profile":"strict"}|} (log h))


(* Members and projects (z267wd62): a project admin adds a principal with a
   role, changes a role and removes a member on the settings page; a
   server admin creates a project (its id checked first) and lands in its
   tree; the Principals tab shows each principal's projects, editable where
   the caller is admin; a revision of an unknown project refetches the
   project list. *)
(* A project admin who is not a server admin, opening the settings by
   their URL (before the project list came): the member controls all the
   same (84jyqfmf §5). *)
let test_members_deep_link () =
  let srv (r : Api.request) =
    match (r.meth, r.path) with
    | Api.GET, [ "whoami" ] ->
        json 200 {|{"handle":"ilias","kind":"human","display_name":"Ilias","disabled":false,"server_admin":false}|}
    | Api.GET, [ "projects"; "demo" ] -> json 200 {|{"id":"demo","name":"Demo","role":"admin","problems":[]}|}
    | Api.GET, [ "projects"; "demo"; "members" ] -> json 200 {|[{"handle":"ilias","role":"admin"},{"handle":"agent-1","role":"member"}]|}
    | Api.GET, [ "principals" ] -> json 200 "[]"
    | _ -> server r
  in
  let h = start ~hash:"#/p/demo/settings" srv in
  settle h;
  Alcotest.(check int) "editable" 2 (count (html h) {|class="member-role"|})

(* Presence (84jyqfmf §5): one polling per session, whatever else fetches
   it; it stops at sign-out. A whoami that fails otherwise than 401 keeps
   the token. *)
let test_presence_polling () =
  let h = start ~hash:"#/p/demo" server in
  settle h;
  let ticks () = List.length (List.filter (fun (_, msg) -> match msg with App.Presence_tick _ -> true | _ -> false) h.timers) in
  Alcotest.(check int) "one polling" 1 (ticks ());
  (* The Principals tab fetches it too: no second polling. *)
  send h (App.Route_changed Route.Principals);
  settle h;
  Alcotest.(check int) "still one" 1 (ticks ());
  (* Its tick, fired: the next one, only. *)
  let fire () =
    let ts = h.timers in
    h.timers <- [];
    List.iter (fun (_, msg) -> send h msg) ts;
    settle h
  in
  fire ();
  Alcotest.(check int) "goes on" 1 (ticks ());
  send h App.Sign_out;
  h.log <- [];
  fire ();
  Alcotest.(check bool) "stopped at sign-out" false (List.mem "GET /api/v1/presence" h.log);
  Alcotest.(check int) "no more ticks" 0 (ticks ());
  (* A failing server at load: the token kept. *)
  let h = start (fun r -> match r.path with [ "whoami" ] -> json 503 {|{"error":{"code":"unavailable","message":"down"}}|} | _ -> server r) in
  settle h;
  Alcotest.(check (option string)) "token kept" (Some "tok") h.token

let test_members () =
  let members = ref [ ("ilias", "admin"); ("agent-1", "member") ] in
  let created = ref false in
  let members_json () =
    "[" ^ String.concat "," (List.map (fun (h, r) -> Printf.sprintf {|{"handle":"%s","role":"%s"}|} h r) !members) ^ "]"
  in
  let srv (r : Api.request) =
    match (r.meth, r.path, r.body) with
    | Api.GET, [ "projects"; "demo" ], _ -> json 200 {|{"id":"demo","name":"Demo","role":"admin","problems":[]}|}
    | Api.GET, [ "projects"; "demo"; "members" ], _ -> json 200 (members_json ())
    | Api.GET, [ "projects"; "other"; "members" ], _ -> json 200 "[]"
    | Api.GET, [ "principals" ], _ ->
        json 200
          {|[{"handle":"ilias","kind":"human","display_name":"","disabled":false,"server_admin":true},{"handle":"agent-1","kind":"agent","display_name":"","sponsor":"ilias","disabled":false,"server_admin":false},{"handle":"carol","kind":"human","display_name":"","disabled":false,"server_admin":false}]|}
    | Api.PUT, [ "projects"; "demo"; "members"; h ], Api.Json (`Assoc [ ("role", `String role) ]) ->
        members := (h, role) :: List.remove_assoc h !members;
        json 200 (Printf.sprintf {|{"handle":"%s","role":"%s"}|} h role)
    | Api.DELETE, [ "projects"; "demo"; "members"; h ], _ ->
        members := List.remove_assoc h !members;
        json 204 ""
    | Api.POST, [ "projects" ], Api.Json (`Assoc l) when List.assoc_opt "id" l = Some (`String "demo") ->
        json 409 {|{"error":{"code":"conflict","message":"project exists","details":{"reason":"already_exists"}}}|}
    | Api.POST, [ "projects" ], _ ->
        created := true;
        json 201 {|{"id":"shed","name":"Shed","role":"admin"}|}
    | Api.GET, [ "projects" ], _ when !created ->
        json 200 {|[{"id":"demo","name":"Demo","role":"admin"},{"id":"other","name":"Other","role":"viewer"},{"id":"shed","name":"Shed","role":"admin"}]|}
    | Api.GET, [ "projects"; "shed"; "tasks" ], _ -> json 200 "[]"
    | _ -> server r
  in
  let h = start ~hash:"#/p/demo/settings" srv in
  settle h;
  let page = html h in
  Alcotest.(check int) "members listed" 2 (count page {|class="member-row"|});
  Alcotest.(check int) "editable" 2 (count page {|class="member-role"|});
  Alcotest.(check int) "carol can be added" 1 (count page "carol (human)");
  let mb x = send h (App.Members_msg x) in
  mb (Members.Set_add_handle "carol");
  mb (Members.Set_add_role "viewer");
  h.log <- [];
  mb Members.Add;
  settle h;
  Alcotest.(check bool) "added" true (List.mem {|PUT /api/v1/projects/demo/members/carol {"role":"viewer"}|} (log h));
  Alcotest.(check int) "three now" 3 (count (html h) {|class="member-row"|});
  mb (Members.Set_role (Result.get_ok (Handle.of_string "carol"), "member"));
  settle h;
  Alcotest.(check (option string)) "role changed" (Some "member") (List.assoc_opt "carol" !members);
  mb (Members.Set_role (Result.get_ok (Handle.of_string "carol"), "remove"));
  (* Who takes carol's open tasks (SPEC §1.3): asked first. *)
  Alcotest.(check int) "asked who takes the tasks" 1 (count (html h) "leaving-prompt");
  mb Members.Leaving_confirm;
  settle h;
  Alcotest.(check int) "removed" 2 (count (html h) {|class="member-row"|});
  (* The Principals tab: each one's projects. *)
  send h (App.Route_changed Route.Principals);
  settle h;
  let page = html h in
  Alcotest.(check int) "ilias's and agent-1's project, editable" 2 (count page {|data-project="demo"|});
  Alcotest.(check int) "each: add to a project (a server admin administers \"other\" too)" 3 (count page {|class="add-to-project"|});
  Alcotest.(check int) "a Remove button per editable membership" 2 (count page "remove-membership");
  let carol = Result.get_ok (Handle.of_string "carol") in
  h.log <- [];
  send h (App.Principals_msg (Principals.Choose_add (carol, "demo", "viewer")));
  send h (App.Principals_msg (Principals.Add_to (carol, "demo", "viewer")));
  settle h;
  Alcotest.(check bool) "added from its row" true (List.mem {|PUT /api/v1/projects/demo/members/carol {"role":"viewer"}|} (log h));
  h.log <- [];
  send h (App.Principals_msg (Principals.Set_membership ("demo", carol, "remove")));
  settle h;
  (* Asked first who takes the open tasks (frpf4jfv), then sent. *)
  Alcotest.(check bool) "removing: asked first" false (List.mem "DELETE /api/v1/projects/demo/members/carol" (log h));
  send h (App.Principals_msg Principals.Leaving_confirm);
  settle h;
  Alcotest.(check bool) "removed from its row" true (List.mem "DELETE /api/v1/projects/demo/members/carol" (log h));
  (* Opened directly (a reload): the projects arrive after the tab opened,
     and their memberships are fetched then. *)
  let h2 = start ~hash:"#/agents/principals" srv in
  settle h2;
  Alcotest.(check int) "memberships after a reload" 2 (count (html h2) {|data-project="demo"|});
  (* A new project, from the list. *)
  send h (App.Route_changed Route.Home);
  settle h;
  send h (App.New_project `Open);
  send h (App.New_project (`Id "Bad Id"));
  send h (App.New_project `Submit);
  Alcotest.(check bool) "id checked first" true (match h.model.new_project with Some (_, _, Some _) -> true | _ -> false);
  send h (App.New_project (`Id "demo"));
  send h (App.New_project `Submit);
  settle h;
  Alcotest.(check bool) "the server's error" true
    (match h.model.new_project with Some (_, _, Some e) -> e = "project exists (reason: already_exists)" | _ -> false);
  send h (App.New_project (`Id "shed"));
  send h (App.New_project (`Name "Shed"));
  h.log <- [];
  send h (App.New_project `Submit);
  settle h;
  Alcotest.(check bool) "created, then its tree" true (List.mem "route #/p/shed" (log h));
  Alcotest.(check int) "in the selector" 1 (count (html h) {|<option value="shed"|})


let () =
  Alcotest.run "web"
    [
      ("basics", [ Alcotest.test_case "routes" `Quick test_routes; Alcotest.test_case "requests" `Quick test_requests ]);
      ( "tree",
        [
          Alcotest.test_case "default" `Quick test_tree_default;
          Alcotest.test_case "offline agents" `Quick test_tree_offline;
          Alcotest.test_case "agents page" `Quick test_agents;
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
      ( "task page",
        [
          Alcotest.test_case "resolution of ids" `Quick test_task_page_resolution;
          Alcotest.test_case "a failed refresh, said" `Quick test_task_page_stale;
          Alcotest.test_case "settings: two forms" `Quick test_settings_two_forms;
          Alcotest.test_case "selects after a refusal" `Quick test_selects_after_refusal;
          Alcotest.test_case "principals: leaving, asked" `Quick test_principals_leaving;
          Alcotest.test_case "live: a 401, told by sign-in" `Quick test_live_refused;
          Alcotest.test_case "a multi-line field, left alone" `Quick test_task_page_multi_line_field;
          Alcotest.test_case "live: a hello naming a new project" `Quick test_live_hello_unknown;
          Alcotest.test_case "live: the inbox's race" `Quick test_live_inbox_race;
          Alcotest.test_case "a token the browser will not keep" `Quick test_token_unkept;
          Alcotest.test_case "who may take a leaver's tasks: one rule" `Quick test_may_take_tasks;
        ] );
      ( "task page, more",
        [
          Alcotest.test_case "view" `Quick test_task_view;
          Alcotest.test_case "a late answer reaches only its page" `Quick test_late_answer;
          Alcotest.test_case "nor after a sign-out" `Quick test_late_answer_signed_out;
          Alcotest.test_case "an answer after coming back" `Quick test_answer_after_return;
          Alcotest.test_case "assign" `Quick test_task_assign;
          Alcotest.test_case "prerequisites" `Quick test_task_prereqs;
          Alcotest.test_case "every operation it offers" `Quick test_surface;
          Alcotest.test_case "new task" `Quick test_new_task;
          Alcotest.test_case "settings" `Quick test_settings;
          Alcotest.test_case "member controls on a deep link" `Quick test_members_deep_link;
          Alcotest.test_case "presence polling" `Quick test_presence_polling;
          Alcotest.test_case "agents by URL" `Quick test_agents_by_url;
          Alcotest.test_case "settings: an error cleared" `Quick test_settings_error_cleared;
          Alcotest.test_case "form: conflicts said" `Quick test_form_conflicts;
          Alcotest.test_case "login" `Quick test_app_login;
          Alcotest.test_case "tree: topological order" `Quick test_tree_topological;
          Alcotest.test_case "principals" `Quick test_principals;
          Alcotest.test_case "profiles tab" `Quick test_profiles_tab;
          Alcotest.test_case "members and projects" `Quick test_members;
          Alcotest.test_case "answer box" `Quick (test_answer_box ?ended:None); Alcotest.test_case "answer box, on a done task (dncsnw0y)" `Quick (test_answer_box ~ended:true);
          Alcotest.test_case "post and close" `Quick test_post_and_close;
          Alcotest.test_case "actions" `Quick test_task_actions;
          Alcotest.test_case "edit" `Quick test_task_edit;
          Alcotest.test_case "edit conflict" `Quick test_task_edit_conflict;
          Alcotest.test_case "operations" `Quick test_task_operations;
          Alcotest.test_case "a verdict names its round (4dpmaecz)" `Quick test_verdict_round;
          Alcotest.test_case "log and artifacts" `Quick test_task_log;
          Alcotest.test_case "mentions: the token, the members, the pick (e6mqzxka)" `Quick test_mentions;
          Alcotest.test_case "the composers' mention suggestions" `Quick test_composer_mentions;
        ] );
      ( "live",
        [
          Alcotest.test_case "refetch" `Quick test_live_refetch;
          Alcotest.test_case "waiting" `Quick test_waiting;
          Alcotest.test_case "reconnect" `Quick test_live_reconnect;
          Alcotest.test_case "inbox" `Quick test_inbox;
          Alcotest.test_case "ready" `Quick test_ready;
          Alcotest.test_case "task ids link" `Quick test_linkify;
          Alcotest.test_case "markdown" `Quick test_markdown;
          Alcotest.test_case "untrusted titles" `Quick test_untrusted_titles;
          Alcotest.test_case "a long timeline" `Quick test_long_timeline;
        ] );
    ]
