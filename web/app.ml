(* The web UI (SPEC §10.2): one Elm-style application on ocaml-vdom.

   Pure: no DOM access. [update] returns commands (api.ml: HTTP requests,
   effects.ml: storage, navigation, timers and the live stream) that
   main.ml performs in the browser; the native tests (test/web) answer them
   with canned responses.

   Live updates: once signed in, the app keeps GET /api/v1/events open
   (all the caller's projects). Notifications go to the inbox; a revision
   of the project on screen refetches what the current view shows (once
   per burst of revisions). On reconnection, the heads in [hello] tell
   which projects changed meanwhile, and the inbox is refetched. The
   stream reconnects with exponential backoff. *)

open Coalesce_core
open Coalesce_api

type auth =
  | No_token of { input : string; error : string option }
      (** Temporary sign-in: paste an API token (until web sessions exist, SPEC §1.2). *)
  | Checking  (** GET /whoami in flight *)
  | Signed_in of V1.Principal.t

type 'a remote = Loading | Loaded of 'a | Failed of string

type live =
  | Off
  | Connecting
  | Connected
  | Waiting of int  (** reconnecting after this many milliseconds *)

type model = {
  auth : auth;
  route : Route.t;
  projects : Api.project list remote;
  last_project : string option;  (** remembered by the browser *)
  tree : Tree.t remote;  (** of [tree_project] *)
  tree_project : string option;
  task_page : Task_page.t option;
  new_task : New_task.t option;
  settings : Settings.t option;
  principals : Principals.t option;
  origin : string;  (** the server's URL *)
  ready : Ready.t remote;
  ready_key : (string * bool) option;  (** project, everyone's *)
  ready_all : bool;  (** the scope chosen last *)
  inbox : V1.Notification.t list;
  waiting : Waiting.t;  (** questions waiting on the caller, per project *)
  agents : Agents.t;  (** the agents page's data *)
  presence : V1.Presence.t list;  (** §9.2 *)
  inbox_error : string option;
  live : live;
  live_failures : int;  (** consecutive failed connections *)
  heads : (string * string) list;  (** last revision seen, per project *)
  stale : string list;  (** projects with revisions not refetched yet *)
  refetch_scheduled : bool;
  offline : Handle.Set.t;  (** agents whose host is not running (§9.2, presence) *)
}

type msg =
  | Route_changed of Route.t  (** the URL fragment changed *)
  | Token_input of string
  | Token_submit
  | Sign_out
  | Response of Api.response * (Api.response -> msg)
  | Got_whoami of (V1.Principal.t, Api.error) result
  | Got_projects of (Api.project list, Api.error) result
  | Got_tasks of string * (V1.Task_view.t list, Api.error) result
  | Got_ready of (string * bool) * (V1.Task_view.t list, Api.error) result
  | Got_inbox of (V1.Notification.t list, Api.error) result
  | Presence_tick  (** look at who is online, every 30 s *)
  | Got_presence of (V1.Presence.t list, Api.error) result
  | Got_waiting of string * (V1.Task_view.t list, Api.error) result
  | Got_principals of (V1.Principal.t list, Api.error) result
  | Got_agent_tasks of string * (V1.Task_view.t list, Api.error) result
  | Acked of string list option * (unit, Api.error) result  (** None: all *)
  | Select_project of string
  | Reload
  | Ready_scope of bool
  | Tree_msg of Tree.msg
  | Task_msg of Task_page.msg
  | New_task_msg of New_task.msg
  | Settings_msg of Settings.msg
  | Principals_msg of Principals.msg
  | Inbox_msg of Inbox.msg
  | Live_event of V1.Live.t
  | Live_closed of Api.response
  | Live_reconnect
  | Live_refetch

type flags = {
  has_token : bool;  (** a token is stored in the browser *)
  last_project : string option;
  hash : string;  (** the URL fragment at startup *)
  origin : string;  (** the page's origin: the server's URL *)
}

(* Every response goes through [Response], so that a 401 anywhere signs
   out in one place. *)
let http req k = Api.Http (req, fun r -> Response (r, k))

(* Commands of a sub-page, as commands of the application. *)
let lift f cmds =
  List.map
    (function
      | Api.Http (req, k) -> http req (fun r -> f (k r))
      | Api.Download (req, name, k) -> Api.Download (req, name, fun r -> Response (r, fun r -> f (k r)))
      | Effects.Copy s -> Effects.Copy s
      | _ -> invalid_arg "App.lift: unknown command")
    cmds

let batch = function [] -> Vdom.Cmd.batch [] | [ c ] -> c | l -> Vdom.Cmd.batch l

(* ---------- Loading what the route needs ---------- *)

let tasks_decoder = J.get_list V1.Task_view.of_json
let fetch_tasks p = http (Api.tasks p) (fun r -> Got_tasks (p, Api.decode tasks_decoder r))

let fetch_ready ~me p all =
  http (Api.tasks ~query:(Ready.query ~me ~all) p) (fun r -> Got_ready ((p, all), Api.decode tasks_decoder r))

let fetch_principals = http (Api.get [ "principals" ]) (fun r -> Got_principals (Api.decode (J.get_list V1.Principal.of_json) r))
let fetch_agent_tasks p = http (Api.tasks p) (fun r -> Got_agent_tasks (p, Api.decode tasks_decoder r))

let fetch_waiting ~me p =
  http (Api.tasks ~query:(Waiting.query ~me) p) (fun r -> Got_waiting (p, Api.decode tasks_decoder r))

let fetch_inbox = http (Api.get [ "inbox" ]) (fun r -> Got_inbox (Api.decode (J.get_list V1.Notification.of_json) r))
let fetch_presence = http (Api.get [ "presence" ]) (fun r -> Got_presence (Api.decode (J.get_list V1.Presence.of_json) r))

let remember (m : model) p =
  if m.last_project = Some p then (m, []) else ({ m with last_project = Some p }, [ Effects.Remember_project p ])

(* The data the current route shows: fetch it, keeping what is on screen
   while it reloads. *)
let load m =
  match m.auth with
  | No_token _ | Checking -> (m, [])
  | Signed_in me -> (
      match m.route with
      | Route.Home -> (
          match m.projects with
          | Loaded (p :: _ as ps) ->
              let p =
                match m.last_project with
                | Some l when List.exists (fun (q : Api.project) -> q.id = l) ps -> l
                | _ -> p.id
              in
              (m, [ Effects.Set_route (Route.Tree p) ])
          | Loaded [] | Loading | Failed _ -> (m, []))
      | Route.Tree p -> (
          let m, r = remember m p in
          match m.tree with
          | Loaded _ when m.tree_project = Some p -> (m, fetch_tasks p :: r)
          | Loading when m.tree_project = Some p -> (m, r)
          | _ -> ({ m with tree = Loading; tree_project = Some p }, fetch_tasks p :: r))
      | Route.Task (p, id) -> (
          let m, r = remember m p in
          match m.task_page with
          | Some tp when tp.project = p && Id.equal tp.id id ->
              let tp, cmds = Task_page.update tp Task_page.Refresh in
              ({ m with task_page = Some tp }, lift (fun x -> Task_msg x) cmds @ r)
          | _ ->
              let tp, cmds = Task_page.init ~project:p id in
              ({ m with task_page = Some (Task_page.set_offline tp m.offline) }, lift (fun x -> Task_msg x) cmds @ r))
      | Route.New_task (p, parent) -> (
          let m, r = remember m p in
          match m.new_task with
          | Some nt when nt.project = p && Option.equal Id.equal nt.parent parent && nt.created = None -> (m, r)
          | _ ->
              let nt, cmds = New_task.init ~project:p parent in
              ({ m with new_task = Some nt }, lift (fun x -> New_task_msg x) cmds @ r))
      | Route.Settings p -> (
          let m, r = remember m p in
          match m.settings with
          | Some s when s.project = p ->
              let s, cmds = Settings.update s Settings.Refresh in
              ({ m with settings = Some s }, lift (fun x -> Settings_msg x) cmds @ r)
          | _ ->
              let s, cmds = Settings.init ~project:p in
              ({ m with settings = Some s }, lift (fun x -> Settings_msg x) cmds @ r))
      | Route.Ready p ->
          let m, r = remember m p in
          let key = (p, m.ready_all) in
          let m = if m.ready_key = Some key then m else { m with ready = Loading; ready_key = Some key } in
          (m, fetch_ready ~me:me.handle p m.ready_all :: r)
      | Route.Inbox -> (m, [ fetch_inbox ])
      | Route.Waiting -> (
          match m.projects with
          | Loaded ps -> (m, List.map (fun (p : Api.project) -> fetch_waiting ~me:me.handle p.id) ps)
          | Loading | Failed _ -> (m, []))
      | Route.Agents -> (
          (* Every project's tasks, the principals and who is online. *)
          match m.projects with
          | Loaded ps -> (m, fetch_principals :: fetch_presence :: List.map (fun (p : Api.project) -> fetch_agent_tasks p.id) ps)
          | Loading | Failed _ -> (m, [ fetch_principals; fetch_presence ]))
      | Route.Principals -> (
          match m.principals with
          | Some pp when Handle.equal pp.me.handle me.handle ->
              let pp, cmds = Principals.update pp Principals.Refresh in
              ({ m with principals = Some pp }, lift (fun x -> Principals_msg x) cmds)
          | _ ->
              let project =
                match (m.last_project, m.projects) with
                | Some p, Loaded ps -> Option.map (fun (q : Api.project) -> (q.id, q.role)) (List.find_opt (fun (q : Api.project) -> q.id = p) ps)
                | _ -> None
              in
              let pp, cmds = Principals.init ~me ~origin:m.origin ~project in
              ({ m with principals = Some pp }, lift (fun x -> Principals_msg x) cmds @ [ fetch_presence ]))
      | Route.Unknown _ -> (m, []))

let init flags =
  let m =
    {
      auth = (if flags.has_token then Checking else No_token { input = ""; error = None });
      route = Route.of_hash flags.hash;
      projects = Loading;
      last_project = flags.last_project;
      tree = Loading;
      tree_project = None;
      task_page = None;
      new_task = None;
      settings = None;
      principals = None;
      origin = flags.origin;
      ready = Loading;
      ready_key = None;
      ready_all = false;
      inbox = [];
      waiting = Waiting.empty;
      agents = Agents.empty;
      presence = [];
      inbox_error = None;
      live = Off;
      live_failures = 0;
      heads = [];
      stale = [];
      refetch_scheduled = false;
      offline = Handle.Set.empty;
    }
  in
  let cmds =
    if flags.has_token then [ http Api.whoami (fun r -> Got_whoami (Api.decode V1.Principal.of_json r)) ] else []
  in
  (m, batch cmds)

let sign_out ?error (m : model) =
  let m0, _ = init { has_token = false; last_project = m.last_project; hash = Route.to_hash m.route; origin = m.origin } in
  ( { m0 with auth = No_token { input = ""; error } },
    [ Effects.Save_token None ] @ if m.live = Off then [] else [ Effects.Live_close ] )

(* ---------- Live updates ---------- *)

let live_open = Effects.Live_open { on_event = (fun e -> Live_event e); on_closed = (fun r -> Live_closed r) }

(** Reconnection delay after [n] consecutive failures: 1 s, doubling, at
    most 30 s. *)
let backoff n = min 30_000 (1000 * (1 lsl min 5 (max 0 (n - 1))))

let refetch_delay = 200

let mark_stale m projects =
  let stale = List.sort_uniq compare (projects @ m.stale) in
  if m.refetch_scheduled || projects = [] then ({ m with stale }, [])
  else ({ m with stale; refetch_scheduled = true }, [ Effects.After (refetch_delay, Live_refetch) ])

let set_head m (project, revision) = { m with heads = (project, revision) :: List.remove_assoc project m.heads }

let live_event m = function
  | V1.Live.Hello heads ->
      (* After a reconnection: refetch what changed while disconnected. *)
      let changed =
        List.filter_map
          (fun (h : V1.Live.head) ->
            match List.assoc_opt h.project m.heads with Some r when r <> h.revision -> Some h.project | _ -> None)
          heads
      in
      let m = List.fold_left (fun m (h : V1.Live.head) -> set_head m (h.project, h.revision)) m heads in
      let m, cmds = mark_stale { m with live = Connected; live_failures = 0 } changed in
      (m, fetch_inbox :: cmds)
  | V1.Live.Revision r -> mark_stale (set_head m (r.project, r.revision)) [ r.project ]
  | V1.Live.Notification n -> ({ m with inbox = Inbox.add m.inbox n }, [])
  | V1.Live.Unknown _ -> (m, [])

(* ---------- Update ---------- *)

let rec update m msg =
  let m, cmds = update_list m msg in
  (m, batch cmds)

and update_list m = function
  | Response (r, _) when r.status = 401 ->
      sign_out m ~error:"The server rejected the token (unknown, expired or revoked). Paste a valid one."
  | Response (r, k) -> update_list m (k r)
  | Route_changed route -> load { m with route }
  | Token_input input -> (
      match m.auth with No_token t -> ({ m with auth = No_token { t with input } }, []) | _ -> (m, []))
  | Token_submit -> (
      match m.auth with
      | No_token { input; _ } when String.trim input <> "" ->
          ( { m with auth = Checking },
            [
              Effects.Save_token (Some (String.trim input));
              http Api.whoami (fun r -> Got_whoami (Api.decode V1.Principal.of_json r));
            ] )
      | _ -> (m, []))
  | Sign_out -> sign_out m
  | Got_whoami (Ok p) ->
      let m, cmds = load { m with auth = Signed_in p; live = Connecting } in
      ( m,
        (http Api.projects (fun r -> Got_projects (Api.decode (J.get_list Api.project_of_json) r)) :: cmds)
        @ [ live_open; fetch_presence ] )
  | Got_whoami (Error e) -> sign_out m ~error:(Api.describe e)
  | Got_projects (Ok ps) ->
      (* The home route waits for the projects (to pick one); the waiting
         count needs every project. *)
      let m = { m with projects = Loaded ps } in
      let waiting =
        match m.auth with
        | Signed_in me -> List.map (fun (p : Api.project) -> fetch_waiting ~me:me.handle p.id) ps
        | _ -> []
      in
      if m.route = Route.Home then
        let m, cmds = load m in
        (m, cmds @ waiting)
      else (m, waiting)
  | Got_projects (Error e) -> ({ m with projects = Failed (Api.describe e) }, [])
  | Got_tasks (p, result) when m.tree_project = Some p -> (
      match (result, m.tree) with
      | Ok tasks, Loaded t -> ({ m with tree = Loaded (Tree.set_tasks t tasks) }, [])
      | Ok tasks, _ -> ({ m with tree = Loaded (Tree.init ~offline:m.offline ~project:p tasks) }, [])
      | Error e, _ -> ({ m with tree = Failed (Api.describe e) }, []))
  | Got_tasks _ -> (m, [])
  | Got_ready (key, result) when m.ready_key = Some key -> (
      let p, all = key in
      match (result, m.ready) with
      | Ok tasks, Loaded r -> ({ m with ready = Loaded (Ready.set r tasks) }, [])
      | Ok tasks, _ -> ({ m with ready = Loaded (Ready.init ~project:p ~all tasks) }, [])
      | Error e, _ -> ({ m with ready = Failed (Api.describe e) }, []))
  | Got_ready _ -> (m, [])
  | Got_inbox (Ok l) -> ({ m with inbox = Inbox.merge m.inbox l; inbox_error = None }, [])
  | Presence_tick -> (m, [ fetch_presence ])
  | Got_presence r ->
      let m =
        match r with
        | Ok l ->
            let offline =
              Handle.Set.of_list (List.filter_map (fun (p : V1.Presence.t) -> if p.online then None else Some p.handle) l)
            in
            {
              m with
              presence = l;
              offline;
              tree = (match m.tree with Loaded t -> Loaded (Tree.set_offline t offline) | x -> x);
              task_page = Option.map (fun p -> Task_page.set_offline p offline) m.task_page;
            }
        | Error _ -> m
      in
      (m, [ Effects.After (30_000, Presence_tick) ])
  | Got_inbox (Error e) -> ({ m with inbox_error = Some (Api.describe e) }, [])
  | Got_waiting (p, Ok l) -> ({ m with waiting = Waiting.set m.waiting p l }, [])
  | Got_principals (Ok l) -> ({ m with agents = Agents.set_principals m.agents l }, [])
  | Got_principals (Error _) -> (m, [])
  | Got_agent_tasks (p, Ok l) -> ({ m with agents = Agents.set_tasks m.agents p l }, [])
  | Got_agent_tasks (_, Error _) -> (m, [])
  | Got_waiting (_, Error _) -> (m, [])
  | Inbox_msg (Inbox.Ack ids) ->
      (m, [ http (Inbox.request_ack (Some ids)) (fun r -> Acked (Some ids, Result.map ignore (Api.decode (fun _ -> ()) r))) ])
  | Inbox_msg Inbox.Ack_all ->
      (m, [ http (Inbox.request_ack None) (fun r -> Acked (None, Result.map ignore (Api.decode (fun _ -> ()) r))) ])
  | Acked (Some ids, Ok ()) -> ({ m with inbox = Inbox.remove m.inbox ids; inbox_error = None }, [])
  | Acked (None, Ok ()) -> ({ m with inbox = []; inbox_error = None }, [])
  | Acked (_, Error e) -> ({ m with inbox_error = Some (Api.describe e) }, [])
  | Select_project p -> (
      match m.route with
      | Route.Ready _ -> (m, [ Effects.Set_route (Route.Ready p) ])
      | _ -> (m, [ Effects.Set_route (Route.Tree p) ]))
  | Reload -> load m
  | Ready_scope all -> load { m with ready_all = all }
  | Tree_msg tm -> (
      match m.tree with Loaded t -> ({ m with tree = Loaded (Tree.update t tm) }, []) | _ -> (m, []))
  | Task_msg tm -> (
      match m.task_page with
      | Some tp ->
          let tp, cmds = Task_page.update tp tm in
          ({ m with task_page = Some tp }, lift (fun x -> Task_msg x) cmds)
      | None -> (m, []))
  | New_task_msg x -> (
      match m.new_task with
      | Some nt -> (
          let nt, cmds = New_task.update nt x in
          let cmds = lift (fun x -> New_task_msg x) cmds in
          match nt.created with
          | Some id -> ({ m with new_task = None }, cmds @ [ Effects.Set_route (Route.Task (nt.project, id)) ])
          | None -> ({ m with new_task = Some nt }, cmds))
      | None -> (m, []))
  | Settings_msg x -> (
      match m.settings with
      | Some s ->
          let s, cmds = Settings.update s x in
          ({ m with settings = Some s }, lift (fun x -> Settings_msg x) cmds)
      | None -> (m, []))
  | Principals_msg x -> (
      match m.principals with
      | Some pp ->
          let pp, cmds = Principals.update pp x in
          ({ m with principals = Some pp }, lift (fun x -> Principals_msg x) cmds)
      | None -> (m, []))
  | Live_event e -> if m.live = Off then (m, []) else live_event m e
  | Live_closed r when r.status = 401 ->
      sign_out { m with live = Off } ~error:"The server rejected the token (unknown, expired or revoked). Paste a valid one."
  | Live_closed _ when m.live = Off -> (m, [])
  | Live_closed _ ->
      (* A stream that had connected starts over at 1 s. *)
      let failures = if m.live = Connected then 1 else m.live_failures + 1 in
      let delay = backoff failures in
      ({ m with live = Waiting delay; live_failures = failures }, [ Effects.After (delay, Live_reconnect) ])
  | Live_reconnect -> (
      match (m.auth, m.live) with Signed_in _, Waiting _ -> ({ m with live = Connecting }, [ live_open ]) | _ -> (m, []))
  | Live_refetch ->
      let m = { m with refetch_scheduled = false } in
      let shown = Route.project m.route in
      let stale = m.stale in
      let m = { m with stale = [] } in
      (* Any revision may ask or answer a question. *)
      let waiting =
        (match m.auth with Signed_in me -> List.map (fetch_waiting ~me:me.handle) stale | _ -> [])
        @ if m.route = Route.Agents then List.map fetch_agent_tasks stale else []
      in
      if (match shown with Some p -> List.mem p stale | None -> false) then
        let m, cmds = load m in
        (m, cmds @ waiting)
      else (m, waiting)

(* ---------- View ---------- *)

let token_screen input error =
  Vdom.div
    ~a:[ Vdom.class_ "token-screen" ]
    [
      Vdom.elt "h1" [ Vdom.text "coalesce" ];
      Vdom.elt "p"
        [
          Vdom.text
            "Paste an API token to sign in (create one with `coalesce token create`). The browser keeps it \
             in its local storage until you sign out.";
        ];
      Vdom.elt "form"
        ~a:[ Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Token_submit)) ]
        [
          Vdom.input
            ~a:
              [
                Vdom.class_ "token-input";
                Vdom.type_ "password";
                Vdom.attr "autocomplete" "off";
                Vdom.attr "placeholder" "API token";
                Vdom.value input;
                Vdom.oninput (fun s -> Token_input s);
                Vdom.autofocus;
              ]
            [];
          Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary" ] [ Vdom.text "Sign in" ];
        ];
      Common.error_line error;
    ]

let nav_link ~current ?(extra = []) route label =
  let cls = if Route.equal current route then "nav current" else "nav" in
  Common.link ~cls (Route.to_hash route) (Vdom.text label :: extra)

let live_indicator = function
  | Connected -> Vdom.txt_span ~a:[ Vdom.class_ "live on"; Vdom.attr "title" "Live updates are on" ] "● live"
  | Connecting -> Vdom.txt_span ~a:[ Vdom.class_ "live" ] "connecting…"
  | Waiting ms ->
      Vdom.txt_span
        ~a:[ Vdom.class_ "live"; Vdom.attr "title" "The live-updates stream is down" ]
        (Printf.sprintf "offline, retrying in %d s" ((ms + 999) / 1000))
  | Off -> Vdom.text ""

let header m (p : V1.Principal.t) =
  let project = match Route.project m.route with Some p -> Some p | None -> m.last_project in
  let unread = List.length m.inbox in
  let inbox_link =
    nav_link ~current:m.route
      ~extra:(if unread = 0 then [] else [ Vdom.text " "; Vdom.txt_span ~a:[ Vdom.class_ "count" ] (string_of_int unread) ])
      Route.Inbox "Inbox"
  in
  let waiting = Waiting.count m.waiting in
  let waiting_link =
    nav_link ~current:m.route
      ~extra:(if waiting = 0 then [] else [ Vdom.text " "; Vdom.txt_span ~a:[ Vdom.class_ "count waiting-count" ] (string_of_int waiting) ])
      Route.Waiting "Waiting"
  in
  let agents_link = nav_link ~current:m.route Route.Agents "Agents" in
  let principals_link = nav_link ~current:m.route Route.Principals "Principals" in
  Vdom.elt "header"
    [
      Common.link ~cls:"brand" "#/" [ Vdom.text "coalesce" ];
      (match m.projects with
      | Loaded ps ->
          Vdom.elt "select"
            ~a:[ Vdom.class_ "project"; Vdom.attr "aria-label" "Project"; Vdom.onchange (fun s -> Select_project s) ]
            ((match project with
             | Some id when List.exists (fun (q : Api.project) -> q.id = id) ps -> []
             | _ -> [ Vdom.elt "option" ~a:[ Vdom.value ""; Vdom.bool_prop "selected" true ] [ Vdom.text "Project…" ] ])
            @ List.map
                (fun (q : Api.project) ->
                  Vdom.elt "option"
                    ~a:[ Vdom.value q.id; Vdom.bool_prop "selected" (Some q.id = project) ]
                    [ Vdom.text q.name ])
                ps)
      | Loading | Failed _ -> Vdom.text "");
      Vdom.elt "nav"
        (match project with
        | Some proj ->
            [
              nav_link ~current:m.route (Route.Tree proj) "Tasks";
              nav_link ~current:m.route (Route.Ready proj) "Ready";
              nav_link ~current:m.route (Route.Settings proj) "Settings";
              waiting_link;
              inbox_link;
              agents_link;
              principals_link;
            ]
        | None -> [ waiting_link; inbox_link; agents_link; principals_link ]);
      live_indicator m.live;
      Vdom.elt "span" ~a:[ Vdom.class_ "me" ]
        [
          Vdom.text (Handle.to_string p.handle);
          Vdom.elt "button" ~a:[ Vdom.type_button; Vdom.class_ "link"; Vdom.onclick (fun _ -> Sign_out) ] [ Vdom.text "Sign out" ];
        ];
    ]

let loading = Vdom.elt "p" ~a:[ Vdom.class_ "loading" ] [ Vdom.text "Loading…" ]

let page m =
  match m.route with
  | Route.Home -> (
      match m.projects with
      | Loaded [] -> Vdom.elt "p" [ Vdom.text "You do not belong to any project yet." ]
      | Failed e -> Common.error_line (Some e)
      | Loaded _ | Loading -> loading)
  | Route.Tree p -> (
      match m.tree with
      | Loaded t when t.project = p ->
          Vdom.div
            [
              Vdom.elt "h2"
                [
                  Vdom.text "Tasks";
                  Vdom.elt "button"
                    ~a:[ Vdom.type_button; Vdom.class_ "reload"; Vdom.onclick (fun _ -> Reload) ]
                    [ Vdom.text "Reload" ];
                  Common.link ~cls:"button new-task-link" (Route.to_hash (Route.New_task (p, None))) [ Vdom.text "New task" ];
                ];
              Vdom.map (fun tm -> Tree_msg tm) (Tree.view t);
            ]
      | Failed e -> Common.error_line (Some e)
      | Loaded _ | Loading -> loading)
  | Route.Task (p, id) -> (
      match (m.task_page, m.auth) with
      | Some tp, Signed_in me when tp.project = p && Id.equal tp.id id ->
          Vdom.map (fun x -> Task_msg x) (Task_page.view ~me:me.handle tp)
      | _ -> loading)
  | Route.New_task (p, parent) -> (
      match (m.new_task, m.auth) with
      | Some nt, Signed_in me when nt.project = p && Option.equal Id.equal nt.parent parent ->
          Vdom.map (fun x -> New_task_msg x) (New_task.view ~me:me.handle nt)
      | _ -> loading)
  | Route.Ready p -> (
      match m.ready with
      | Loaded r when r.project = p ->
          Ready.view ~scope:(fun all -> Ready_scope all) ~on_row:(fun tm -> Tree_msg tm) r
      | Failed e -> Common.error_line (Some e)
      | Loaded _ | Loading -> loading)
  | Route.Principals -> (
      match m.principals with
      | Some pp -> Vdom.map (fun x -> Principals_msg x) (Principals.view ~presence:m.presence pp)
      | None -> loading)
  | Route.Settings p -> (
      match m.settings with
      | Some s when s.project = p -> Vdom.map (fun x -> Settings_msg x) (Settings.view s)
      | _ -> loading)
  | Route.Inbox -> Vdom.map (fun x -> Inbox_msg x) (Inbox.view ?error:m.inbox_error m.inbox)
  | Route.Waiting -> Waiting.view m.waiting
  | Route.Agents -> (
      match m.auth with Signed_in me -> Agents.view ~me:me.handle ~presence:m.presence m.agents | _ -> loading)
  | Route.Unknown h -> Vdom.elt "p" [ Vdom.text ("Unknown page " ^ h ^ ". "); Common.link "#/" [ Vdom.text "Home" ] ]

let view m =
  match m.auth with
  | No_token { input; error } -> token_screen input error
  | Checking -> Vdom.div ~a:[ Vdom.class_ "app" ] [ loading ]
  | Signed_in p -> Vdom.div ~a:[ Vdom.class_ "app" ] [ header m p; Vdom.elt "main" [ page m ] ]

let app flags = Vdom.app ~init:(init flags) ~update ~view ()
