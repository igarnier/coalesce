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
  | No_token of { handle : string; password : string; input : string; use_token : bool; busy : bool; error : string option }
      (** Signed out: the login form (handle and password: a web session,
          SPEC §9.2), or, behind a link, pasting an API token ([input]). *)
  | Checking  (** GET /session or /whoami in flight *)
  | Signed_in of V1.Principal.t

type 'a remote = Loading | Loaded of 'a | Failed of string

type live =
  | Off
  | Connecting
  | Connected
  | Waiting of int  (** reconnecting after this many milliseconds *)

(* The application's sub-pages, each held in its own field. *)
type slot = [ `Task | `New_task | `Settings | `Members | `Project_log | `Principals | `Profiles | `Me ]

type model = {
  auth : auth;
  route : Route.t;
  pages : int;  (** page ids given so far (never reused, sign-outs included) *)
  page_ids : (slot * int) list;
      (** each sub-page's id: a new one when its page object is created
          (not when it is reused and refreshed), none after a sign-out. A
          sub-page's answers carry the id they were asked with and reach
          it only while that page lives (84jyqfmf §5). *)
  session : int;
      (** one more on each sign-out: the presence polling of an earlier
          session stops (84jyqfmf §5) *)
  projects : Api.project list remote;
  last_project : string option;  (** remembered by the browser *)
  tree : Tree.t remote;  (** of [tree_project] *)
  tree_project : string option;
  task_page : Task_page.t option;
  new_task : New_task.t option;
  settings : Settings.t option;
  project_log : Project_log.t option;
  principals : Principals.t option;
  profiles : Profiles.t option;
  members : Members.t option;  (** of the project whose settings are shown *)
  new_project : (string * string * string option) option;  (** the form: id, name, error *)
  me_page : Me.t option;
  origin : string;  (** the server's URL *)
  token_kept : bool;  (** the browser lets the page keep a token *)
  token_unkept : bool;
      (** signed in with a pasted token this browser will not keep (its
          storage blocked): said, not left to a reload to show
          (frpf4jfv) *)
  via : Me.via;  (** how the caller signed in *)
  open_counts : (string * int) list;  (** open tasks per project, for the project list *)
  ready : Ready.t remote;
  ready_key : (string * bool) option;  (** project, everyone's *)
  ready_all : bool;  (** the scope chosen last *)
  inbox : V1.Notification.t list;
  inbox_live : V1.Notification.t list;
      (** came on the live stream since the inbox was last asked for: kept
          by its answer, which was asked before they came (frpf4jfv); those
          that came before it was asked are the answer's to keep or not
          (acknowledged elsewhere meanwhile) *)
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
  | Login_handle of string
  | Login_password of string
  | Login_submit
  | Use_token of bool  (** the token form instead of the login form *)
  | Got_session of [ `Login | `Load ] * (V1.Session.t, Api.error) result
  | Sign_out
  | Ignore
  | Response of Api.response * (Api.response -> msg)
  | Stamped of slot * int * msg  (** a sub-page's message, for the page (its id) that asked *)
  | Got_whoami of (V1.Principal.t, Api.error) result
  | Got_projects of (Api.project list, Api.error) result
  | Got_tasks of string * (V1.Task_view.t list, Api.error) result
  | Got_ready of (string * bool) * (V1.Task_view.t list, Api.error) result
  | Got_inbox of (V1.Notification.t list, Api.error) result
  | Presence_tick of int  (** look at who is online, every 30 s, for that session *)
  | Got_presence of int option * (V1.Presence.t list, Api.error) result
      (** with the session of the polling it belongs to; None: a one-off *)
  | Got_waiting of string * (V1.Task_view.t list, Api.error) result
  | Got_principals of (V1.Principal.t list, Api.error) result
  | Got_agent_tasks of string * (V1.Task_view.t list, Api.error) result
  | Got_open_count of string * (V1.Task_view.t list, Api.error) result
  | Me_msg of Me.msg
  | Acked of string list option * (unit, Api.error) result  (** None: all *)
  | Select_project of string
  | Reload
  | Ready_scope of bool
  | Tree_msg of Tree.msg
  | Task_msg of Task_page.msg
  | New_task_msg of New_task.msg
  | Settings_msg of Settings.msg
  | Project_log_msg of Project_log.msg
  | Principals_msg of Principals.msg
  | Profiles_msg of Profiles.msg
  | Members_msg of Members.msg
  | New_project of [ `Open | `Close | `Id of string | `Name of string | `Submit ]
  | Project_created of string * (unit, Api.error) result
  | Inbox_msg of Inbox.msg
  | Live_event of V1.Live.t
  | Live_closed of Api.response
  | Live_reconnect
  | Live_refetch

type flags = {
  has_token : bool;  (** a token is stored in the browser *)
  token_kept : bool;  (** the browser lets the page keep a token (its storage is writable) *)
  last_project : string option;
  hash : string;  (** the URL fragment at startup *)
  origin : string;  (** the page's origin: the server's URL *)
}

(* Every response goes through [Response], so that a 401 anywhere signs
   out in one place. *)
let http req k = Api.Http (req, fun r -> Response (r, k))

let page_id (m : model) slot = Option.value (List.assoc_opt slot m.page_ids) ~default:0

(* A new page object in [slot]: a new id; the answers to the one it
   replaces reach nothing. *)
let fresh (m : model) slot =
  let n = m.pages + 1 in
  { m with pages = n; page_ids = (slot, n) :: List.remove_assoc slot m.page_ids }

(* Commands of a sub-page, as commands of the application: their answers
   stamped with the page's id, so that one arriving once that page is gone
   (another page in its place, a sign-out) reaches nothing, and one for a
   page still there reaches it, wherever the user is. *)
let lift (m : model) slot f cmds =
  let stamp x = Stamped (slot, page_id m slot, f x) in
  List.map
    (function
      | Api.Http (req, k) -> http req (fun r -> stamp (k r))
      | Api.Download (req, name, k) -> Api.Download (req, name, fun r -> Response (r, fun r -> stamp (k r)))
      | Effects.Copy s -> Effects.Copy s
      | Effects.Set_caret c -> Effects.Set_caret c
      | _ -> invalid_arg "App.lift: unknown command")
    cmds

let batch = function [] -> Dom.Cmd.batch [] | [ c ] -> c | l -> Dom.Cmd.batch l

(* ---------- Loading what the route needs ---------- *)

let tasks_decoder = J.get_list V1.Task_view.of_json
let fetch_tasks p = http (Api.tasks p) (fun r -> Got_tasks (p, Api.decode tasks_decoder r))

let fetch_ready ~me p all =
  http (Api.tasks ~query:(Ready.query ~me ~all) p) (fun r -> Got_ready ((p, all), Api.decode tasks_decoder r))

let fetch_principals = http Api.principals.request (fun r -> Got_principals (Api.principals.answer r))
let fetch_agent_tasks p = http (Api.tasks p) (fun r -> Got_agent_tasks (p, Api.decode tasks_decoder r))
let fetch_open_count p = http (Api.tasks p) (fun r -> Got_open_count (p, Api.decode tasks_decoder r))

(* The session endpoints answer 401 as part of their contract (no session,
   wrong password): not through [http], whose 401 signs out. *)
let session_request ?(meth = Api.GET) ?body how =
  Api.Http (Api.request meth [ "session" ] ?body, fun r -> Got_session (how, Api.decode V1.Session.of_json r))

let signed_out ?error () = No_token { handle = ""; password = ""; input = ""; use_token = false; busy = false; error }

let fetch_waiting ~me p =
  http (Api.tasks ~query:(Waiting.query ~me) p) (fun r -> Got_waiting (p, Api.decode tasks_decoder r))

let fetch_inbox = http (Api.get [ "inbox" ]) (fun r -> Got_inbox (Api.decode (J.get_list V1.Notification.of_json) r))
(* Presence: a one-off fetch (a page that shows it), or the session's
   polling ([~tick]), the only one that schedules the next. *)
let fetch_presence_for tick = http (Api.get [ "presence" ]) (fun r -> Got_presence (tick, Api.decode (J.get_list V1.Presence.of_json) r))
let fetch_presence = fetch_presence_for None

(* The project that #/ opens next time: stored only once it is known to
   be one of the caller's (frpf4jfv: a mistyped or foreign one was stored
   before anything said so, and #/ then led to it). Before the projects
   are loaded, nothing: their arrival remembers the current route's. *)
let remember (m : model) p =
  let known = match m.projects with Loaded ps -> List.exists (fun (x : Api.project) -> x.id = p) ps | _ -> false in
  if (not known) || m.last_project = Some p then (m, []) else ({ m with last_project = Some p }, [ Effects.Remember_project p ])

(* Whether [me] administers project [p]: a server admin, or its role there. *)
let project_admin m (me : V1.Principal.t) p =
  me.server_admin
  || match m.projects with
     | Loaded ps -> List.exists (fun (q : Api.project) -> q.id = p && q.role = V1.Role.Admin) ps
     | _ -> false

(* The data the current route shows: fetch it, keeping what is on screen
   while it reloads. *)
let load m =
  match m.auth with
  | No_token _ | Checking -> (m, [])
  | Signed_in me -> (
      match m.route with
      | Route.Home -> (
          (* The caller's projects, with their open tasks counted. *)
          match m.projects with
          | Loaded ps -> (m, List.map fetch_open_count (List.map (fun (p : Api.project) -> p.id) ps))
          | Loading | Failed _ -> (m, []))
      | Route.Me ->
          (match m.me_page with
          | Some mp when Handle.equal mp.me.handle me.handle -> (m, [])
          | _ -> ({ (fresh m `Me) with me_page = Some (Me.init ~me ~via:m.via) }, []))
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
              ({ m with task_page = Some tp }, lift m `Task (fun x -> Task_msg x) cmds @ r)
          | _ ->
              let tp, cmds = Task_page.init ~project:p id in
              let m = fresh m `Task in
              ({ m with task_page = Some (Task_page.set_offline tp m.offline) }, lift m `Task (fun x -> Task_msg x) cmds @ r))
      | Route.New_task (p, parent) -> (
          let m, r = remember m p in
          match m.new_task with
          | Some nt when nt.project = p && Option.equal Id.equal nt.parent parent && nt.created = None -> (m, r)
          | _ ->
              let nt, cmds = New_task.init ~project:p parent in
              let m = fresh m `New_task in
              ({ m with new_task = Some nt }, lift m `New_task (fun x -> New_task_msg x) cmds @ r))
      | Route.Settings p -> (
          let m, r = remember m p in
          match m.settings with
          | Some s when s.project = p ->
              let s, cmds = Settings.update s Settings.Refresh in
              let m, (mb, mcmds) =
                match m.members with
                | Some mb when mb.project = p -> (m, Members.update mb Members.Refresh)
                | _ -> (fresh m `Members, Members.init ~project:p ~admin:(project_admin m me p))
              in
              ( { m with settings = Some s; members = Some mb },
                lift m `Settings (fun x -> Settings_msg x) cmds @ lift m `Members (fun x -> Members_msg x) mcmds @ r )
          | _ ->
              let s, cmds = Settings.init ~project:p in
              let mb, mcmds = Members.init ~project:p ~admin:(project_admin m me p) in
              let m = fresh (fresh m `Settings) `Members in
              ( { m with settings = Some s; members = Some mb },
                lift m `Settings (fun x -> Settings_msg x) cmds @ lift m `Members (fun x -> Members_msg x) mcmds @ r ))
      | Route.Project_log p -> (
          let m, r = remember m p in
          match m.project_log with
          | Some l when l.project = p ->
              let l, cmds = Project_log.update l Project_log.Refresh in
              ({ m with project_log = Some l }, lift m `Project_log (fun x -> Project_log_msg x) cmds @ r)
          | _ ->
              let l, cmds = Project_log.init ~project:p in
              let m = fresh m `Project_log in
              ({ m with project_log = Some l }, lift m `Project_log (fun x -> Project_log_msg x) cmds @ r))
      | Route.Ready p ->
          let m, r = remember m p in
          let key = (p, m.ready_all) in
          let m = if m.ready_key = Some key then m else { m with ready = Loading; ready_key = Some key } in
          (m, fetch_ready ~me:me.handle p m.ready_all :: r)
      | Route.Inbox -> ({ m with inbox_live = [] }, [ fetch_inbox ])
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
              ({ m with principals = Some pp }, lift m `Principals (fun x -> Principals_msg x) cmds)
          | _ ->
              let project =
                match (m.last_project, m.projects) with
                | Some p, Loaded ps -> Option.map (fun (q : Api.project) -> (q.id, q.role)) (List.find_opt (fun (q : Api.project) -> q.id = p) ps)
                | _ -> None
              in
              let projects =
                match m.projects with Loaded ps -> List.map (fun (q : Api.project) -> (q.id, q.role)) ps | _ -> []
              in
              let pp, cmds = Principals.init ~projects ~me ~origin:m.origin ~project () in
              let m = fresh m `Principals in
              ({ m with principals = Some pp }, lift m `Principals (fun x -> Principals_msg x) cmds @ [ fetch_presence ]))
      | Route.Profiles -> (
          match m.profiles with
          | Some pf when Handle.equal pf.me.handle me.handle ->
              let pf, cmds = Profiles.update pf Profiles.Refresh in
              ({ m with profiles = Some pf }, lift m `Profiles (fun x -> Profiles_msg x) cmds)
          | _ ->
              let pf, cmds = Profiles.init ~offers:(List.filter_map (fun (p : V1.Presence.t) -> p.offers) m.presence) ~me () in
              let m = fresh m `Profiles in
              ({ m with profiles = Some pf }, lift m `Profiles (fun x -> Profiles_msg x) cmds))
      | Route.Unknown _ -> (m, []))

let init flags =
  let m =
    {
      auth = Checking;
      route = Route.of_hash flags.hash;
      pages = 0;
      page_ids = [];
      session = 0;
      projects = Loading;
      last_project = flags.last_project;
      tree = Loading;
      tree_project = None;
      task_page = None;
      new_task = None;
      settings = None;
      project_log = None;
      principals = None;
      profiles = None;
      members = None;
      new_project = None;
      me_page = None;
      origin = flags.origin;
      token_kept = flags.token_kept;
      token_unkept = false;
      via = (if flags.has_token then Me.Token else Me.Session);
      open_counts = [];
      ready = Loading;
      ready_key = None;
      ready_all = false;
      inbox = [];
      inbox_live = [];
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
  (* A pasted token, or else the browser's session cookie, if any. *)
  let cmds =
    if flags.has_token then [ http Api.whoami.request (fun r -> Got_whoami (Api.whoami.answer r)) ]
    else [ session_request `Load ]
  in
  (m, batch cmds)

let sign_out ?error ?(keep_token = false) (m : model) =
  let m0, _ =
    init { has_token = false; token_kept = m.token_kept; last_project = m.last_project; hash = Route.to_hash m.route; origin = m.origin }
  in
  ( { m0 with auth = signed_out ?error (); pages = m.pages; session = m.session + 1 },
    (if keep_token then [] else [ Effects.Save_token None ])
    @ [ Effects.Set_page_token None ]
    @ if m.live = Off then [] else [ Effects.Live_close ] )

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

(* A project the page's list lacks (just created, or the caller just added
   to it): the project list is fetched again. *)
let unknown_project m p = match m.projects with Loaded ps -> not (List.exists (fun (x : Api.project) -> x.id = p) ps) | _ -> false
let fetch_projects = http Api.projects (fun r -> Got_projects (Api.decode (J.get_list Api.project_of_json) r))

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
      (* One it does not know (made, or joined, while disconnected): the
         project list again, as for a revision (frpf4jfv). *)
      let unknown = List.exists (fun (h : V1.Live.head) -> unknown_project m h.project) heads in
      ({ m with inbox_live = [] }, (fetch_inbox :: cmds) @ if unknown then [ fetch_projects ] else [])
  | V1.Live.Revision r ->
      (* A project the page does not know yet (just created, or the caller
         just added to it): the project list again. *)
      let unknown = unknown_project m r.project in
      let m, cmds = mark_stale (set_head m (r.project, r.revision)) [ r.project ] in
      (m, (if unknown then [ fetch_projects ] else []) @ cmds)
  | V1.Live.Notification n -> ({ m with inbox = Inbox.add m.inbox n; inbox_live = Inbox.add m.inbox_live n }, [])
  | V1.Live.Unknown _ -> (m, [])

(* ---------- Update ---------- *)

let rec update m msg =
  let m, cmds = update_list m msg in
  (m, batch cmds)

(* Why the server no longer takes this page's credentials, by how it
   signed in: the same words for a response and for the live stream
   (frpf4jfv: the stream's told a session user to paste a token). *)
and refused_why m =
  match m.via with
  | Me.Session -> "Your session has ended (it expired, or you signed out elsewhere). Sign in again."
  | Me.Token -> "The server rejected the token (unknown, expired or revoked). Sign in again."

(* The server no longer takes this page's credentials: a 401, or a 403 for
   a missing or wrong page token (jttk1nm8: its storage cleared, or the
   session from before page tokens). Either way, sign in again. *)
and refused (r : Api.response) =
  r.status = 401
  || (r.status = 403 && List.assoc_opt "reason" (Api.error_of_response r).details = Some (`String "page_token"))

and update_list m = function
  (* A 401 signs out a signed-in page (or one checking its credentials);
     those still in flight after a sign-out are nothing more. *)
  | Response (r, _) when refused r && (match m.auth with No_token _ -> true | _ -> false) -> (m, [])
  | Response (r, _) when refused r -> sign_out m ~error:(refused_why m)
  | Response (r, k) -> update_list m (k r)
  | Stamped (slot, id, msg) -> if id = page_id m slot then update_list m msg else (m, [])
  | Route_changed route -> load { m with route }
  | Token_input input -> (
      match m.auth with No_token t -> ({ m with auth = No_token { t with input } }, []) | _ -> (m, []))
  | Login_handle handle -> (
      match m.auth with No_token t -> ({ m with auth = No_token { t with handle } }, []) | _ -> (m, []))
  | Login_password password -> (
      match m.auth with No_token t -> ({ m with auth = No_token { t with password } }, []) | _ -> (m, []))
  | Use_token use_token -> (
      match m.auth with No_token t -> ({ m with auth = No_token { t with use_token; error = None } }, []) | _ -> (m, []))
  | Login_submit -> (
      match m.auth with
      | No_token ({ handle; password; busy = false; _ } as t) when String.trim handle <> "" && password <> "" ->
          ( { m with auth = No_token { t with busy = true; error = None } },
            [
              session_request `Login ~meth:Api.POST
                ~body:(Api.Json (`Assoc [ ("handle", `String (String.trim handle)); ("password", `String password) ]));
            ] )
      | No_token t -> ({ m with auth = No_token { t with error = Some "Your handle and password, please." } }, [])
      | _ -> (m, []))
  | Got_session (how, Ok s) -> update_list { m with via = Me.Session } (Got_whoami (Ok s.principal)) |> fun (m, cmds) ->
      (* Signed in with a password: a token still stored (kept after a
         failed load) would be sent in preference to the session, acting
         as its principal while the page shows this one: dropped. *)
      (* The page token comes with the sign-in only; a reload finds it in
         storage (it was sent with GET /session). *)
      ( m,
        (if how = `Login then [ Effects.Save_token None ] else [])
        @ (match s.page_token with Some p -> [ Effects.Set_page_token (Some p) ] | None -> [])
        @ cmds )
  | Got_session (`Load, Error _) -> ({ m with auth = signed_out () }, [])
  | Got_session (`Login, Error e) ->
      let error =
        match (e.code, List.assoc_opt "retry_after" e.details) with
        | "rate_limited", Some (`Int s) ->
            let mins = (s + 59) / 60 in
            Printf.sprintf "Too many failed attempts: try again in %d minute%s." mins (if mins = 1 then "" else "s")
        | "unauthenticated", _ -> "Wrong handle or password."
        | _ -> Api.describe e
      in
      ( (match m.auth with
        | No_token t -> { m with auth = No_token { t with busy = false; password = ""; error = Some error } }
        | _ -> m),
        [] )
  | Ignore -> (m, [])
  | Token_submit -> (
      match m.auth with
      | No_token { input; _ } when String.trim input <> "" ->
          ( { m with auth = Checking; via = Me.Token; token_unkept = not m.token_kept },
            [
              Effects.Save_token (Some (String.trim input));
              http Api.whoami.request (fun r -> Got_whoami (Api.whoami.answer r));
            ] )
      | _ -> (m, []))
  | Sign_out ->
      (* A session ends on the server too (its cookie cleared). *)
      let m', cmds = sign_out m in
      ( m',
        (if m.via = Me.Session then [ Api.Http (Api.request Api.DELETE [ "session" ], fun _ -> Ignore) ] else []) @ cmds )
  | Got_whoami (Ok p) ->
      let m, cmds = load { m with auth = Signed_in p; live = Connecting } in
      ( m,
        (http Api.projects (fun r -> Got_projects (Api.decode (J.get_list Api.project_of_json) r)) :: cmds)
        @ [ live_open; fetch_presence_for (Some m.session) ] )
  | Got_whoami (Error e) ->
      (* Not a rejected token (a 401 signs out above): the server could not
         be reached, or failed. The token is kept, to try again. *)
      sign_out m ~keep_token:true ~error:(Api.describe e ^ ". Reload the page to try again.")
  | Got_projects (Ok ps) ->
      (* The home route waits for the projects (to pick one); the waiting
         count needs every project; the Principals tab shows each
         principal's memberships in them. *)
      let m = { m with projects = Loaded ps } in
      let m, remembered = match Route.project m.route with Some p -> remember m p | None -> (m, []) in
      (* A settings page opened before the projects came (a deep link):
         whether the caller administers it is known only now (84jyqfmf §5). *)
      let m =
        match (m.members, m.auth) with
        | Some mb, Signed_in me -> { m with members = Some (Members.set_admin mb (project_admin m me mb.project)) }
        | _ -> m
      in
      let m, principal_cmds =
        match m.principals with
        | Some pp ->
            let pp, cmds = Principals.update pp (Principals.Set_projects (List.map (fun (q : Api.project) -> (q.id, q.role)) ps)) in
            ({ m with principals = Some pp }, lift m `Principals (fun x -> Principals_msg x) cmds)
        | None -> (m, [])
      in
      let waiting =
        match m.auth with
        | Signed_in me -> List.map (fun (p : Api.project) -> fetch_waiting ~me:me.handle p.id) ps
        | _ -> []
      in
      (* The agents page opened by its URL waited for the projects too:
         every project's tasks, now (84jyqfmf §5). *)
      let agent_tasks = if m.route = Route.Agents then List.map (fun (p : Api.project) -> fetch_agent_tasks p.id) ps else [] in
      if m.route = Route.Home then
        let m, cmds = load m in
        (m, cmds @ waiting @ principal_cmds @ remembered)
      else (m, waiting @ principal_cmds @ agent_tasks @ remembered)
  | Got_open_count (p, Ok l) ->
      let n = List.length (List.filter (fun (v : V1.Task_view.t) -> not (Eff.is_terminal v.effective_status)) l) in
      ({ m with open_counts = (p, n) :: List.remove_assoc p m.open_counts }, [])
  | Got_open_count (_, Error _) -> (m, [])
  | Me_msg x -> (
      match m.me_page with
      | Some mp ->
          let mp, cmds = Me.update mp x in
          ({ m with me_page = Some mp }, lift m `Me (fun x -> Me_msg x) cmds)
      | None -> (m, []))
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
  | Got_inbox (Ok l) -> ({ m with inbox = Inbox.merge ~live:m.inbox_live m.inbox l; inbox_error = None }, [])
  | Presence_tick s -> if s = m.session && (match m.auth with Signed_in _ -> true | _ -> false) then (m, [ fetch_presence_for (Some s) ]) else (m, [])
  | Got_presence (Some s, _) when s <> m.session -> (m, [])
  | Got_presence (tick, r) ->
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
              (* What the hosts' control planes offer, for the profile editor. *)
              profiles =
                Option.map
                  (fun pf -> fst (Profiles.update pf (Profiles.Set_offers (List.filter_map (fun (p : V1.Presence.t) -> p.offers) l))))
                  m.profiles;
            }
        | Error _ -> m
      in
      (* The session's polling goes on; a one-off fetch starts none. *)
      (m, match tick with Some s when s = m.session -> [ Effects.After (30_000, Presence_tick s) ] | _ -> [])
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
  | Acked (Some ids, Ok ()) ->
      ({ m with inbox = Inbox.remove m.inbox ids; inbox_live = Inbox.remove m.inbox_live ids; inbox_error = None }, [])
  | Acked (None, Ok ()) -> ({ m with inbox = []; inbox_live = []; inbox_error = None }, [])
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
          if tp.deleted then ({ m with task_page = None }, [ Effects.Set_route (Route.Tree tp.project) ])
          else ({ m with task_page = Some tp }, lift m `Task (fun x -> Task_msg x) cmds)
      | None -> (m, []))
  | New_task_msg x -> (
      match m.new_task with
      | Some nt -> (
          let nt, cmds = New_task.update nt x in
          let cmds = lift m `New_task (fun x -> New_task_msg x) cmds in
          match nt.created with
          | Some id -> ({ m with new_task = None }, cmds @ [ Effects.Set_route (Route.Task (nt.project, id)) ])
          | None -> ({ m with new_task = Some nt }, cmds))
      | None -> (m, []))
  | Project_log_msg x -> (
      match m.project_log with
      | Some l ->
          let l, cmds = Project_log.update l x in
          ({ m with project_log = Some l }, lift m `Project_log (fun x -> Project_log_msg x) cmds)
      | None -> (m, []))
  | Settings_msg x -> (
      match m.settings with
      | Some s ->
          let s, cmds = Settings.update s x in
          ({ m with settings = Some s }, lift m `Settings (fun x -> Settings_msg x) cmds)
      | None -> (m, []))
  | Members_msg x -> (
      match m.members with
      | Some mb ->
          let mb, cmds = Members.update mb x in
          ({ m with members = Some mb }, lift m `Members (fun x -> Members_msg x) cmds)
      | None -> (m, []))
  | New_project `Open -> ({ m with new_project = Some ("", "", None) }, [])
  | New_project `Close -> ({ m with new_project = None }, [])
  | New_project (`Id id) -> (
      match m.new_project with Some (_, n, e) -> ({ m with new_project = Some (id, n, e) }, []) | None -> (m, []))
  | New_project (`Name n) -> (
      match m.new_project with Some (id, _, e) -> ({ m with new_project = Some (id, n, e) }, []) | None -> (m, []))
  | New_project `Submit -> (
      match m.new_project with
      | Some (id, name, _) -> (
          let id = String.trim id and name = String.trim name in
          (* A project id is a handle (lowercase letters, digits, dashes). *)
          match Handle.of_string id with
          | Error _ ->
              ( { m with new_project = Some (id, name, Some "The id: lowercase letters, digits and dashes, starting with a letter.") },
                [] )
          | Ok _ ->
              ( m,
                [
                  http
                    (Api.request Api.POST [ "projects" ]
                       ~body:(Api.Json (`Assoc [ ("id", `String id); ("name", `String (if name = "" then id else name)) ])))
                    (fun r -> Project_created (id, if Api.ok r then Ok () else Error (Api.error_of_response r)));
                ] ))
      | None -> (m, []))
  | Project_created (id, Ok ()) ->
      ( { m with new_project = None },
        [
          http Api.projects (fun r -> Got_projects (Api.decode (J.get_list Api.project_of_json) r));
          Effects.Set_route (Route.Tree id);
        ] )
  | Project_created (_, Error e) -> (
      match m.new_project with
      | Some (id, n, _) -> ({ m with new_project = Some (id, n, Some (Api.describe e)) }, [])
      | None -> (m, []))
  | Profiles_msg x -> (
      match m.profiles with
      | Some pf ->
          let pf, cmds = Profiles.update pf x in
          ({ m with profiles = Some pf }, lift m `Profiles (fun x -> Profiles_msg x) cmds)
      | None -> (m, []))
  | Principals_msg x -> (
      match m.principals with
      | Some pp ->
          let pp, cmds = Principals.update pp x in
          ({ m with principals = Some pp }, lift m `Principals (fun x -> Principals_msg x) cmds)
      | None -> (m, []))
  | Live_event e -> if m.live = Off then (m, []) else live_event m e
  | Live_closed _ when m.live = Off -> (m, [])
  | Live_closed r when refused r -> sign_out { m with live = Off } ~error:(refused_why m)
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

(* Signed out: the login form, or, behind a link, pasting an API token. *)
let login_screen ~handle ~password ~input ~use_token ~busy ~error =
  let field ?(type_ = "text") ~cls ~placeholder ~autocomplete value msg =
    Dom.input
      ~a:
        [
          Dom.class_ cls;
          Dom.type_ type_;
          Dom.attr "autocomplete" autocomplete;
          Dom.attr "placeholder" placeholder;
          Dom.value value;
          Dom.oninput msg;
        ]
      []
  in
  let submit msg = Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some msg)) in
  Dom.div
    ~a:[ Dom.class_ "token-screen" ]
    ([ Dom.elt "h1" [ Dom.text "coalesce" ] ]
    @ (if use_token then
         [
           Dom.elt "p"
             [
               Dom.text
                 "Paste an API token (create one with `coalesce token create`). The browser keeps it in its local \
                  storage until you sign out.";
             ];
           Dom.elt "form" ~a:[ submit Token_submit ]
             [
               field ~type_:"password" ~cls:"token-input" ~placeholder:"API token" ~autocomplete:"off" input (fun s -> Token_input s);
               Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary" ] [ Dom.text "Sign in" ];
             ];
           Dom.elt "button" ~a:[ Dom.type_button; Dom.class_ "link use-password"; Dom.onclick (fun _ -> Use_token false) ]
             [ Dom.text "Sign in with your password instead" ];
         ]
       else
         [
           Dom.elt "form" ~a:[ Dom.class_ "login"; submit Login_submit ]
             [
               field ~cls:"login-handle" ~placeholder:"Handle" ~autocomplete:"username" handle (fun s -> Login_handle s);
               field ~type_:"password" ~cls:"login-password" ~placeholder:"Password" ~autocomplete:"current-password" password (fun s ->
                   Login_password s);
               Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary"; Dom.disabled busy ] [ Dom.text "Sign in" ];
             ];
           Dom.elt "button" ~a:[ Dom.type_button; Dom.class_ "link use-token"; Dom.onclick (fun _ -> Use_token true) ]
             [ Dom.text "Use an API token instead" ];
         ])
    @ [ Common.error_line error ])

(* The caller's projects (#/). *)
(* Server admins: a form creating a project (POST /projects). *)
let new_project_form m =
  let admin = match m.auth with Signed_in me -> me.server_admin | _ -> false in
  if not admin then Dom.text ""
  else
    match m.new_project with
    | None ->
        Dom.elt "button" ~a:[ Dom.type_button; Dom.class_ "new-project"; Dom.onclick (fun _ -> New_project `Open) ] [ Dom.text "New project" ]
    | Some (id, name, error) ->
        Dom.elt "form"
          ~a:[ Dom.class_ "edit new-project-form"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some (New_project `Submit))) ]
          [
            Dom.div
              ~a:[ Dom.class_ "row-fields" ]
              [
                Dom.elt "label" ~a:[ Dom.class_ "field" ]
                  [ Dom.txt_span "Id (in URLs)"; Dom.input ~a:[ Dom.class_ "new-project-id"; Dom.value id; Dom.attr "placeholder" "shed"; Dom.oninput (fun s -> New_project (`Id s)) ] [] ];
                Dom.elt "label" ~a:[ Dom.class_ "field" ]
                  [ Dom.txt_span "Name"; Dom.input ~a:[ Dom.class_ "new-project-name"; Dom.value name; Dom.attr "placeholder" "The garden shed"; Dom.oninput (fun s -> New_project (`Name s)) ] [] ];
              ];
            Dom.div ~a:[ Dom.class_ "buttons" ]
              [
                Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary" ] [ Dom.text "Create" ];
                Dom.elt "button" ~a:[ Dom.type_button; Dom.class_ "link"; Dom.onclick (fun _ -> New_project `Close) ] [ Dom.text "Cancel" ];
              ];
            Common.error_line error;
          ]

let project_list m =
  match m.projects with
  | Loaded [] -> Dom.div [ Dom.elt "p" [ Dom.text "You do not belong to any project yet." ]; new_project_form m ]
  | Failed e -> Common.error_line (Some e)
  | Loading -> Dom.elt "p" ~a:[ Dom.class_ "loading" ] [ Dom.text "Loading…" ]
  | Loaded ps ->
      Dom.div
        [
          Dom.elt "h2" [ Dom.text "Projects"; Dom.text " "; new_project_form m ];
          Dom.elt "ul" ~a:[ Dom.class_ "project-list" ]
            (List.map
               (fun (p : Api.project) ->
                 let waiting = match List.assoc_opt p.id m.waiting with Some l -> List.length l | None -> 0 in
                 Dom.elt "li" ~key:p.id
                   ~a:[ Dom.class_ "project-entry" ]
                   [
                     Common.link ~cls:"title" (Route.to_hash (Route.Tree p.id)) [ Dom.line p.name ];
                     Dom.txt_span ~a:[ Dom.class_ "muted" ] (" " ^ p.id ^ ", " ^ V1.Role.to_string p.role);
                     (match List.assoc_opt p.id m.open_counts with
                     | Some n -> Dom.txt_span ~a:[ Dom.class_ "open-count" ] (Printf.sprintf " · %d open" n)
                     | None -> Dom.text "");
                     (if waiting > 0 then
                        Dom.txt_span ~a:[ Dom.class_ "count waiting-count" ] (Printf.sprintf "%d waiting on you" waiting)
                      else Dom.text "");
                     Dom.text " ";
                     Common.link ~cls:"nav" (Route.to_hash (Route.Ready p.id)) [ Dom.text "Ready" ];
                     Dom.text " ";
                     Common.link ~cls:"nav" (Route.to_hash (Route.Settings p.id)) [ Dom.text "Settings" ];
                   ])
               ps);
        ]

let nav_link ~current ?(extra = []) route label =
  let cls = if Route.equal current route then "nav current" else "nav" in
  Common.link ~cls (Route.to_hash route) (Dom.text label :: extra)

let live_indicator = function
  | Connected -> Dom.txt_span ~a:[ Dom.class_ "live on"; Dom.attr "title" "Live updates are on" ] "● live"
  | Connecting -> Dom.txt_span ~a:[ Dom.class_ "live" ] "connecting…"
  | Waiting ms ->
      Dom.txt_span
        ~a:[ Dom.class_ "live"; Dom.attr "title" "The live-updates stream is down" ]
        (Printf.sprintf "offline, retrying in %d s" ((ms + 999) / 1000))
  | Off -> Dom.text ""

let header m (p : V1.Principal.t) =
  let project = match Route.project m.route with Some p -> Some p | None -> m.last_project in
  let unread = List.length m.inbox in
  let inbox_link =
    nav_link ~current:m.route
      ~extra:(if unread = 0 then [] else [ Dom.text " "; Dom.txt_span ~a:[ Dom.class_ "count" ] (string_of_int unread) ])
      Route.Inbox "Inbox"
  in
  let waiting = Waiting.count m.waiting in
  let waiting_link =
    nav_link ~current:m.route
      ~extra:(if waiting = 0 then [] else [ Dom.text " "; Dom.txt_span ~a:[ Dom.class_ "count waiting-count" ] (string_of_int waiting) ])
      Route.Waiting "Waiting"
  in
  (* One entry for the Agents area, current on any of its tabs. *)
  let agents_link =
    let current = match m.route with Route.Agents | Route.Profiles | Route.Principals -> Route.Agents | r -> r in
    nav_link ~current Route.Agents "Agents"
  in
  Dom.elt "header"
    [
      Common.link ~cls:"brand" "#/" [ Dom.text "coalesce" ];
      (if m.token_unkept then
         Dom.txt_span ~a:[ Dom.class_ "warning token-unkept" ]
           "This browser does not let the page keep your token (its storage is blocked): you will paste it again after a reload."
       else Dom.text "");
      (match m.projects with
      | Loaded ps ->
          Dom.elt "select"
            ~a:[ Dom.class_ "project"; Dom.attr "aria-label" "Project"; Dom.onchange (fun s -> Select_project s) ]
            ((match project with
             | Some id when List.exists (fun (q : Api.project) -> q.id = id) ps -> []
             | _ -> [ Dom.elt "option" ~a:[ Dom.value ""; Dom.bool_prop "selected" true ] [ Dom.text "Project…" ] ])
            @ List.map
                (fun (q : Api.project) ->
                  Dom.elt "option"
                    ~a:[ Dom.value q.id; Dom.bool_prop "selected" (Some q.id = project) ]
                    [ Dom.text q.name ])
                ps)
      | Loading | Failed _ -> Dom.text "");
      Dom.elt "nav"
        (match project with
        | Some proj ->
            [
              nav_link ~current:m.route (Route.Tree proj) "Tasks";
              nav_link ~current:m.route (Route.Ready proj) "Ready";
              nav_link ~current:m.route (Route.Project_log proj) "Log";
              nav_link ~current:m.route (Route.Settings proj) "Settings";
              waiting_link;
              inbox_link;
              agents_link;
            ]
        | None -> [ waiting_link; inbox_link; agents_link ]);
      live_indicator m.live;
      Dom.elt "span" ~a:[ Dom.class_ "me" ]
        [
          Common.link ~cls:"nav" (Route.to_hash Route.Me) [ Dom.text (Handle.to_string p.handle) ];
          Dom.elt "button" ~a:[ Dom.type_button; Dom.class_ "link"; Dom.onclick (fun _ -> Sign_out) ] [ Dom.text "Sign out" ];
        ];
    ]

let loading = Dom.elt "p" ~a:[ Dom.class_ "loading" ] [ Dom.text "Loading…" ]

let page m =
  match m.route with
  | Route.Home -> project_list m
  | Route.Me -> ( match m.me_page with Some mp -> Dom.map (fun x -> Me_msg x) (Me.view mp) | None -> loading)
  | Route.Tree p -> (
      match m.tree with
      | Loaded t when t.project = p ->
          Dom.div
            [
              Dom.elt "h2"
                [
                  Dom.text "Tasks";
                  Dom.elt "button"
                    ~a:[ Dom.type_button; Dom.class_ "reload"; Dom.onclick (fun _ -> Reload) ]
                    [ Dom.text "Reload" ];
                  Common.link ~cls:"button new-task-link" (Route.to_hash (Route.New_task (p, None))) [ Dom.text "New task" ];
                ];
              Dom.map (fun tm -> Tree_msg tm) (Tree.view t);
            ]
      | Failed e -> Common.error_line (Some e)
      | Loaded _ | Loading -> loading)
  | Route.Task (p, id) -> (
      match (m.task_page, m.auth) with
      | Some tp, Signed_in me when tp.project = p && Id.equal tp.id id ->
          Dom.map (fun x -> Task_msg x) (Task_page.view ~me:me.handle tp)
      | _ -> loading)
  | Route.New_task (p, parent) -> (
      match (m.new_task, m.auth) with
      | Some nt, Signed_in me when nt.project = p && Option.equal Id.equal nt.parent parent ->
          Dom.map (fun x -> New_task_msg x) (New_task.view ~me:me.handle nt)
      | _ -> loading)
  | Route.Ready p -> (
      match m.ready with
      | Loaded r when r.project = p ->
          Ready.view ~scope:(fun all -> Ready_scope all) ~on_row:(fun tm -> Tree_msg tm) r
      | Failed e -> Common.error_line (Some e)
      | Loaded _ | Loading -> loading)
  | Route.Principals -> (
      match m.principals with
      | Some pp -> Dom.div [ Common.agents_tabs Route.Principals; Dom.map (fun x -> Principals_msg x) (Principals.view ~presence:m.presence pp) ]
      | None -> loading)
  | Route.Profiles -> (
      match m.profiles with
      | Some pf -> Dom.div [ Common.agents_tabs Route.Profiles; Dom.map (fun x -> Profiles_msg x) (Profiles.view pf) ]
      | None -> loading)
  | Route.Project_log p -> (
      match m.project_log with
      | Some l when l.project = p -> Dom.map (fun x -> Project_log_msg x) (Project_log.view l)
      | _ -> loading)
  | Route.Settings p -> (
      match m.settings with
      | Some s when s.project = p ->
          Dom.div
            [
              Dom.map (fun x -> Settings_msg x) (Settings.view s);
              (match m.members with Some mb when mb.project = p -> Dom.map (fun x -> Members_msg x) (Members.view mb) | _ -> Dom.text "");
            ]
      | _ -> loading)
  | Route.Inbox -> Dom.map (fun x -> Inbox_msg x) (Inbox.view ?error:m.inbox_error m.inbox)
  | Route.Waiting ->
      let name p =
        match m.projects with
        | Loaded ps -> ( match List.find_opt (fun (q : Api.project) -> q.id = p) ps with Some q -> q.name | None -> p)
        | _ -> p
      in
      Waiting.view ~name m.waiting
  | Route.Agents -> (
      match m.auth with
      | Signed_in me -> Dom.div [ Common.agents_tabs Route.Agents; Agents.view ~me:me.handle ~presence:m.presence m.agents ]
      | _ -> loading)
  | Route.Unknown h -> Dom.elt "p" [ Dom.text ("Unknown page " ^ h ^ ". "); Common.link "#/" [ Dom.text "Home" ] ]

let view m =
  match m.auth with
  | No_token { handle; password; input; use_token; busy; error } ->
      login_screen ~handle ~password ~input ~use_token ~busy ~error
  | Checking -> Dom.div ~a:[ Dom.class_ "app" ] [ loading ]
  | Signed_in p -> Dom.div ~a:[ Dom.class_ "app" ] [ header m p; Dom.elt "main" [ page m ] ]

let app flags = Dom.app ~init:(init flags) ~update ~view ()
