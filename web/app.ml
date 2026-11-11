(* The web UI (SPEC §10.2): one Elm-style application on ocaml-vdom.

   Pure: no DOM access. [update] returns commands (api.ml: HTTP requests,
   effects.ml: storage and navigation) that main.ml performs in the
   browser; the native tests (test/web) answer them with canned
   responses. *)

open Coalesce_core
open Coalesce_api

type auth =
  | No_token of { input : string; error : string option }
      (** Temporary sign-in: paste an API token (until web sessions exist, SPEC §1.2). *)
  | Checking  (** GET /whoami in flight *)
  | Signed_in of V1.Principal.t

type 'a remote = Loading | Loaded of 'a | Failed of string

type model = {
  auth : auth;
  route : Route.t;
  projects : Api.project list remote;
  last_project : string option;  (** remembered by the browser *)
  tree : Tree.t remote;  (** of [tree_project] *)
  tree_project : string option;
  task_page : Task_page.t option;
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
  | Select_project of string
  | Reload
  | Tree_msg of Tree.msg
  | Task_msg of Task_page.msg

type flags = {
  has_token : bool;  (** a token is stored in the browser *)
  last_project : string option;
  hash : string;  (** the URL fragment at startup *)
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
      | _ -> invalid_arg "App.lift: unknown command")
    cmds

let batch = function [] -> Vdom.Cmd.batch [] | [ c ] -> c | l -> Vdom.Cmd.batch l

(* ---------- Loading what the route needs ---------- *)

let fetch_tasks p = http (Api.tasks p) (fun r -> Got_tasks (p, Api.decode (J.get_list V1.Task_view.of_json) r))

(* The data the current route shows: fetch what is missing. *)
let load m =
  match m.auth with
  | No_token _ | Checking -> (m, [])
  | Signed_in _ -> (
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
      | Route.Tree p ->
          let remember = if m.last_project = Some p then [] else [ Effects.Remember_project p ] in
          let m = { m with last_project = Some p } in
          (* Coming back to a loaded tree: show it, and refresh it. *)
          (match m.tree with
          | Loaded _ when m.tree_project = Some p -> (m, fetch_tasks p :: remember)
          | Loading when m.tree_project = Some p -> (m, remember)
          | _ -> ({ m with tree = Loading; tree_project = Some p }, fetch_tasks p :: remember))
      | Route.Task (p, id) -> (
          let remember = if m.last_project = Some p then [] else [ Effects.Remember_project p ] in
          let m = { m with last_project = Some p } in
          match m.task_page with
          | Some tp when tp.project = p && Id.equal tp.id id ->
              let tp, cmds = Task_page.update tp Task_page.Refresh in
              ({ m with task_page = Some tp }, lift (fun x -> Task_msg x) cmds @ remember)
          | _ ->
              let tp, cmds = Task_page.init ~project:p id in
              ({ m with task_page = Some tp }, lift (fun x -> Task_msg x) cmds @ remember))
      | Route.Ready _ | Route.Inbox | Route.Unknown _ -> (m, []))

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
    }
  in
  let cmds =
    if flags.has_token then [ http Api.whoami (fun r -> Got_whoami (Api.decode V1.Principal.of_json r)) ] else []
  in
  (m, batch cmds)

let sign_out ?error m =
  ( { m with auth = No_token { input = ""; error }; projects = Loading; tree = Loading; tree_project = None; task_page = None },
    [ Effects.Save_token None ] )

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
      let m, cmds = load { m with auth = Signed_in p } in
      (m, http Api.projects (fun r -> Got_projects (Api.decode (J.get_list Api.project_of_json) r)) :: cmds)
  | Got_whoami (Error e) -> sign_out m ~error:(Api.describe e)
  | Got_projects (Ok ps) -> load { m with projects = Loaded ps }
  | Got_projects (Error e) -> ({ m with projects = Failed (Api.describe e) }, [])
  | Got_tasks (p, result) when m.tree_project = Some p -> (
      match (result, m.tree) with
      | Ok tasks, Loaded t -> ({ m with tree = Loaded (Tree.set_tasks t tasks) }, [])
      | Ok tasks, _ -> ({ m with tree = Loaded (Tree.init ~project:p tasks) }, [])
      | Error e, _ -> ({ m with tree = Failed (Api.describe e) }, []))
  | Got_tasks _ -> (m, [])
  | Select_project p -> (m, [ Effects.Set_route (Route.Tree p) ])
  | Reload -> (
      match m.route with
      | Route.Tree p -> (m, [ fetch_tasks p ])
      | _ -> load m)
  | Tree_msg tm -> (
      match m.tree with Loaded t -> ({ m with tree = Loaded (Tree.update t tm) }, []) | _ -> (m, []))
  | Task_msg tm -> (
      match m.task_page with
      | Some tp ->
          let tp, cmds = Task_page.update tp tm in
          ({ m with task_page = Some tp }, lift (fun x -> Task_msg x) cmds)
      | None -> (m, []))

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

let nav_link ~current route label =
  let cls = if Route.equal current route then "nav current" else "nav" in
  Common.link ~cls (Route.to_hash route) [ Vdom.text label ]

let header m (p : V1.Principal.t) =
  let project = match Route.project m.route with Some p -> Some p | None -> m.last_project in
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
        | Some proj -> [ nav_link ~current:m.route (Route.Tree proj) "Tasks"; nav_link ~current:m.route Route.Inbox "Inbox" ]
        | None -> [ nav_link ~current:m.route Route.Inbox "Inbox" ]);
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
  | Route.Ready _ | Route.Inbox -> Vdom.elt "p" [ Vdom.text "Not available yet." ]
  | Route.Unknown h -> Vdom.elt "p" [ Vdom.text ("Unknown page " ^ h ^ ". "); Common.link "#/" [ Vdom.text "Home" ] ]

let view m =
  match m.auth with
  | No_token { input; error } -> token_screen input error
  | Checking -> Vdom.div ~a:[ Vdom.class_ "app" ] [ loading ]
  | Signed_in p -> Vdom.div ~a:[ Vdom.class_ "app" ] [ header m p; Vdom.elt "main" [ page m ] ]

let app flags = Vdom.app ~init:(init flags) ~update ~view ()
