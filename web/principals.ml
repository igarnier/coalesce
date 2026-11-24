(* The Principals tab of the Agents area (#/agents/principals, SPEC
   §10.2): who can act on the server, humans and agents, with their
   sponsor, profile and presence; and setting an agent up without the CLI.
   Server admins add principals (POST /principals), an agent with its
   profile (§9.2, Profiles), and in the same flow create its first API
   token; memberships are set on the projects' side. An agent's profile is
   changed on its row, by server admins and its sponsor. A token is shown once,
   with the config file that uses it (server, token, project) and a copy
   button. Tokens are listed (ids and names only) and revoked by server
   admins, and by each principal for its own (§9.2). Pure: writes are Api
   commands, the copy an Effects one, that app.ml lifts. *)

open Coalesce_core
open Coalesce_api

type form = { handle : string; kind : V1.Principal.kind; display_name : string; sponsor : string; profile : string }
type field = Handle | Kind | Display_name | Sponsor | Token_name | Profile

type t = {
  me : V1.Principal.t;
  origin : string;  (** the server's URL, for the config file *)
  project : (string * V1.Role.t) option;  (** the current project and the caller's role there *)
  principals : V1.Principal.t list option;
  load_error : string option;
  form : form;
  adding : bool;  (** the add form is open *)
  added : Handle.t option;  (** just added: offered membership and a token *)
  profiles : V1.Profile.t list;  (** to choose from *)
  projects : (string * V1.Role.t) list;  (** the caller's projects and roles there *)
  memberships : (string * V1.Member.t list) list;  (** each of those projects' members *)
  add_choice : (Handle.t * (string * string)) list;  (** per principal: the project and role chosen to add it to *)
  tokens_of : Handle.t option;  (** whose tokens are shown *)
  tokens : V1.Token_info.t list option;
  token_name : string;
  secret : (Handle.t * string) option;  (** a token just created: shown once *)
  config_project : string option;  (** the project its config file names *)
  disabling : (Handle.t * string) option;  (** the disable prompt: whom, and who takes its open tasks *)
  busy : bool;
  error : string option;
  notice : (string * string list) option;  (** a success with something to say (what disabling left), one line per project *)
}

type msg =
  | Got_principals of (V1.Principal.t list, Api.error) result
  | Refresh
  | Set of field * string
  | Open_add
  | Add
  | Added of (V1.Principal.t, Api.error) result
  | Got_profiles of (V1.Profile.t list, Api.error) result
  | Got_members of string * (V1.Member.t list, Api.error) result
  | Set_membership of string * Handle.t * string  (** a role, or "remove" *)
  | Membership_done of string * (unit, Api.error) result
  | Choose_add of Handle.t * string * string  (** principal, project, role *)
  | Set_projects of (string * V1.Role.t) list
      (** the caller's projects, once known (they may arrive after the tab
          opened, e.g. on a reload): their members are fetched *)
  | Add_to of Handle.t * string * string
  | Set_profile of Handle.t * string  (** "" : none *)
  | Profile_set of (V1.Principal.t, Api.error) result
  | Show_tokens of Handle.t
  | Hide_tokens
  | Got_tokens of Handle.t * (V1.Token_info.t list, Api.error) result
  | Create_token of Handle.t
  | Token_created of Handle.t * (string * string, Api.error) result
  | Revoke of Handle.t * string
  | Revoked of Handle.t * (unit, Api.error) result
  | Copy of string
  | Dismiss_secret
  | Set_config_project of string  (** "" : none *)
  | Ask_disable of Handle.t
  | Disable_input of string  (** who takes its open tasks *)
  | Disable_confirm
  | Disable_cancel
  | Enable of Handle.t
  | Disabled_set of (V1.Principal.t * V1.Principal.left list * Handle.t list, Api.error) result

let empty_form (me : V1.Principal.t) =
  { handle = ""; kind = V1.Principal.Agent; display_name = ""; sponsor = Handle.to_string me.handle; profile = "" }

let fetch_profiles = Api.Http (Api.get [ "profiles" ], fun r -> Got_profiles (Api.decode (J.get_list V1.Profile.of_json) r))

let fetch = Api.Http (Api.get [ "principals" ], fun r -> Got_principals (Api.decode (J.get_list V1.Principal.of_json) r))

let fetch_tokens h =
  Api.Http
    (Api.get [ "principals"; Handle.to_string h; "tokens" ], fun r -> Got_tokens (h, Api.decode (J.get_list V1.Token_info.of_json) r))

let fetch_members p = Api.Http (Api.members p, fun r -> Got_members (p, Api.decode (J.get_list V1.Member.of_json) r))

let init ?(projects = []) ~me ~origin ~project () =
  ( {
      me;
      origin;
      project;
      principals = None;
      load_error = None;
      form = empty_form me;
      adding = false;
      added = None;
      profiles = [];
      projects;
      memberships = [];
      add_choice = [];
      tokens_of = None;
      tokens = None;
      token_name = "";
      secret = None;
      config_project = None;
      disabling = None;
      busy = false;
      error = None;
      notice = None;
    },
    fetch :: fetch_profiles :: List.map (fun (p, _) -> fetch_members p) projects )

(* Who may manage [h]'s tokens: server admins, and [h] itself. *)
(* Who may list and revoke a principal's tokens, and who may create them
   (the server's rule, Auth.token_access; its 403 stays authoritative):
   listing and revoking, itself, a server admin, or an agent's sponsor;
   creating, a server admin, an agent's sponsor, or a human for itself,
   never an agent for itself. *)
let sponsors m (p : V1.Principal.t) =
  p.kind = V1.Principal.Agent && match p.sponsor with Some s -> Handle.equal s m.me.handle | None -> false

let can_manage_tokens m (p : V1.Principal.t) = m.me.server_admin || Handle.equal m.me.handle p.handle || sponsors m p
let can_create_tokens m (p : V1.Principal.t) =
  let self = Handle.equal m.me.handle p.handle in
  (not (self && m.me.kind = V1.Principal.Agent)) && (m.me.server_admin || sponsors m p || self)

(** The config file of a token: what `COALESCE_CONFIG` names. Without a
    project, a commented line says to set one: most commands, and the MCP
    server, need it. *)
let config m secret =
  Printf.sprintf "server = %S\ntoken = %S\n%s" m.origin secret
    (match m.config_project with
    | Some p -> Printf.sprintf "project = %S\n" p
    | None -> "# project = \"…\"   (set the project it works on: most commands and the MCP server need one)\n")

(* The projects to offer for [h]'s config file: those it belongs to
   first, then the caller's others. *)
let config_projects m h =
  let mine = List.map fst m.projects in
  let member p =
    match List.assoc_opt p m.memberships with
    | Some l -> List.exists (fun (x : V1.Member.t) -> Handle.equal x.handle h) l
    | None -> false
  in
  List.filter member mine @ List.filter (fun p -> not (member p)) mine

(* The project preselected: [h]'s only one, else the page's current one,
   else none. *)
let default_config_project m h =
  match
    List.filter
      (fun (p, l) -> List.mem_assoc p m.projects && List.exists (fun (x : V1.Member.t) -> Handle.equal x.handle h) l)
      m.memberships
  with
  | [ (p, _) ] -> Some p
  | _ -> Option.map fst m.project

(* A write whose answer has nothing we need (a 204 has no body at all):
   only its status counts. *)
let ignore_body (r : Api.response) = if Api.ok r then Ok () else Error (Api.error_of_response r)

(* Set [h]'s role in project [p] ("remove": take it out of the project). *)
let update_membership m (p, h, role) =
  let done_ r = Membership_done (p, if Api.ok r then Ok () else Error (Api.error_of_response r)) in
  ( { m with busy = true; error = None; notice = None },
    [
      (if role = "remove" then Api.Http (Api.request Api.DELETE [ "projects"; p; "members"; Handle.to_string h ], done_)
       else
         Api.Http
           (Api.request Api.PUT [ "projects"; p; "members"; Handle.to_string h ] ~body:(Api.Json (`Assoc [ ("role", `String role) ])), done_));
    ] )

let update m = function
  | Got_principals (Ok l) -> ({ m with principals = Some l; load_error = None }, [])
  | Got_principals (Error e) -> ({ m with load_error = Some (Api.describe e) }, [])
  | Refresh ->
      ( m,
        (fetch :: fetch_profiles :: List.map (fun (p, _) -> fetch_members p) m.projects)
        @ match m.tokens_of with Some h -> [ fetch_tokens h ] | None -> [] )
  | Got_profiles (Ok l) -> ({ m with profiles = l }, [])
  | Got_members (p, Ok l) -> ({ m with memberships = (p, l) :: List.remove_assoc p m.memberships }, [])
  | Got_members (_, Error _) -> (m, [])
  | Set_membership (p, h, role) -> update_membership m (p, h, role)
  | Set_projects projects ->
      let fresh = List.filter (fun (p, _) -> not (List.mem_assoc p m.projects)) projects in
      ({ m with projects }, List.map (fun (p, _) -> fetch_members p) fresh)
  | Choose_add (h, proj, role) -> ({ m with add_choice = (h, (proj, role)) :: List.remove_assoc h m.add_choice }, [])
  | Add_to (_, "", _) -> (m, [])
  | Add_to (h, proj, role) -> update_membership { m with add_choice = List.remove_assoc h m.add_choice } (proj, h, role)
  | Membership_done (p, Ok ()) -> ({ m with busy = false }, [ fetch_members p ])
  | Membership_done (p, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [ fetch_members p ])
  | Got_profiles (Error _) -> (m, [])
  | Set_profile (h, name) ->
      ( { m with busy = true; error = None; notice = None },
        [
          Api.Http
            ( Api.request Api.PATCH [ "principals"; Handle.to_string h ]
                ~body:(Api.Json (`Assoc [ ("profile", if name = "" then `Null else `String name) ])),
              fun r -> Profile_set (Api.decode V1.Principal.of_json r) );
        ] )
  | Profile_set (Ok _) -> ({ m with busy = false }, [ fetch ])
  | Profile_set (Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])
  | Set (f, v) ->
      let form = m.form in
      ( (match f with
        | Handle -> { m with form = { form with handle = v } }
        | Kind -> { m with form = { form with kind = (if v = "human" then V1.Principal.Human else V1.Principal.Agent) } }
        | Display_name -> { m with form = { form with display_name = v } }
        | Sponsor -> { m with form = { form with sponsor = v } }
        | Profile -> { m with form = { form with profile = v } }
        | Token_name -> { m with token_name = v }),
        [] )
  | Open_add -> ({ m with adding = true; added = None; error = None }, [])
  | (Add | Create_token _ | Revoke _) when m.busy -> (m, [])
  | Add -> (
      let f = m.form in
      match Handle.of_string (String.trim f.handle) with
      | Error _ when String.trim f.handle = "" -> ({ m with error = Some "A handle is required." }, [])
      | Error e -> ({ m with error = Some e }, [])
      | Ok h ->
          let fields =
            [ ("handle", `String (Handle.to_string h)); ("kind", `String (V1.Principal.kind_to_string f.kind)) ]
            @ (if String.trim f.display_name = "" then [] else [ ("display_name", `String (String.trim f.display_name)) ])
            @ (if f.kind = V1.Principal.Agent && f.sponsor <> "" then [ ("sponsor", `String f.sponsor) ] else [])
            @ if f.kind = V1.Principal.Agent && f.profile <> "" then [ ("profile", `String f.profile) ] else []
          in
          ( { m with busy = true; error = None; notice = None },
            [
              Api.Http
                (Api.request Api.POST [ "principals" ] ~body:(Api.Json (`Assoc fields)), fun r ->
                  Added (Api.decode V1.Principal.of_json r));
            ] ))
  | Added (Ok p) ->
      ( {
          m with
          busy = false;
          adding = false;
          added = Some p.handle;
          form = empty_form m.me;
          principals = Some (Option.value m.principals ~default:[] @ [ p ]);
        },
        [ fetch ] )
  | Added (Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])
  | Ask_disable h -> ({ m with disabling = Some (h, ""); error = None }, [])
  | Disable_input k -> ({ m with disabling = Option.map (fun (h, _) -> (h, k)) m.disabling }, [])
  | Disable_cancel -> ({ m with disabling = None }, [])
  | Disable_confirm | Enable _ when m.busy -> (m, [])
  | Disable_confirm -> (
      match m.disabling with
      | None -> (m, [])
      | Some (h, k) ->
          (* SPEC §1.3: it leaves every project; its open tasks to [k]. *)
          let fields = [ ("disabled", `Bool true) ] @ if String.trim k = "" then [] else [ ("reassign_to", `String (String.trim k)) ] in
          ( { m with busy = true; error = None; notice = None },
            [
              Api.Http
                ( Api.request Api.PATCH [ "principals"; Handle.to_string h ] ~body:(Api.Json (`Assoc fields)),
                  fun r -> Disabled_set (Api.decode V1.Principal.disabled_of_json r) );
            ] ))
  | Enable h ->
      ( { m with busy = true; error = None; notice = None },
        [
          Api.Http
            ( Api.request Api.PATCH [ "principals"; Handle.to_string h ] ~body:(Api.Json (`Assoc [ ("disabled", `Bool false) ])),
              fun r -> Disabled_set (Api.decode V1.Principal.disabled_of_json r) );
        ] )
  | Disabled_set (Ok (_, [], [])) -> ({ m with busy = false; disabling = None }, [ fetch ])
  | Disabled_set (Ok (p, left, unsponsored)) ->
      (* Disabled; what it left, and the agents it sponsored, said (SPEC
         §1.3). *)
      ( {
          m with
          busy = false;
          disabling = None;
          notice =
            Some
              ( Handle.to_string p.handle ^ " is disabled. Left:",
                List.map V1.Principal.describe_left left @ Option.to_list (V1.Principal.describe_unsponsored unsponsored) );
        },
        [ fetch ] )
  | Disabled_set (Error e) ->
      (* Refused (not a server admin, oneself): the prompt stays. *)
      ({ m with busy = false; error = Some (Api.describe e) }, [])
  | Show_tokens h -> ({ m with tokens_of = Some h; tokens = None; token_name = ""; error = None }, [ fetch_tokens h ])
  | Hide_tokens -> ({ m with tokens_of = None; tokens = None }, [])
  | Got_tokens (h, Ok l) when m.tokens_of = Some h -> ({ m with tokens = Some l }, [])
  | Got_tokens (h, Error e) when m.tokens_of = Some h -> ({ m with error = Some (Api.describe e) }, [])
  | Got_tokens _ -> (m, [])
  | Create_token h ->
      let name = String.trim m.token_name in
      ( { m with busy = true; error = None; secret = None },
        [
          Api.Http
            ( Api.request Api.POST [ "principals"; Handle.to_string h; "tokens" ]
                ~body:(Api.Json (`Assoc (if name = "" then [] else [ ("name", `String name) ]))),
              fun r ->
                Token_created
                  (h, Api.decode (fun j -> (J.req "id" J.get_string j, J.req "token" J.get_string j)) r) );
        ] )
  | Token_created (h, Ok (_, secret)) ->
      (* Its tokens shown, the new one listed; the secret only here. *)
      ( { m with busy = false; secret = Some (h, secret); tokens_of = Some h; token_name = ""; config_project = default_config_project m h },
        [ fetch_tokens h ] )
  | Token_created (_, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])
  | Revoke (h, id) ->
      ( { m with busy = true; error = None; notice = None },
        [ Api.Http (Api.request Api.DELETE [ "principals"; Handle.to_string h; "tokens"; id ], fun r -> Revoked (h, ignore_body r)) ] )
  | Revoked (h, Ok ()) -> ({ m with busy = false }, [ fetch_tokens h ])
  | Revoked (_, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])
  | Copy text -> (m, [ Effects.Copy text ])
  | Dismiss_secret -> ({ m with secret = None }, [])
  | Set_config_project p -> ({ m with config_project = (if p = "" then None else Some p) }, [])

(* ---------- View ---------- *)

let button ?(cls = "") ?(disabled = false) label msg =
  Vdom.elt "button" ~a:[ Vdom.type_button; Vdom.class_ cls; Vdom.disabled disabled; Vdom.onclick (fun _ -> msg) ] [ Vdom.text label ]

let input ~cls ~label ?(placeholder = "") value f =
  Vdom.elt "label"
    ~a:[ Vdom.class_ "field" ]
    [
      Vdom.txt_span label;
      Vdom.input ~a:[ Vdom.class_ cls; Vdom.value value; Vdom.attr "placeholder" placeholder; Vdom.oninput (fun s -> Set (f, s)) ] [];
    ]

let presence_of presence (p : V1.Principal.t) =
  match List.find_opt (fun (x : V1.Presence.t) -> Handle.equal x.handle p.handle) presence with
  | Some x when x.online -> Vdom.txt_span ~a:[ Vdom.class_ "presence online" ] ("online: " ^ x.host)
  | Some x -> Vdom.txt_span ~a:[ Vdom.class_ "presence offline" ] ("offline since " ^ Common.time x.last_seen)
  | None -> Vdom.text ""

let secret_box m h secret =
  let cfg = config m secret in
  Vdom.div
    ~a:[ Vdom.class_ "secret" ]
    [
      Vdom.elt "p"
        [
          Vdom.elt "strong" [ Vdom.text ("A new token for " ^ Handle.to_string h ^ ".") ];
          Vdom.text " It is shown once: copy it now. As a config file (point COALESCE_CONFIG at it, mode 600):";
        ];
      Vdom.elt "label"
        ~a:[ Vdom.class_ "field config-project" ]
        [
          Vdom.txt_span "Its project";
          Vdom.elt "select"
            ~a:[ Vdom.class_ "config-project-select"; Vdom.onchange (fun v -> Set_config_project v) ]
            (Vdom.elt "option" ~a:[ Vdom.value ""; Vdom.bool_prop "selected" (m.config_project = None) ] [ Vdom.text "(none: set it in the file)" ]
            :: List.map
                 (fun p -> Vdom.elt "option" ~a:[ Vdom.value p; Vdom.bool_prop "selected" (m.config_project = Some p) ] [ Vdom.text p ])
                 (config_projects m h));
        ];
      Vdom.elt "pre" ~a:[ Vdom.class_ "config" ] [ Vdom.text cfg ];
      Vdom.div
        ~a:[ Vdom.class_ "buttons" ]
        [
          button ~cls:"primary copy-config" "Copy the config" (Copy cfg);
          button ~cls:"copy-token" "Copy the token only" (Copy secret);
          button ~cls:"link dismiss" "Done" Dismiss_secret;
        ];
    ]

let tokens_box m h =
  Vdom.div
    ~a:[ Vdom.class_ "tokens" ]
    [
      (match m.tokens with
      | None -> Vdom.elt "p" ~a:[ Vdom.class_ "loading" ] [ Vdom.text "Loading…" ]
      | Some [] -> Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text "No token." ]
      | Some l ->
          Vdom.elt "ul"
            (List.map
               (fun (tk : V1.Token_info.t) ->
                 Vdom.elt "li" ~key:tk.id
                   [
                     Vdom.elt "code" [ Vdom.text tk.id ];
                     Vdom.text (if tk.name = "" then "" else " " ^ tk.name);
                     Vdom.txt_span ~a:[ Vdom.class_ "muted" ]
                       (" created " ^ Common.time tk.created_at
                       ^ match tk.expires_at with Some e -> ", expires " ^ Common.time e | None -> "");
                     Vdom.text " ";
                     button ~cls:"link revoke" ~disabled:m.busy "Revoke" (Revoke (h, tk.id));
                   ])
               l));
      (if
         match Option.bind m.principals (List.find_opt (fun (p : V1.Principal.t) -> Handle.equal p.handle h)) with
         | Some p -> can_create_tokens m p
         | None -> false
       then
         Vdom.div
           ~a:[ Vdom.class_ "buttons" ]
           [
             input ~cls:"token-name" ~label:"Name (optional)" ~placeholder:"laptop, sandbox host…" m.token_name Token_name;
             button ~cls:"primary create-token" ~disabled:m.busy "Create a token" (Create_token h);
           ]
       else Vdom.text "");
    ]

(* A select of the profiles, [current] selected; "" is none. *)
let profile_select ~cls m current msg =
  Vdom.elt "select"
    ~a:[ Vdom.class_ cls; Vdom.onchange msg; Vdom.disabled m.busy ]
    (Vdom.elt "option" ~a:[ Vdom.value ""; Vdom.bool_prop "selected" (current = "") ] [ Vdom.text "(none: the host's flags)" ]
    :: List.map
         (fun (x : V1.Profile.t) ->
           Vdom.elt "option" ~a:[ Vdom.value x.name; Vdom.bool_prop "selected" (x.name = current) ] [ Vdom.text x.name ])
         m.profiles)

(* An agent's profile: shown, and changed by server admins or its sponsor. *)
let profile_of m (p : V1.Principal.t) =
  if p.kind <> V1.Principal.Agent then Vdom.text ""
  else
    let current = Option.value p.profile ~default:"" in
    let may = m.me.server_admin || match p.sponsor with Some s -> Handle.equal s m.me.handle | None -> false in
    if may then
      Vdom.elt "label"
        ~a:[ Vdom.class_ "profile-of" ]
        [ Vdom.text " profile "; profile_select ~cls:"set-profile" m current (fun v -> Set_profile (p.handle, v)) ]
    else Vdom.txt_span ~a:[ Vdom.class_ "muted profile-of" ] (" profile " ^ if current = "" then "none" else current)

(* The projects [p] is a member of, as a small table: one row per project
   (its name, linking to its settings; its role; Remove), editable in the
   projects the caller administers; then a separate form adding it to one
   of those. *)
let projects_of m (p : V1.Principal.t) =
  let admin_of proj = m.me.server_admin || List.assoc_opt proj m.projects = Some V1.Role.Admin in
  let roles = [ "viewer"; "member"; "admin" ] in
  let role_options selected =
    List.map (fun r -> Vdom.elt "option" ~a:[ Vdom.value r; Vdom.bool_prop "selected" (r = selected) ] [ Vdom.text r ]) roles
  in
  let theirs =
    List.filter_map
      (fun (proj, members) ->
        Option.map (fun (x : V1.Member.t) -> (proj, V1.Role.to_string x.role))
          (List.find_opt (fun (x : V1.Member.t) -> Handle.equal x.handle p.handle) members))
      (List.sort compare m.memberships)
  in
  let addable = List.filter (fun (proj, _) -> admin_of proj && not (List.mem_assoc proj theirs)) (List.sort compare m.projects) in
  let add_proj, add_role =
    match List.assoc_opt p.handle m.add_choice with
    | Some (proj, role) when List.mem_assoc proj addable -> (proj, role)
    | Some (_, role) -> ((match addable with (proj, _) :: _ -> proj | [] -> ""), role)
    | None -> ((match addable with (proj, _) :: _ -> proj | [] -> ""), "member")
  in
  Vdom.div
    ~a:[ Vdom.class_ "projects-of" ]
    [
      (match theirs with
      | [] -> Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text "Member of no project." ]
      | l ->
          Vdom.elt "table"
            ~a:[ Vdom.class_ "memberships" ]
            [
              Vdom.elt "tbody"
                (List.map
                   (fun (proj, role) ->
                     Vdom.elt "tr" ~key:proj
                       ~a:[ Vdom.class_ "membership"; Vdom.attr "data-project" proj ]
                       [
                         Vdom.elt "td" [ Common.link (Route.to_hash (Route.Settings proj)) [ Vdom.text proj ] ];
                         Vdom.elt "td"
                           [
                             (if admin_of proj then
                                Vdom.elt "select"
                                  ~a:[ Vdom.class_ "membership-role"; Vdom.disabled m.busy; Vdom.onchange (fun v -> Set_membership (proj, p.handle, v)) ]
                                  (role_options role)
                              else Vdom.txt_span ~a:[ Vdom.class_ "muted" ] role);
                           ];
                         Vdom.elt "td"
                           [
                             (if admin_of proj then
                                Vdom.elt "button"
                                  ~a:[ Vdom.type_button; Vdom.class_ "link remove-membership"; Vdom.disabled m.busy; Vdom.onclick (fun _ -> Set_membership (proj, p.handle, "remove")) ]
                                  [ Vdom.text "Remove" ]
                              else Vdom.text "");
                           ];
                       ])
                   l);
            ]);
      (match addable with
      | [] -> Vdom.text ""
      | l ->
          Vdom.elt "form"
            ~a:[ Vdom.class_ "add-to-project"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some (Add_to (p.handle, add_proj, add_role)))) ]
            [
              Vdom.txt_span ~a:[ Vdom.class_ "muted" ] "Add to ";
              Vdom.elt "select"
                ~a:[ Vdom.class_ "add-to-project-name"; Vdom.onchange (fun v -> Choose_add (p.handle, v, add_role)) ]
                (List.map (fun (proj, _) -> Vdom.elt "option" ~a:[ Vdom.value proj; Vdom.bool_prop "selected" (proj = add_proj) ] [ Vdom.text proj ]) l);
              Vdom.txt_span ~a:[ Vdom.class_ "muted" ] " as ";
              Vdom.elt "select" ~a:[ Vdom.class_ "add-to-project-role"; Vdom.onchange (fun v -> Choose_add (p.handle, add_proj, v)) ] (role_options add_role);
              Vdom.text " ";
              Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.disabled m.busy ] [ Vdom.text "Add" ];
            ]);
    ]

let row m ~presence (p : V1.Principal.t) =
  let shown = m.tokens_of = Some p.handle in
  Vdom.elt "li" ~key:(Handle.to_string p.handle)
    ~a:[ Vdom.class_ "principal"; Vdom.attr "data-handle" (Handle.to_string p.handle) ]
    ([
       Vdom.div
         ~a:[ Vdom.class_ "principal-head" ]
         [
           Vdom.elt "strong" [ Vdom.text (Handle.to_string p.handle) ];
           Vdom.txt_span ~a:[ Vdom.class_ "kind" ] (" " ^ V1.Principal.kind_to_string p.kind);
           (if p.display_name = "" then Vdom.text "" else Vdom.txt_span ~a:[ Vdom.class_ "muted" ] (" " ^ p.display_name));
           (match p.sponsor with Some s -> Vdom.txt_span ~a:[ Vdom.class_ "muted" ] (", sponsored by " ^ Handle.to_string s) | None -> Vdom.text "");
           (* An enabled agent whose sponsor is disabled (or gone): nobody
              answers for it until a server admin gives it another. *)
           (let unsponsored =
              p.kind = V1.Principal.Agent && (not p.disabled)
              &&
              match p.sponsor with
              | None -> true
              | Some s -> (
                  match Option.bind m.principals (List.find_opt (fun (x : V1.Principal.t) -> Handle.equal x.handle s)) with
                  | Some sp -> sp.disabled
                  | None -> m.principals <> None)
            in
            if unsponsored then Vdom.txt_span ~a:[ Vdom.class_ "badge warning" ] "no enabled sponsor" else Vdom.text "");
           (match p.github with
           | Some g -> Vdom.txt_span ~a:[ Vdom.class_ "muted github" ] (", GitHub " ^ g)
           | None -> Vdom.text "");
           (if p.server_admin then Vdom.txt_span ~a:[ Vdom.class_ "badge" ] "server admin" else Vdom.text "");
           (if p.disabled then Vdom.txt_span ~a:[ Vdom.class_ "badge" ] "disabled" else Vdom.text "");
           profile_of m p;
           Vdom.text " ";
           presence_of presence p;
           (if can_manage_tokens m p then
              if shown then button ~cls:"link" "Hide tokens" Hide_tokens else button ~cls:"link show-tokens" "Tokens" (Show_tokens p.handle)
            else Vdom.text "");
           (if m.me.server_admin && not (Handle.equal p.handle m.me.handle) then
              if p.disabled then button ~cls:"link enable" ~disabled:m.busy "Enable" (Enable p.handle)
              else button ~cls:"link disable" ~disabled:m.busy "Disable…" (Ask_disable p.handle)
            else Vdom.text "");
         ];
       projects_of m p;
     ]
    @ (match m.disabling with
      | Some (h, k) when Handle.equal h p.handle ->
          [
            Vdom.elt "form"
              ~a:[ Vdom.class_ "disable-prompt"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Disable_confirm)) ]
              [
                Vdom.txt_span
                  "Disabled at once, its access stops; then it leaves every project: it stops watching and reviewing, \
                   its questions go back to their askers. Who takes its open tasks (a handle, optional: empty, they \
                   stay its own until assigned)?";
                Vdom.input ~a:[ Vdom.class_ "reassign-to"; Vdom.value k; Vdom.oninput (fun s -> Disable_input s) ] [];
                Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary danger"; Vdom.disabled m.busy ] [ Vdom.text "Disable" ];
                button "Back" Disable_cancel;
              ];
          ]
      | _ -> [])
    @ (match m.secret with Some (h, s) when Handle.equal h p.handle -> [ secret_box m h s ] | _ -> [])
    @ if shown then [ tokens_box m p.handle ] else [])

let add_form m =
  let f = m.form in
  let humans =
    List.filter (fun (p : V1.Principal.t) -> p.kind = V1.Principal.Human) (Option.value m.principals ~default:[])
  in
  Vdom.elt "form"
    ~a:[ Vdom.class_ "edit add-principal"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Add)) ]
    [
      Vdom.div
        ~a:[ Vdom.class_ "row-fields" ]
        [
          input ~cls:"edit-handle" ~label:"Handle" ~placeholder:"claude-sandbox" f.handle Handle;
          Vdom.elt "label"
            ~a:[ Vdom.class_ "field" ]
            [
              Vdom.txt_span "Kind";
              Vdom.elt "select"
                ~a:[ Vdom.class_ "edit-kind"; Vdom.onchange (fun s -> Set (Kind, s)) ]
                (List.map
                   (fun (k, l) -> Vdom.elt "option" ~a:[ Vdom.value k; Vdom.bool_prop "selected" (V1.Principal.kind_to_string f.kind = k) ] [ Vdom.text l ])
                   [ ("agent", "agent"); ("human", "human") ]);
            ];
          input ~cls:"edit-display-name" ~label:"Display name (optional)" f.display_name Display_name;
          (if f.kind = V1.Principal.Agent then
             Vdom.elt "label"
               ~a:[ Vdom.class_ "field" ]
               [
                 Vdom.txt_span "Sponsor";
                 Vdom.elt "select"
                   ~a:[ Vdom.class_ "edit-sponsor"; Vdom.onchange (fun s -> Set (Sponsor, s)) ]
                   (List.map
                      (fun (p : V1.Principal.t) ->
                        let h = Handle.to_string p.handle in
                        Vdom.elt "option" ~a:[ Vdom.value h; Vdom.bool_prop "selected" (h = f.sponsor) ] [ Vdom.text h ])
                      humans);
               ]
           else Vdom.text "");
          (if f.kind = V1.Principal.Agent then
             Vdom.elt "label"
               ~a:[ Vdom.class_ "field" ]
               [ Vdom.txt_span "Profile (how it runs)"; profile_select ~cls:"edit-profile" m f.profile (fun s -> Set (Profile, s)) ]
           else Vdom.text "");
        ];
      Vdom.div
        ~a:[ Vdom.class_ "buttons" ]
        [ Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary"; Vdom.disabled m.busy ] [ Vdom.text "Add" ] ];
    ]

(* After adding: the next steps of setting it up. *)
let next_steps m h =
  let hs = Handle.to_string h in
  Vdom.div
    ~a:[ Vdom.class_ "next-steps" ]
    [
      Vdom.elt "p" [ Vdom.text (hs ^ " is added. Next:") ];
      Vdom.div
        ~a:[ Vdom.class_ "buttons" ]
        [
          button ~cls:"primary create-first-token" ~disabled:m.busy "Create its token" (Create_token h);
          Vdom.txt_span ~a:[ Vdom.class_ "muted" ] "Add it to projects from their settings (Members).";
        ];
    ]

let view ~presence m =
  Vdom.div
    ~a:[ Vdom.class_ "principals" ]
    [
      Vdom.elt "h2"
        [
          Vdom.text "Principals";
          (if m.me.server_admin && not m.adding then button ~cls:"open-add" "Add a principal" Open_add else Vdom.text "");
        ];
      (if m.adding then add_form m else Vdom.text "");
      (match m.added with Some h when m.secret = None || Option.map fst m.secret <> Some h -> next_steps m h | _ -> Vdom.text "");
      Common.error_line m.error;
      (match m.notice with
      | Some (n, lines) ->
          Vdom.div ~a:[ Vdom.class_ "notice" ]
            [ Vdom.elt "p" [ Vdom.text n ]; Vdom.elt "ul" (List.map (fun l -> Vdom.elt "li" [ Vdom.text l ]) lines) ]
      | None -> Vdom.text "");
      (match (m.principals, m.load_error) with
      | _, Some e -> Common.error_line (Some e)
      | None, None -> Vdom.elt "p" ~a:[ Vdom.class_ "loading" ] [ Vdom.text "Loading…" ]
      | Some l, None ->
          let l = List.sort (fun (a : V1.Principal.t) (b : V1.Principal.t) -> Handle.compare a.handle b.handle) l in
          Vdom.elt "ul" ~a:[ Vdom.class_ "principal-list" ] (List.map (row m ~presence) l));
    ]
