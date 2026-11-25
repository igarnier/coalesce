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
  refused : int;
      (** refusals so far: the key of the role and profile selects, so that
          after one they are made again from the stored value (frpf4jfv) *)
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
  leaving : (string * Handle.t * string * string) option;
      (** a membership ending or becoming a viewer, being confirmed: its
          project, whose, "viewer" or "remove", and who takes their open
          tasks ("" : none) (frpf4jfv) *)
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
  | Leaving_choose of string  (** who takes the open tasks *)
  | Leaving_confirm
  | Leaving_cancel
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

(* The profiles to choose from: the valid ones (an invalid one, stored
   before a rule it breaks, is not offered). *)
let fetch_profiles =
  Api.read Api.profiles (fun r ->
      Got_profiles (Result.map (List.filter_map (fun (e : V1.Profile.entry) -> Result.to_option e.profile)) r))

let fetch = Api.read Api.principals (fun r -> Got_principals r)

let fetch_tokens h =
  Api.Http
    (Api.get [ "principals"; Handle.to_string h; "tokens" ], fun r -> Got_tokens (h, Api.decode (J.get_list V1.Token_info.of_json) r))

let fetch_members p = Api.read (Api.members p) (fun r -> Got_members (p, r))

let init ?(projects = []) ~me ~origin ~project () =
  ( {
      me;
      refused = 0;
      leaving = None;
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

(* Set [h]'s role in project [p] ("remove": take it out of the project),
   [reassign_to] taking its open tasks if it leaves. *)
let update_membership ?reassign_to m (p, h, role) =
  let done_ r = Membership_done (p, if Api.ok r then Ok () else Error (Api.error_of_response r)) in
  ( { m with busy = true; error = None; notice = None },
    [
      Api.Http
        ((if role = "remove" then Api.remove_member ?reassign_to p h else Api.set_role ?reassign_to p h role), done_);
    ] )

(* Who may take [h]'s open tasks in [p] when it leaves: the server's rule
   (Membership.can_leave), a member or admin of [p], not disabled, not [h]
   itself (frpf4jfv). *)
let eligible m p h =
  let disabled k =
    match m.principals with
    | Some l -> List.exists (fun (x : V1.Principal.t) -> Handle.equal x.handle k && x.disabled) l
    | None -> false
  in
  match List.assoc_opt p m.memberships with
  | Some members ->
      List.filter_map
        (fun (x : V1.Member.t) ->
          match x.role with
          | (V1.Role.Member | V1.Role.Admin) when (not (Handle.equal x.handle h)) && not (disabled x.handle) -> Some x.handle
          | _ -> None)
        members
  | None -> []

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
  (* Becoming a viewer or leaving: who takes the open tasks, asked first
     (frpf4jfv); its refusal is shown beside the choice. *)
  | Set_membership (p, h, (("viewer" | "remove") as how)) -> ({ m with leaving = Some (p, h, how, ""); error = None }, [])
  | Set_membership (p, h, role) -> update_membership m (p, h, role)
  | Leaving_choose k -> ({ m with leaving = Option.map (fun (p, h, how, _) -> (p, h, how, k)) m.leaving }, [])
  | Leaving_confirm when m.busy -> (m, [])
  | Leaving_confirm -> (
      match m.leaving with
      | Some (p, h, how, k) -> update_membership ?reassign_to:(if k = "" then None else Some k) m (p, h, how)
      | None -> (m, []))
  | Leaving_cancel -> ({ m with leaving = None; error = None; refused = m.refused + 1 }, [])
  | Set_projects projects ->
      let fresh = List.filter (fun (p, _) -> not (List.mem_assoc p m.projects)) projects in
      ({ m with projects }, List.map (fun (p, _) -> fetch_members p) fresh)
  | Choose_add (h, proj, role) -> ({ m with add_choice = (h, (proj, role)) :: List.remove_assoc h m.add_choice }, [])
  | Add_to (_, "", _) -> (m, [])
  | Add_to (h, proj, role) -> update_membership { m with add_choice = List.remove_assoc h m.add_choice } (proj, h, role)
  | Membership_done (p, Ok ()) -> ({ m with busy = false; leaving = None }, [ fetch_members p ])
  | Membership_done (p, Error e) ->
      ({ m with busy = false; error = Some (Api.describe e); refused = m.refused + 1 }, [ fetch_members p ])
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
  | Profile_set (Error e) -> ({ m with busy = false; error = Some (Api.describe e); refused = m.refused + 1 }, [])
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
  Dom.elt "button" ~a:[ Dom.type_button; Dom.class_ cls; Dom.disabled disabled; Dom.onclick (fun _ -> msg) ] [ Dom.text label ]

let input ~cls ~label ?(placeholder = "") value f =
  Dom.elt "label"
    ~a:[ Dom.class_ "field" ]
    [
      Dom.txt_span label;
      Dom.input ~a:[ Dom.class_ cls; Dom.value value; Dom.attr "placeholder" placeholder; Dom.oninput (fun s -> Set (f, s)) ] [];
    ]

let presence_of presence (p : V1.Principal.t) =
  match List.find_opt (fun (x : V1.Presence.t) -> Handle.equal x.handle p.handle) presence with
  | Some x when x.online -> Dom.txt_span ~a:[ Dom.class_ "presence online" ] ("online: " ^ x.host)
  | Some x -> Dom.txt_span ~a:[ Dom.class_ "presence offline" ] ("offline since " ^ Common.time x.last_seen)
  | None -> Dom.text ""

let secret_box m h secret =
  let cfg = config m secret in
  Dom.div
    ~a:[ Dom.class_ "secret" ]
    [
      Dom.elt "p"
        [
          Dom.elt "strong" [ Dom.text ("A new token for " ^ Handle.to_string h ^ ".") ];
          Dom.text " It is shown once: copy it now. As a config file (point COALESCE_CONFIG at it, mode 600):";
        ];
      Dom.elt "label"
        ~a:[ Dom.class_ "field config-project" ]
        [
          Dom.txt_span "Its project";
          Dom.elt "select"
            ~a:[ Dom.class_ "config-project-select"; Dom.onchange (fun v -> Set_config_project v) ]
            (Dom.elt "option" ~a:[ Dom.value ""; Dom.bool_prop "selected" (m.config_project = None) ] [ Dom.text "(none: set it in the file)" ]
            :: List.map
                 (fun p -> Dom.elt "option" ~a:[ Dom.value p; Dom.bool_prop "selected" (m.config_project = Some p) ] [ Dom.text p ])
                 (config_projects m h));
        ];
      Dom.elt "pre" ~a:[ Dom.class_ "config" ] [ Dom.text cfg ];
      Dom.div
        ~a:[ Dom.class_ "buttons" ]
        [
          button ~cls:"primary copy-config" "Copy the config" (Copy cfg);
          button ~cls:"copy-token" "Copy the token only" (Copy secret);
          button ~cls:"link dismiss" "Done" Dismiss_secret;
        ];
    ]

let tokens_box m (p : V1.Principal.t) =
  let h = p.handle in
  Dom.div
    ~a:[ Dom.class_ "tokens" ]
    [
      (match m.tokens with
      | None -> Dom.elt "p" ~a:[ Dom.class_ "loading" ] [ Dom.text "Loading…" ]
      | Some [] -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "No token." ]
      | Some l ->
          Dom.elt "ul"
            (List.map
               (fun (tk : V1.Token_info.t) ->
                 Dom.elt "li" ~key:tk.id
                   [
                     Dom.elt "code" [ Dom.text tk.id ];
                     Dom.text (if tk.name = "" then "" else " " ^ tk.name);
                     Dom.txt_span ~a:[ Dom.class_ "muted" ]
                       (" created " ^ Common.time tk.created_at
                       ^ (match tk.expires_at with Some e -> ", expires " ^ Common.time e | None -> "")
                       ^ (match tk.issued_by with Some h -> ", issued by " ^ Handle.to_string h | None -> ", issuer unknown")
                       ^ match V1.Token_info.restriction tk with Some r -> ", " ^ r | None -> "");
                     Dom.text " ";
                     button ~cls:"link revoke" ~disabled:m.busy "Revoke" (Revoke (h, tk.id));
                   ])
               l));
      (if can_create_tokens m p then
         Dom.div
           ~a:[ Dom.class_ "buttons" ]
           [
             input ~cls:"token-name" ~label:"Name (optional)" ~placeholder:"laptop, sandbox host…" m.token_name Token_name;
             button ~cls:"primary create-token" ~disabled:m.busy "Create a token" (Create_token h);
           ]
       else Dom.text "");
    ]

(* A select of the profiles, [current] selected; "" is none. *)
let profile_select ?key ~cls m current msg =
  Dom.elt "select" ?key
    ~a:[ Dom.class_ cls; Dom.onchange msg; Dom.disabled m.busy ]
    (Dom.elt "option" ~a:[ Dom.value ""; Dom.bool_prop "selected" (current = "") ] [ Dom.text "(none: the host's flags)" ]
    :: List.map
         (fun (x : V1.Profile.t) ->
           Dom.elt "option" ~a:[ Dom.value x.name; Dom.bool_prop "selected" (x.name = current) ] [ Dom.text x.name ])
         m.profiles)

(* An agent's profile: shown, and changed by server admins or its sponsor. *)
let profile_of m (p : V1.Principal.t) =
  if p.kind <> V1.Principal.Agent then Dom.text ""
  else
    let current = Option.value p.profile ~default:"" in
    let may = m.me.server_admin || match p.sponsor with Some s -> Handle.equal s m.me.handle | None -> false in
    if may then
      Dom.elt "label"
        ~a:[ Dom.class_ "profile-of" ]
        [ Dom.text " profile "; profile_select
            ~key:(Printf.sprintf "profile-%s-%d" (Handle.to_string p.handle) m.refused)
            ~cls:"set-profile" m current
            (fun v -> Set_profile (p.handle, v)) ]
    else Dom.txt_span ~a:[ Dom.class_ "muted profile-of" ] (" profile " ^ if current = "" then "none" else current)

(* The projects [p] is a member of, as a small table: one row per project
   (its name, linking to its settings; its role; Remove), editable in the
   projects the caller administers; then a separate form adding it to one
   of those. *)
let projects_of m (p : V1.Principal.t) =
  let admin_of proj = m.me.server_admin || List.assoc_opt proj m.projects = Some V1.Role.Admin in
  let roles = [ "viewer"; "member"; "admin" ] in
  let role_options selected =
    List.map (fun r -> Dom.elt "option" ~a:[ Dom.value r; Dom.bool_prop "selected" (r = selected) ] [ Dom.text r ]) roles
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
  Dom.div
    ~a:[ Dom.class_ "projects-of" ]
    [
      (match theirs with
      | [] -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "Member of no project." ]
      | l ->
          Dom.elt "table"
            ~a:[ Dom.class_ "memberships" ]
            [
              Dom.elt "tbody"
                (List.map
                   (fun (proj, role) ->
                     Dom.elt "tr" ~key:proj
                       ~a:[ Dom.class_ "membership"; Dom.attr "data-project" proj ]
                       [
                         Dom.elt "td" [ Common.link (Route.to_hash (Route.Settings proj)) [ Dom.text proj ] ];
                         Dom.elt "td"
                           [
                             (if admin_of proj then
                                Dom.elt "select"
                                  ~key:(Printf.sprintf "membership-%s-%s-%d" proj (Handle.to_string p.handle) m.refused)
                                  ~a:[ Dom.class_ "membership-role"; Dom.disabled m.busy; Dom.onchange (fun v -> Set_membership (proj, p.handle, v)) ]
                                  (role_options role)
                              else Dom.txt_span ~a:[ Dom.class_ "muted" ] role);
                           ];
                         Dom.elt "td"
                           [
                             (if admin_of proj then
                                Dom.elt "button"
                                  ~a:[ Dom.type_button; Dom.class_ "link remove-membership"; Dom.disabled m.busy; Dom.onclick (fun _ -> Set_membership (proj, p.handle, "remove")) ]
                                  [ Dom.text "Remove" ]
                              else Dom.text "");
                           ];
                       ])
                   l);
            ]);
      (match addable with
      | [] -> Dom.text ""
      | l ->
          Dom.elt "form"
            ~a:[ Dom.class_ "add-to-project"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some (Add_to (p.handle, add_proj, add_role)))) ]
            [
              Dom.txt_span ~a:[ Dom.class_ "muted" ] "Add to ";
              Dom.elt "select"
                ~a:[ Dom.class_ "add-to-project-name"; Dom.onchange (fun v -> Choose_add (p.handle, v, add_role)) ]
                (List.map (fun (proj, _) -> Dom.elt "option" ~a:[ Dom.value proj; Dom.bool_prop "selected" (proj = add_proj) ] [ Dom.text proj ]) l);
              Dom.txt_span ~a:[ Dom.class_ "muted" ] " as ";
              Dom.elt "select" ~a:[ Dom.class_ "add-to-project-role"; Dom.onchange (fun v -> Choose_add (p.handle, add_proj, v)) ] (role_options add_role);
              Dom.text " ";
              Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.disabled m.busy ] [ Dom.text "Add" ];
            ]);
      (* Leaving a project, or becoming a viewer there: who takes the open
         tasks, among those the server accepts (frpf4jfv). *)
      (match m.leaving with
      | Some (proj, h, how, k) when Handle.equal h p.handle ->
          let who = Handle.to_string h in
          Dom.elt "form"
            ~a:[ Dom.class_ "leaving-prompt"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Leaving_confirm)) ]
            [
              Dom.txt_span
                (Printf.sprintf "%s %s %s: who takes their open tasks there?" who
                   (if how = "viewer" then "becomes a viewer of" else "leaves") proj);
              Dom.elt "select"
                ~a:[ Dom.class_ "reassign-to"; Dom.onchange (fun v -> Leaving_choose v) ]
                (Dom.elt "option" ~a:[ Dom.value ""; Dom.bool_prop "selected" (k = "") ] [ Dom.text "(no one: they hold no open task)" ]
                :: List.map
                     (fun x ->
                       let x = Handle.to_string x in
                       Dom.elt "option" ~a:[ Dom.value x; Dom.bool_prop "selected" (k = x) ] [ Dom.text x ])
                     (eligible m proj h));
              Dom.elt "button"
                ~a:[ Dom.type_ "submit"; Dom.class_ "primary danger"; Dom.disabled m.busy ]
                [ Dom.text (if how = "viewer" then "Make a viewer" else "Remove") ];
              Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Leaving_cancel) ] [ Dom.text "Back" ];
              Common.error_line m.error;
            ]
      | _ -> Dom.text "");
    ]

let row m ~presence (p : V1.Principal.t) =
  let shown = m.tokens_of = Some p.handle in
  Dom.elt "li" ~key:(Handle.to_string p.handle)
    ~a:[ Dom.class_ "principal"; Dom.attr "data-handle" (Handle.to_string p.handle) ]
    ([
       Dom.div
         ~a:[ Dom.class_ "principal-head" ]
         [
           Dom.elt "strong" [ Dom.text (Handle.to_string p.handle) ];
           Dom.txt_span ~a:[ Dom.class_ "kind" ] (" " ^ V1.Principal.kind_to_string p.kind);
           (if p.display_name = "" then Dom.text "" else Dom.txt_span ~a:[ Dom.class_ "muted" ] (" " ^ p.display_name));
           (match p.sponsor with Some s -> Dom.txt_span ~a:[ Dom.class_ "muted" ] (", sponsored by " ^ Handle.to_string s) | None -> Dom.text "");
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
            if unsponsored then Dom.txt_span ~a:[ Dom.class_ "badge warning" ] "no enabled sponsor" else Dom.text "");
           (match p.github with
           | Some g -> Dom.txt_span ~a:[ Dom.class_ "muted github" ] (", GitHub " ^ g)
           | None -> Dom.text "");
           (if p.server_admin then Dom.txt_span ~a:[ Dom.class_ "badge" ] "server admin" else Dom.text "");
           (if p.disabled then Dom.txt_span ~a:[ Dom.class_ "badge" ] "disabled" else Dom.text "");
           profile_of m p;
           Dom.text " ";
           presence_of presence p;
           (if can_manage_tokens m p then
              if shown then button ~cls:"link" "Hide tokens" Hide_tokens else button ~cls:"link show-tokens" "Tokens" (Show_tokens p.handle)
            else Dom.text "");
           (if m.me.server_admin && not (Handle.equal p.handle m.me.handle) then
              if p.disabled then button ~cls:"link enable" ~disabled:m.busy "Enable" (Enable p.handle)
              else button ~cls:"link disable" ~disabled:m.busy "Disable…" (Ask_disable p.handle)
            else Dom.text "");
         ];
       projects_of m p;
     ]
    @ (match m.disabling with
      | Some (h, k) when Handle.equal h p.handle ->
          [
            Dom.elt "form"
              ~a:[ Dom.class_ "disable-prompt"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Disable_confirm)) ]
              [
                Dom.txt_span
                  "Disabled at once, its access stops; then it leaves every project: it stops watching and reviewing, \
                   its questions go back to their askers. Who takes its open tasks (a handle, optional: empty, they \
                   stay its own until assigned)?";
                Dom.input ~a:[ Dom.class_ "reassign-to"; Dom.value k; Dom.oninput (fun s -> Disable_input s) ] [];
                Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary danger"; Dom.disabled m.busy ] [ Dom.text "Disable" ];
                button "Back" Disable_cancel;
              ];
          ]
      | _ -> [])
    @ (match m.secret with Some (h, s) when Handle.equal h p.handle -> [ secret_box m h s ] | _ -> [])
    @ if shown then [ tokens_box m p ] else [])

let add_form m =
  let f = m.form in
  let humans =
    List.filter (fun (p : V1.Principal.t) -> p.kind = V1.Principal.Human) (Option.value m.principals ~default:[])
  in
  Dom.elt "form"
    ~a:[ Dom.class_ "edit add-principal"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Add)) ]
    [
      Dom.div
        ~a:[ Dom.class_ "row-fields" ]
        [
          input ~cls:"edit-handle" ~label:"Handle" ~placeholder:"claude-sandbox" f.handle Handle;
          Dom.elt "label"
            ~a:[ Dom.class_ "field" ]
            [
              Dom.txt_span "Kind";
              Dom.elt "select"
                ~a:[ Dom.class_ "edit-kind"; Dom.onchange (fun s -> Set (Kind, s)) ]
                (List.map
                   (fun (k, l) -> Dom.elt "option" ~a:[ Dom.value k; Dom.bool_prop "selected" (V1.Principal.kind_to_string f.kind = k) ] [ Dom.text l ])
                   [ ("agent", "agent"); ("human", "human") ]);
            ];
          input ~cls:"edit-display-name" ~label:"Display name (optional)" f.display_name Display_name;
          (if f.kind = V1.Principal.Agent then
             Dom.elt "label"
               ~a:[ Dom.class_ "field" ]
               [
                 Dom.txt_span "Sponsor";
                 Dom.elt "select"
                   ~a:[ Dom.class_ "edit-sponsor"; Dom.onchange (fun s -> Set (Sponsor, s)) ]
                   (List.map
                      (fun (p : V1.Principal.t) ->
                        let h = Handle.to_string p.handle in
                        Dom.elt "option" ~a:[ Dom.value h; Dom.bool_prop "selected" (h = f.sponsor) ] [ Dom.text h ])
                      humans);
               ]
           else Dom.text "");
          (if f.kind = V1.Principal.Agent then
             Dom.elt "label"
               ~a:[ Dom.class_ "field" ]
               [ Dom.txt_span "Profile (how it runs)"; profile_select ~cls:"edit-profile" m f.profile (fun s -> Set (Profile, s)) ]
           else Dom.text "");
        ];
      Dom.div
        ~a:[ Dom.class_ "buttons" ]
        [ Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary"; Dom.disabled m.busy ] [ Dom.text "Add" ] ];
    ]

(* After adding: the next steps of setting it up. *)
let next_steps m h =
  let hs = Handle.to_string h in
  Dom.div
    ~a:[ Dom.class_ "next-steps" ]
    [
      Dom.elt "p" [ Dom.text (hs ^ " is added. Next:") ];
      Dom.div
        ~a:[ Dom.class_ "buttons" ]
        [
          button ~cls:"primary create-first-token" ~disabled:m.busy "Create its token" (Create_token h);
          Dom.txt_span ~a:[ Dom.class_ "muted" ] "Add it to projects from their settings (Members).";
        ];
    ]

let view ~presence m =
  Dom.div
    ~a:[ Dom.class_ "principals" ]
    [
      Dom.elt "h2"
        [
          Dom.text "Principals";
          (if m.me.server_admin && not m.adding then button ~cls:"open-add" "Add a principal" Open_add else Dom.text "");
        ];
      (if m.adding then add_form m else Dom.text "");
      (match m.added with Some h when m.secret = None || Option.map fst m.secret <> Some h -> next_steps m h | _ -> Dom.text "");
      Common.error_line m.error;
      (match m.notice with
      | Some (n, lines) ->
          Dom.div ~a:[ Dom.class_ "notice" ]
            [ Dom.elt "p" [ Dom.text n ]; Dom.elt "ul" (List.map (fun l -> Dom.elt "li" [ Dom.text l ]) lines) ]
      | None -> Dom.text "");
      (match (m.principals, m.load_error) with
      | _, Some e -> Common.error_line (Some e)
      | None, None -> Dom.elt "p" ~a:[ Dom.class_ "loading" ] [ Dom.text "Loading…" ]
      | Some l, None ->
          let l = List.sort (fun (a : V1.Principal.t) (b : V1.Principal.t) -> Handle.compare a.handle b.handle) l in
          Dom.elt "ul" ~a:[ Dom.class_ "principal-list" ] (List.map (row m ~presence) l));
    ]
