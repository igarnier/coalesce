(* The principals page (#/principals, SPEC §10.2): who can act on the
   server, humans and agents, with their sponsor and presence; and setting
   an agent up without the CLI. Server admins add principals (POST
   /principals) and, in the same flow, make the new one a member of the
   current project and create its first API token. A token is shown once,
   with the config file that uses it (server, token, project) and a copy
   button. Tokens are listed (ids and names only) and revoked by server
   admins, and by each principal for its own (§9.2). Pure: writes are Api
   commands, the copy an Effects one, that app.ml lifts. *)

open Coalesce_core
open Coalesce_api

type form = { handle : string; kind : V1.Principal.kind; display_name : string; sponsor : string }
type field = Handle | Kind | Display_name | Sponsor | Token_name

type t = {
  me : V1.Principal.t;
  origin : string;  (** the server's URL, for the config file *)
  project : (string * V1.Role.t) option;  (** the current project and the caller's role there *)
  principals : V1.Principal.t list option;
  load_error : string option;
  form : form;
  adding : bool;  (** the add form is open *)
  added : Handle.t option;  (** just added: offered membership and a token *)
  member_added : Handle.t option;
  tokens_of : Handle.t option;  (** whose tokens are shown *)
  tokens : V1.Token_info.t list option;
  token_name : string;
  secret : (Handle.t * string) option;  (** a token just created: shown once *)
  busy : bool;
  error : string option;
}

type msg =
  | Got_principals of (V1.Principal.t list, Api.error) result
  | Refresh
  | Set of field * string
  | Open_add
  | Add
  | Added of (V1.Principal.t, Api.error) result
  | Add_member of Handle.t
  | Member_added of Handle.t * (unit, Api.error) result
  | Show_tokens of Handle.t
  | Hide_tokens
  | Got_tokens of Handle.t * (V1.Token_info.t list, Api.error) result
  | Create_token of Handle.t
  | Token_created of Handle.t * (string * string, Api.error) result
  | Revoke of Handle.t * string
  | Revoked of Handle.t * (unit, Api.error) result
  | Copy of string
  | Dismiss_secret

let empty_form (me : V1.Principal.t) = { handle = ""; kind = V1.Principal.Agent; display_name = ""; sponsor = Handle.to_string me.handle }

let fetch = Api.Http (Api.get [ "principals" ], fun r -> Got_principals (Api.decode (J.get_list V1.Principal.of_json) r))

let fetch_tokens h =
  Api.Http
    (Api.get [ "principals"; Handle.to_string h; "tokens" ], fun r -> Got_tokens (h, Api.decode (J.get_list V1.Token_info.of_json) r))

let init ~me ~origin ~project =
  ( {
      me;
      origin;
      project;
      principals = None;
      load_error = None;
      form = empty_form me;
      adding = false;
      added = None;
      member_added = None;
      tokens_of = None;
      tokens = None;
      token_name = "";
      secret = None;
      busy = false;
      error = None;
    },
    [ fetch ] )

(* Who may manage [h]'s tokens: server admins, and [h] itself. *)
let can_manage_tokens m h = m.me.server_admin || Handle.equal m.me.handle h

(** The config file of a token: what `COALESCE_CONFIG` names. *)
let config m secret =
  Printf.sprintf "server = %S\ntoken = %S\n%s" m.origin secret
    (match m.project with Some (p, _) -> Printf.sprintf "project = %S\n" p | None -> "")

(* A write whose answer has nothing we need (a 204 has no body at all):
   only its status counts. *)
let ignore_body (r : Api.response) = if Api.ok r then Ok () else Error (Api.error_of_response r)

let update m = function
  | Got_principals (Ok l) -> ({ m with principals = Some l; load_error = None }, [])
  | Got_principals (Error e) -> ({ m with load_error = Some (Api.describe e) }, [])
  | Refresh -> (m, fetch :: (match m.tokens_of with Some h -> [ fetch_tokens h ] | None -> []))
  | Set (f, v) ->
      let form = m.form in
      ( (match f with
        | Handle -> { m with form = { form with handle = v } }
        | Kind -> { m with form = { form with kind = (if v = "human" then V1.Principal.Human else V1.Principal.Agent) } }
        | Display_name -> { m with form = { form with display_name = v } }
        | Sponsor -> { m with form = { form with sponsor = v } }
        | Token_name -> { m with token_name = v }),
        [] )
  | Open_add -> ({ m with adding = true; added = None; member_added = None; error = None }, [])
  | (Add | Create_token _ | Revoke _ | Add_member _) when m.busy -> (m, [])
  | Add -> (
      let f = m.form in
      match Handle.of_string (String.trim f.handle) with
      | Error _ when String.trim f.handle = "" -> ({ m with error = Some "A handle is required." }, [])
      | Error e -> ({ m with error = Some e }, [])
      | Ok h ->
          let fields =
            [ ("handle", `String (Handle.to_string h)); ("kind", `String (V1.Principal.kind_to_string f.kind)) ]
            @ (if String.trim f.display_name = "" then [] else [ ("display_name", `String (String.trim f.display_name)) ])
            @ if f.kind = V1.Principal.Agent && f.sponsor <> "" then [ ("sponsor", `String f.sponsor) ] else []
          in
          ( { m with busy = true; error = None },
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
  | Add_member h -> (
      match m.project with
      | None -> (m, [])
      | Some (p, _) ->
          ( { m with busy = true; error = None },
            [
              Api.Http
                ( Api.request Api.PUT [ "projects"; p; "members"; Handle.to_string h ] ~body:(Api.Json (`Assoc [ ("role", `String "member") ])),
                  fun r -> Member_added (h, ignore_body r) );
            ] ))
  | Member_added (h, Ok ()) -> ({ m with busy = false; member_added = Some h }, [])
  | Member_added (_, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])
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
      ({ m with busy = false; secret = Some (h, secret); tokens_of = Some h; token_name = "" }, [ fetch_tokens h ])
  | Token_created (_, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])
  | Revoke (h, id) ->
      ( { m with busy = true; error = None },
        [ Api.Http (Api.request Api.DELETE [ "principals"; Handle.to_string h; "tokens"; id ], fun r -> Revoked (h, ignore_body r)) ] )
  | Revoked (h, Ok ()) -> ({ m with busy = false }, [ fetch_tokens h ])
  | Revoked (_, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])
  | Copy text -> (m, [ Effects.Copy text ])
  | Dismiss_secret -> ({ m with secret = None }, [])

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
      Vdom.div
        ~a:[ Vdom.class_ "buttons" ]
        [
          input ~cls:"token-name" ~label:"Name (optional)" ~placeholder:"laptop, sandbox host…" m.token_name Token_name;
          button ~cls:"primary create-token" ~disabled:m.busy "Create a token" (Create_token h);
        ];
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
           (if p.server_admin then Vdom.txt_span ~a:[ Vdom.class_ "badge" ] "server admin" else Vdom.text "");
           (if p.disabled then Vdom.txt_span ~a:[ Vdom.class_ "badge" ] "disabled" else Vdom.text "");
           Vdom.text " ";
           presence_of presence p;
           (if can_manage_tokens m p.handle then
              if shown then button ~cls:"link" "Hide tokens" Hide_tokens else button ~cls:"link show-tokens" "Tokens" (Show_tokens p.handle)
            else Vdom.text "");
         ];
     ]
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
        ((match m.project with
         | Some (p, V1.Role.Admin) when m.member_added = Some h ->
             [ Vdom.txt_span ~a:[ Vdom.class_ "muted member-added" ] (hs ^ " is a member of " ^ p ^ ".") ]
         | Some (p, V1.Role.Admin) -> [ button ~cls:"add-member" ~disabled:m.busy ("Make it a member of " ^ p) (Add_member h) ]
         | _ -> [])
        @ [ button ~cls:"primary create-first-token" ~disabled:m.busy "Create its token" (Create_token h) ]);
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
      (match (m.principals, m.load_error) with
      | _, Some e -> Common.error_line (Some e)
      | None, None -> Vdom.elt "p" ~a:[ Vdom.class_ "loading" ] [ Vdom.text "Loading…" ]
      | Some l, None ->
          let l = List.sort (fun (a : V1.Principal.t) (b : V1.Principal.t) -> Handle.compare a.handle b.handle) l in
          Vdom.elt "ul" ~a:[ Vdom.class_ "principal-list" ] (List.map (row m ~presence) l));
    ]
