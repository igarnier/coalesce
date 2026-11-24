(* The Profiles tab of the Agents area (#/agents/profiles, SPEC §10.2):
   agent profiles (§9.2, Profiles), how agents run, with the agents that
   name each. Server admins create, edit and delete them (PUT and DELETE
   /profiles/{name}); others read them. A host follows its agent's profile:
   a new permission policy applies at once, new sandbox settings to the
   sandboxes created from then on (§10.4), which the form says. Pure: writes
   are Api commands that app.ml lifts. *)

open Coalesce_core
open Coalesce_api

type form = {
  name : string;
  runtime : string;  (** "sandbox" or "local" *)
  agent : string;
  image : string;
  command : string;
  permissions : string;
  egress_allow : string;  (** one pattern per line *)
  open_egress : bool;
  model : string;  (** "" : the agent's default *)
}

type field = Name | Runtime | Agent | Image | Command | Permissions | Egress_allow | Model

type t = {
  me : V1.Principal.t;
  profiles : V1.Profile.entry list option;  (** invalid ones (a rule made since) with why *)
  principals : V1.Principal.t list;  (** who names which *)
  offers : V1.Offers.t list;  (** what the online hosts' control planes offer (presence) *)
  load_error : string option;
  editing : [ `New | `Edit of string ] option;
  form : form;
  busy : bool;
  error : string option;
  saved : string option;
}

type msg =
  | Got_profiles of (V1.Profile.entry list, Api.error) result
  | Got_principals of (V1.Principal.t list, Api.error) result
  | Set_offers of V1.Offers.t list
  | Refresh
  | New
  | Edit of string
  | Cancel
  | Set of field * string
  | Set_open_egress of bool
  | Save
  | Saved of string * (V1.Profile.t, Api.error) result
  | Delete of string
  | Deleted of string * (unit, Api.error) result

let blank =
  {
    name = "";
    runtime = "sandbox";
    agent = "claude";
    image = "";
    command = "";
    permissions = "auto";
    egress_allow = "";
    open_egress = false;
    model = "";
  }

let form_of (p : V1.Profile.t) =
  {
    name = p.name;
    runtime = V1.Profile.runtime_to_string p.runtime;
    agent = p.agent;
    image = Option.value p.image ~default:"";
    command = Option.value p.command ~default:"";
    permissions = V1.Profile.policy_to_string p.permissions;
    egress_allow = String.concat "\n" p.egress_allow;
    open_egress = p.open_egress;
    model = Option.value p.model ~default:"";
  }

let fetch =
  [
    Api.Http (Api.get [ "profiles" ], fun r -> Got_profiles (Api.decode (J.get_list V1.Profile.entry_of_json) r));
    Api.Http (Api.get [ "principals" ], fun r -> Got_principals (Api.decode (J.get_list V1.Principal.of_json) r));
  ]

let init ?(offers = []) ~me () =
  ({ me; offers; profiles = None; principals = []; load_error = None; editing = None; form = blank; busy = false; error = None; saved = None }, fetch)

let opt s = match String.trim s with "" -> None | s -> Some s

(** The profile the form describes, or why it cannot be one (the server
    checks it too). *)
let profile_of_form f : (V1.Profile.t, string) result =
  match (V1.Profile.runtime_of_string f.runtime, V1.Profile.policy_of_string f.permissions) with
  | Error e, _ | _, Error e -> Error e
  | Ok runtime, Ok permissions ->
      V1.Profile.make ~name:(String.trim f.name) ~runtime ~agent:(String.trim f.agent) ?image:(opt f.image)
        ?command:(opt f.command) ~permissions
        ~egress_allow:(List.filter (( <> ) "") (List.map String.trim (String.split_on_char '\n' f.egress_allow)))
        ~open_egress:f.open_egress
        ?model:(match opt f.model with Some "default" | None -> None | Some m -> Some m)
        ()

let update m = function
  | Got_profiles (Ok l) -> ({ m with profiles = Some l; load_error = None }, [])
  | Got_profiles (Error e) -> ({ m with load_error = Some (Api.describe e) }, [])
  | Got_principals (Ok l) -> ({ m with principals = l }, [])
  | Got_principals (Error _) -> (m, [])
  | Set_offers offers -> ({ m with offers }, [])
  | Refresh -> (m, fetch)
  | New -> ({ m with editing = Some `New; form = blank; error = None; saved = None }, [])
  | Edit name -> (
      match
        Option.bind m.profiles (List.find_map (fun (e : V1.Profile.entry) -> match e.profile with Ok p when p.name = name -> Some p | _ -> None))
      with
      | Some p -> ({ m with editing = Some (`Edit name); form = form_of p; error = None; saved = None }, [])
      | None -> (m, []))
  | Cancel -> ({ m with editing = None; error = None }, [])
  | Set (f, v) ->
      let form = m.form in
      ( {
          m with
          form =
            (match f with
            | Name -> { form with name = v }
            | Runtime -> { form with runtime = v }
            | Agent -> { form with agent = v }
            | Image -> { form with image = v }
            | Command -> { form with command = v }
            | Permissions -> { form with permissions = v }
            | Egress_allow -> { form with egress_allow = v }
            | Model -> { form with model = v });
        },
        [] )
  | Set_open_egress b -> ({ m with form = { m.form with open_egress = b } }, [])
  | (Save | Delete _) when m.busy -> (m, [])
  | Save -> (
      match profile_of_form m.form with
      | Error e -> ({ m with error = Some e }, [])
      | Ok p ->
          ( { m with busy = true; error = None },
            [
              Api.Http
                ( Api.request Api.PUT [ "profiles"; p.name ] ~body:(Api.Json (V1.Profile.to_json p)),
                  fun r -> Saved (p.name, Api.decode V1.Profile.of_json r) );
            ] ))
  | Saved (name, Ok _) -> ({ m with busy = false; editing = None; saved = Some ("Saved " ^ name ^ ".") }, fetch)
  | Saved (_, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])
  | Delete name ->
      ( { m with busy = true; error = None; saved = None },
        [
          Api.Http
            ( Api.request Api.DELETE [ "profiles"; name ],
              fun r -> Deleted (name, if Api.ok r then Ok () else Error (Api.error_of_response r)) );
        ] )
  | Deleted (name, Ok ()) -> ({ m with busy = false; saved = Some ("Deleted " ^ name ^ ".") }, fetch)
  | Deleted (_, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])

(* ---------- What the control planes offer ---------- *)

let uniq l = List.sort_uniq compare l

(** The agent kinds the online hosts' control planes offer. *)
let agents_offered m = uniq (List.concat_map (fun (o : V1.Offers.t) -> List.map (fun (a : V1.Offers.agent) -> a.name) o.agents) m.offers)

let images_offered m = uniq (List.concat_map (fun (o : V1.Offers.t) -> o.images) m.offers)
let default_image m = List.find_map (fun (o : V1.Offers.t) -> o.image) m.offers

(** [agent]'s models, as offered (by id, the first name seen), and whether
    any list came from the model API (rather than aliases only). *)
let models_offered m agent =
  let entries = List.concat_map (fun (o : V1.Offers.t) -> List.filter (fun (a : V1.Offers.agent) -> a.name = agent) o.agents) m.offers in
  let models =
    List.fold_left
      (fun acc (a : V1.Offers.agent) ->
        List.fold_left
          (fun acc (x : V1.Offers.model) -> if List.exists (fun (y : V1.Offers.model) -> y.id = x.id) acc then acc else acc @ [ x ])
          acc (Option.value a.models ~default:[]))
      [] entries
  in
  (models, List.exists (fun (a : V1.Offers.agent) -> a.models_source = Some "api") entries)

(* ---------- View ---------- *)

let button ?(cls = "") ?(disabled = false) label msg =
  Dom.elt "button" ~a:[ Dom.type_button; Dom.class_ cls; Dom.disabled disabled; Dom.onclick (fun _ -> msg) ] [ Dom.text label ]

let text_field ?(tag = "input") ~cls ~label ?(placeholder = "") value f =
  Dom.elt "label"
    ~a:[ Dom.class_ "field" ]
    [
      Dom.txt_span label;
      Dom.elt tag ~a:[ Dom.class_ cls; Dom.value value; Dom.attr "placeholder" placeholder; Dom.oninput (fun s -> Set (f, s)) ] [];
    ]

let select_field ~cls ~label value options f =
  Dom.elt "label"
    ~a:[ Dom.class_ "field" ]
    [
      Dom.txt_span label;
      Dom.elt "select"
        ~a:[ Dom.class_ cls; Dom.onchange (fun s -> Set (f, s)) ]
        (List.map (fun (v, l) -> Dom.elt "option" ~a:[ Dom.value v; Dom.bool_prop "selected" (v = value) ] [ Dom.text l ]) options);
    ]

(* A select of what the control planes offer; [none] (if given) is the
   empty choice. A current value no host offers stays selectable, marked:
   a profile may name what is offered elsewhere, or no longer. *)
let offered_select ~cls ~label ?none ~current ~options f =
  let known = List.exists (fun (v, _) -> v = current) options in
  let opts =
    (match none with Some l -> [ ("", l) ] | None -> [])
    @ options
    @ if current <> "" && not known then [ (current, current ^ " (not offered by any host now)") ] else []
  in
  Dom.elt "label"
    ~a:[ Dom.class_ "field" ]
    [
      Dom.txt_span label;
      Dom.elt "select"
        ~a:[ Dom.class_ cls; Dom.onchange (fun s -> Set (f, s)) ]
        (List.map (fun (v, l) -> Dom.elt "option" ~a:[ Dom.value v; Dom.bool_prop "selected" (v = current) ] [ Dom.text l ]) opts);
    ]

let form_view m =
  let f = m.form in
  let creating = m.editing = Some `New in
  Dom.elt "form"
    ~a:[ Dom.class_ "edit profile-form"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Save)) ]
    [
      Dom.div
        ~a:[ Dom.class_ "row-fields" ]
        [
          (if creating then text_field ~cls:"edit-name" ~label:"Name" ~placeholder:"coalesce-dev" f.name Name
           else Dom.elt "p" [ Dom.elt "strong" [ Dom.text f.name ] ]);
          select_field ~cls:"edit-runtime" ~label:"Runtime" f.runtime [ ("sandbox", "sandbox (abscind)"); ("local", "local process") ] Runtime;
          select_field ~cls:"edit-permissions" ~label:"Tool calls"
            f.permissions
            [
              ("auto", "auto: allowed in an allow-list sandbox, asked otherwise");
              ("ask", "ask the sponsor");
              ("allow", "allow");
              ("deny", "deny");
            ]
            Permissions;
        ];
      Dom.elt "p" ~a:[ Dom.class_ "muted permissions-courtesy" ] [ Dom.text V1.Profile.permissions_courtesy ];
      (if f.runtime = "local" then
         text_field ~cls:"edit-command" ~label:"Command (ACP agent)" ~placeholder:"npx -y @agentclientprotocol/claude-agent-acp" f.command
           Command
       else
         Dom.div
           [
             Dom.div
               ~a:[ Dom.class_ "row-fields" ]
               [
                 (match agents_offered m with
                 | [] ->
                     text_field ~cls:"edit-agent"
                       ~label:"Agent kind (no agent host is reporting its control plane right now: start one to choose from lists)"
                       ~placeholder:"claude" f.agent Agent
                 | l -> offered_select ~cls:"edit-agent" ~label:"Agent kind" ~current:f.agent ~options:(List.map (fun a -> (a, a)) l) Agent);
                 (let default = match default_image m with Some i -> "the control plane's: " ^ i | None -> "the control plane's" in
                  match images_offered m with
                  | [] -> text_field ~cls:"edit-image" ~label:("Image (empty: " ^ default ^ ")") f.image Image
                  | l -> offered_select ~cls:"edit-image" ~label:"Image" ~none:("(" ^ default ^ ")") ~current:f.image ~options:(List.map (fun i -> (i, i)) l) Image);
                 (match models_offered m f.agent with
                 | [], _ ->
                     text_field ~cls:"edit-model"
                       ~label:
                         (if m.offers = [] then "Model (no agent host is reporting its control plane right now; empty: the agent's default)"
                          else "Model (this agent kind lists no models; empty: its default)")
                       f.model Model
                 | l, api ->
                     offered_select ~cls:"edit-model"
                       ~label:(if api then "Model" else "Model (aliases only: the control plane could not list the API's models)")
                       ~none:"(the agent's default)" ~current:f.model
                       ~options:(List.filter_map (fun (x : V1.Offers.model) -> if x.id = "default" then None else Some (x.id, x.name)) l)
                       Model);
               ];
             text_field ~tag:"textarea" ~cls:"edit-egress" ~label:"Extra hosts its sandboxes may reach, one per line (host[:port] or *.domain[:port])"
               f.egress_allow Egress_allow;
             Dom.elt "label"
               ~a:[ Dom.class_ "checkbox" ]
               [
                 Dom.input
                   ~a:[ Dom.type_ "checkbox"; Dom.class_ "edit-open-egress"; Dom.bool_prop "checked" f.open_egress; Dom.onchange_checked (fun b -> Set_open_egress b) ]
                   [];
                 Dom.text " Accept sandboxes whose egress is not an allow-list (the model API reachable with any credential)";
               ];
           ]);
      Dom.elt "p" ~a:[ Dom.class_ "muted" ]
        [
          Dom.text
            "A host follows its agent's profile: a new tool-call policy applies at once; the sandbox settings apply to the \
             sandboxes created from then on (a running workstream keeps its sandbox's until it is recreated); another runtime \
             needs the host restarted.";
        ];
      Dom.div
        ~a:[ Dom.class_ "buttons" ]
        [
          Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary"; Dom.disabled m.busy ] [ Dom.text "Save" ];
          button ~cls:"link" "Cancel" Cancel;
        ];
    ]

let row m (p : V1.Profile.t) =
  let users = List.filter (fun (x : V1.Principal.t) -> x.profile = Some p.name) m.principals in
  Dom.elt "li" ~key:p.name
    ~a:[ Dom.class_ "profile"; Dom.attr "data-name" p.name ]
    [
      Dom.div
        ~a:[ Dom.class_ "profile-head" ]
        [
          Dom.elt "strong" [ Dom.line p.name ];
          Dom.txt_span ~a:[ Dom.class_ "muted" ]
            (match p.runtime with
            | Sandbox -> Printf.sprintf " sandbox, %s, %s" p.agent (Option.value p.image ~default:"the control plane's image")
            | Local -> " local: " ^ Option.value p.command ~default:"");
          Dom.txt_span ~a:[ Dom.class_ "badge" ] ("tool calls: " ^ V1.Profile.policy_to_string p.permissions);
          (match p.model with Some x -> Dom.txt_span ~a:[ Dom.class_ "badge model" ] ("model: " ^ x) | None -> Dom.text "");
          (if p.open_egress then Dom.txt_span ~a:[ Dom.class_ "badge" ] "open egress accepted" else Dom.text "");
          (if m.me.server_admin then
             Dom.elt "span"
               [
                 Dom.text " ";
                 button ~cls:"link edit-profile" ~disabled:m.busy "Edit" (Edit p.name);
                 button ~cls:"link delete-profile" ~disabled:(m.busy || users <> []) "Delete" (Delete p.name);
               ]
           else Dom.text "");
        ];
      (match p.egress_allow with
      | [] -> Dom.text ""
      | l -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text ("Also reaches: " ^ String.concat ", " l) ]);
      Dom.elt "p" ~a:[ Dom.class_ "muted users" ]
        [
          Dom.text
            (match users with
            | [] -> "No agent uses it."
            | l -> "Used by " ^ String.concat ", " (List.map (fun (x : V1.Principal.t) -> Handle.to_string x.handle) l) ^ ".");
        ];
      (match m.editing with Some (`Edit n) when n = p.name -> form_view m | _ -> Dom.text "");
    ]

let view m =
  Dom.div
    ~a:[ Dom.class_ "profiles" ]
    [
      Dom.elt "h2"
        [
          Dom.text "Profiles";
          (if m.me.server_admin && m.editing = None then button ~cls:"new-profile" "New profile" New else Dom.text "");
        ];
      Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "How agents run: each agent names a profile, which its host follows." ];
      (if m.editing = Some `New then form_view m else Dom.text "");
      Common.error_line m.error;
      (match m.saved with Some s -> Dom.elt "p" ~a:[ Dom.class_ "saved muted" ] [ Dom.text s ] | None -> Dom.text "");
      (match (m.profiles, m.load_error) with
      | _, Some e -> Common.error_line (Some e)
      | None, None -> Dom.elt "p" ~a:[ Dom.class_ "loading" ] [ Dom.text "Loading…" ]
      | Some [], None -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "No profile yet." ]
      | Some l, None ->
          Dom.elt "ul" ~a:[ Dom.class_ "profile-list" ]
            (List.map
               (fun (e : V1.Profile.entry) ->
                 match e.profile with
                 | Ok p -> row m p
                 | Error why ->
                     (* Stored before a rule it breaks (csdm1w1t): shown with
                        why; no host runs it until a server admin fixes it. *)
                     Dom.elt "li" ~key:e.entry_name
                       ~a:[ Dom.class_ "profile invalid"; Dom.attr "data-name" e.entry_name ]
                       [
                         Dom.elt "strong" [ Dom.line e.entry_name ];
                         Dom.txt_span ~a:[ Dom.class_ "error" ] (" invalid: " ^ why ^ " (no host runs it until it is fixed)");
                         (if m.me.server_admin then
                            Dom.elt "span" [ Dom.text " "; button ~cls:"link delete-profile" ~disabled:m.busy "Delete" (Delete e.entry_name) ]
                          else Dom.text "");
                       ])
               l));
    ]
