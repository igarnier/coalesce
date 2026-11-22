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
  profiles : V1.Profile.t list option;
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
  | Got_profiles of (V1.Profile.t list, Api.error) result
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
    permissions = p.permissions;
    egress_allow = String.concat "\n" p.egress_allow;
    open_egress = p.open_egress;
    model = Option.value p.model ~default:"";
  }

let fetch =
  [
    Api.Http (Api.get [ "profiles" ], fun r -> Got_profiles (Api.decode (J.get_list V1.Profile.of_json) r));
    Api.Http (Api.get [ "principals" ], fun r -> Got_principals (Api.decode (J.get_list V1.Principal.of_json) r));
  ]

let init ?(offers = []) ~me () =
  ({ me; offers; profiles = None; principals = []; load_error = None; editing = None; form = blank; busy = false; error = None; saved = None }, fetch)

let opt s = match String.trim s with "" -> None | s -> Some s

(** The profile the form describes, or why it cannot be one (the server
    checks it too). *)
let profile_of_form f : (V1.Profile.t, string) result =
  match V1.Profile.runtime_of_string f.runtime with
  | Error e -> Error e
  | Ok runtime ->
      let p =
        {
          V1.Profile.name = String.trim f.name;
          runtime;
          agent = String.trim f.agent;
          image = opt f.image;
          command = opt f.command;
          permissions = f.permissions;
          egress_allow = List.filter (( <> ) "") (List.map String.trim (String.split_on_char '\n' f.egress_allow));
          open_egress = f.open_egress;
          model = (match opt f.model with Some "default" | None -> None | Some m -> Some m);
        }
      in
      Result.map (fun () -> p) (V1.Profile.check p)

let update m = function
  | Got_profiles (Ok l) -> ({ m with profiles = Some l; load_error = None }, [])
  | Got_profiles (Error e) -> ({ m with load_error = Some (Api.describe e) }, [])
  | Got_principals (Ok l) -> ({ m with principals = l }, [])
  | Got_principals (Error _) -> (m, [])
  | Set_offers offers -> ({ m with offers }, [])
  | Refresh -> (m, fetch)
  | New -> ({ m with editing = Some `New; form = blank; error = None; saved = None }, [])
  | Edit name -> (
      match Option.bind m.profiles (List.find_opt (fun (p : V1.Profile.t) -> p.name = name)) with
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
  Vdom.elt "button" ~a:[ Vdom.type_button; Vdom.class_ cls; Vdom.disabled disabled; Vdom.onclick (fun _ -> msg) ] [ Vdom.text label ]

let text_field ?(tag = "input") ~cls ~label ?(placeholder = "") value f =
  Vdom.elt "label"
    ~a:[ Vdom.class_ "field" ]
    [
      Vdom.txt_span label;
      Vdom.elt tag ~a:[ Vdom.class_ cls; Vdom.value value; Vdom.attr "placeholder" placeholder; Vdom.oninput (fun s -> Set (f, s)) ] [];
    ]

let select_field ~cls ~label value options f =
  Vdom.elt "label"
    ~a:[ Vdom.class_ "field" ]
    [
      Vdom.txt_span label;
      Vdom.elt "select"
        ~a:[ Vdom.class_ cls; Vdom.onchange (fun s -> Set (f, s)) ]
        (List.map (fun (v, l) -> Vdom.elt "option" ~a:[ Vdom.value v; Vdom.bool_prop "selected" (v = value) ] [ Vdom.text l ]) options);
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
  Vdom.elt "label"
    ~a:[ Vdom.class_ "field" ]
    [
      Vdom.txt_span label;
      Vdom.elt "select"
        ~a:[ Vdom.class_ cls; Vdom.onchange (fun s -> Set (f, s)) ]
        (List.map (fun (v, l) -> Vdom.elt "option" ~a:[ Vdom.value v; Vdom.bool_prop "selected" (v = current) ] [ Vdom.text l ]) opts);
    ]

let form_view m =
  let f = m.form in
  let creating = m.editing = Some `New in
  Vdom.elt "form"
    ~a:[ Vdom.class_ "edit profile-form"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Save)) ]
    [
      Vdom.div
        ~a:[ Vdom.class_ "row-fields" ]
        [
          (if creating then text_field ~cls:"edit-name" ~label:"Name" ~placeholder:"coalesce-dev" f.name Name
           else Vdom.elt "p" [ Vdom.elt "strong" [ Vdom.text f.name ] ]);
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
      (if f.runtime = "local" then
         text_field ~cls:"edit-command" ~label:"Command (ACP agent)" ~placeholder:"npx -y @agentclientprotocol/claude-agent-acp" f.command
           Command
       else
         Vdom.div
           [
             Vdom.div
               ~a:[ Vdom.class_ "row-fields" ]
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
             Vdom.elt "label"
               ~a:[ Vdom.class_ "checkbox" ]
               [
                 Vdom.input
                   ~a:[ Vdom.type_ "checkbox"; Vdom.class_ "edit-open-egress"; Vdom.bool_prop "checked" f.open_egress; Vdom.onchange_checked (fun b -> Set_open_egress b) ]
                   [];
                 Vdom.text " Accept sandboxes whose egress is not an allow-list (the model API reachable with any credential)";
               ];
           ]);
      Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
        [
          Vdom.text
            "A host follows its agent's profile: a new tool-call policy applies at once; the sandbox settings apply to the \
             sandboxes created from then on (a running workstream keeps its sandbox's until it is recreated); another runtime \
             needs the host restarted.";
        ];
      Vdom.div
        ~a:[ Vdom.class_ "buttons" ]
        [
          Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary"; Vdom.disabled m.busy ] [ Vdom.text "Save" ];
          button ~cls:"link" "Cancel" Cancel;
        ];
    ]

let row m (p : V1.Profile.t) =
  let users = List.filter (fun (x : V1.Principal.t) -> x.profile = Some p.name) m.principals in
  Vdom.elt "li" ~key:p.name
    ~a:[ Vdom.class_ "profile"; Vdom.attr "data-name" p.name ]
    [
      Vdom.div
        ~a:[ Vdom.class_ "profile-head" ]
        [
          Vdom.elt "strong" [ Vdom.text p.name ];
          Vdom.txt_span ~a:[ Vdom.class_ "muted" ]
            (match p.runtime with
            | Sandbox -> Printf.sprintf " sandbox, %s, %s" p.agent (Option.value p.image ~default:"the control plane's image")
            | Local -> " local: " ^ Option.value p.command ~default:"");
          Vdom.txt_span ~a:[ Vdom.class_ "badge" ] ("tool calls: " ^ p.permissions);
          (match p.model with Some x -> Vdom.txt_span ~a:[ Vdom.class_ "badge model" ] ("model: " ^ x) | None -> Vdom.text "");
          (if p.open_egress then Vdom.txt_span ~a:[ Vdom.class_ "badge" ] "open egress accepted" else Vdom.text "");
          (if m.me.server_admin then
             Vdom.elt "span"
               [
                 Vdom.text " ";
                 button ~cls:"link edit-profile" ~disabled:m.busy "Edit" (Edit p.name);
                 button ~cls:"link delete-profile" ~disabled:(m.busy || users <> []) "Delete" (Delete p.name);
               ]
           else Vdom.text "");
        ];
      (match p.egress_allow with
      | [] -> Vdom.text ""
      | l -> Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text ("Also reaches: " ^ String.concat ", " l) ]);
      Vdom.elt "p" ~a:[ Vdom.class_ "muted users" ]
        [
          Vdom.text
            (match users with
            | [] -> "No agent uses it."
            | l -> "Used by " ^ String.concat ", " (List.map (fun (x : V1.Principal.t) -> Handle.to_string x.handle) l) ^ ".");
        ];
      (match m.editing with Some (`Edit n) when n = p.name -> form_view m | _ -> Vdom.text "");
    ]

let view m =
  Vdom.div
    ~a:[ Vdom.class_ "profiles" ]
    [
      Vdom.elt "h2"
        [
          Vdom.text "Profiles";
          (if m.me.server_admin && m.editing = None then button ~cls:"new-profile" "New profile" New else Vdom.text "");
        ];
      Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text "How agents run: each agent names a profile, which its host follows." ];
      (if m.editing = Some `New then form_view m else Vdom.text "");
      Common.error_line m.error;
      (match m.saved with Some s -> Vdom.elt "p" ~a:[ Vdom.class_ "saved muted" ] [ Vdom.text s ] | None -> Vdom.text "");
      (match (m.profiles, m.load_error) with
      | _, Some e -> Common.error_line (Some e)
      | None, None -> Vdom.elt "p" ~a:[ Vdom.class_ "loading" ] [ Vdom.text "Loading…" ]
      | Some [], None -> Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text "No profile yet." ]
      | Some l, None -> Vdom.elt "ul" ~a:[ Vdom.class_ "profile-list" ] (List.map (row m) l));
    ]
