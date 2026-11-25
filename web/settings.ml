(* The project's settings page (#/p/P/settings, SPEC §10.2): what the CLI
   sets with `coalesce project set`, for now the code repository (§7) that
   an agent host with sandboxes seeds them from and pushes to. Project
   admins change it (PATCH /projects/{p}); others see it read-only. Pure:
   writes are Api commands that app.ml lifts. A revision of the project
   refetches it (Refresh) without losing what is being typed. *)

open Coalesce_core
open Coalesce_api

type t = {
  project : string;
  info : V1.Project_info.t option;  (** once fetched *)
  load_error : string option;
  url : string;
  branch : string;
  repo_dirty : bool;  (** the repository form differs from what was fetched *)
  busy : bool;
  error : string option;
  saved : string option;  (** what the last write did *)
  reviewers : string;  (** the reviewers field: handles, separated by commas or spaces *)
  reviewers_dirty : bool;
      (** the reviewers form differs from what was fetched: a flag of its
          own, so that saving one form keeps the other's input (frpf4jfv) *)
  warnings : string list;
      (** the project's warnings (SPEC §3.6, W1–W4), from the last load
          (a save's answer has none) *)
}

(** The page's two forms, saved apart. *)
type form = Repository | Reviewers

type msg =
  | Got_info of (V1.Project_info.t, Api.error) result
  | Refresh
  | Set_url of string
  | Set_branch of string
  | Save
  | Remove
  | Saved of form * string * (V1.Project_info.t, Api.error) result
  | Set_reviewers of string
  | Save_reviewers

let fetch project =
  Api.Http (Api.get ~query:[ ("warnings", "true") ] [ "projects"; project ], fun r -> Got_info (Api.decode V1.Project_info.of_json r))

let init ~project =
  ( {
      project;
      info = None;
      load_error = None;
      url = "";
      branch = "main";
      repo_dirty = false;
      busy = false;
      error = None;
      saved = None;
      reviewers = "";
      reviewers_dirty = false;
      warnings = [];
    },
    [ fetch project ] )

(* A form as the fetched settings have it; the other one is left as it is. *)
let reset_form m (i : V1.Project_info.t) = function
  | Reviewers -> { m with info = Some i; reviewers = String.concat ", " (List.map Handle.to_string i.reviewers); reviewers_dirty = false }
  | Repository -> (
      match i.repository with
      | Some r -> { m with info = Some i; url = r.url; branch = r.branch; repo_dirty = false }
      | None -> { m with info = Some i; url = ""; branch = "main"; repo_dirty = false })

(* Fetched settings: each form not being edited takes them. *)
let reset m (i : V1.Project_info.t) =
  let m = { m with info = Some i } in
  let m = if m.repo_dirty then m else reset_form m i Repository in
  if m.reviewers_dirty then m else reset_form m i Reviewers

let is_admin m = match m.info with Some i -> i.role = V1.Role.Admin | None -> false

let write ?(field = "repository") ~form m ~what value =
  let body = Api.Json (`Assoc [ (field, value) ]) in
  ( { m with busy = true; error = None; saved = None },
    [
      Api.Http
        ( Api.request Api.PATCH [ "projects"; m.project ] ~body,
          fun r -> Saved (form, what, Api.decode V1.Project_info.of_json r) );
    ] )

let update m = function
  (* A load that succeeds clears an earlier one's error (84jyqfmf §5). *)
  | Got_info (Ok i) ->
      let m = { m with load_error = None; warnings = i.warnings } in
      (reset m i, [])
  | Got_info (Error e) -> ({ m with load_error = Some (Api.describe e) }, [])
  | Refresh -> (m, [ fetch m.project ])
  | Set_url url -> ({ m with url; repo_dirty = true; saved = None }, [])
  | Set_branch branch -> ({ m with branch; repo_dirty = true; saved = None }, [])
  | (Save | Remove) when m.busy -> (m, [])
  | Save -> (
      let url = String.trim m.url and branch = String.trim m.branch in
      let branch = if branch = "" then "main" else branch in
      if url = "" then ({ m with error = Some "A URL is required."; saved = None }, [])
      else
        (* The server checks the url and the branch as the CLI does
           (Project_file.check_repository): its message is shown as is. *)
        write ~form:Repository m ~what:"Saved."
          (V1.Project_info.repository_to_json { kind = "git"; url; branch }))
  | Remove -> write ~form:Repository m ~what:"Removed." `Null
  | Set_reviewers s -> ({ m with reviewers = s; reviewers_dirty = true; saved = None }, [])
  | Save_reviewers when m.busy -> (m, [])
  | Save_reviewers ->
      let l =
        String.split_on_char ',' m.reviewers
        |> List.concat_map (String.split_on_char ' ')
        |> List.map String.trim
        |> List.filter (( <> ) "")
      in
      (* The server checks each is a member: its message shown as is. *)
      write ~field:"reviewers" ~form:Reviewers m ~what:"Reviewers saved." (`List (List.map (fun h -> `String h) l))
  (* The form saved takes the answer; the other keeps its input. *)
  | Saved (form, what, Ok i) -> ({ (reset_form m i form) with busy = false; saved = Some what }, [])
  | Saved (_, _, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])

(* ---------- View ---------- *)

let field ~cls ~label ?(placeholder = "") value f =
  Dom.elt "label"
    ~a:[ Dom.class_ "field" ]
    [
      Dom.txt_span label;
      Dom.input ~a:[ Dom.class_ cls; Dom.value value; Dom.attr "placeholder" placeholder; Dom.oninput f ] [];
    ]

let current (i : V1.Project_info.t) =
  match i.repository with
  | Some r ->
      Dom.elt "p" ~a:[ Dom.class_ "repository" ]
        [ Dom.elt "code" [ Dom.text r.url ]; Dom.text ", branch "; Dom.elt "code" [ Dom.text r.branch ] ]
  | None -> Dom.elt "p" ~a:[ Dom.class_ "repository muted" ] [ Dom.text "No repository." ]

let view m =
  Dom.div
    ~a:[ Dom.class_ "settings" ]
    [
      Dom.elt "h2" [ Dom.text "Settings" ];
      (match (m.info, m.load_error) with
      | _, Some e -> Common.error_line (Some e)
      | None, None -> Dom.elt "p" ~a:[ Dom.class_ "loading" ] [ Dom.text "Loading…" ]
      | Some i, None ->
          Dom.div
            [
              Dom.elt "p" ~a:[ Dom.class_ "muted" ]
                [ Dom.text (Printf.sprintf "Project %s (%s). Your role: %s." i.name i.id (V1.Role.to_string i.role)) ];
              (* What is allowed but worth a look (SPEC §3.6): tasks left
                 with someone who is no longer a member, a review a subtask
                 escapes, … For the project's admins, who can act on them. *)
              (match (m.warnings, i.role) with
              | (_ :: _ as l), V1.Role.Admin ->
                  Dom.div ~a:[ Dom.class_ "warnings" ]
                    [
                      Dom.elt "h3" [ Dom.text "Warnings" ];
                      Dom.elt "ul" (List.map (fun w -> Dom.elt "li" (Common.linkify i.id w)) l);
                    ]
              | _ -> Dom.text "");
              Dom.elt "h3" [ Dom.text "Repository" ];
              Dom.elt "p" ~a:[ Dom.class_ "muted" ]
                [
                  Dom.text
                    "The code the project's agents work on (git). An agent host running sandboxes seeds them from \
                     its branch and pushes each finished task to a coalesce/<task> branch there.";
                ];
              current i;
              (if is_admin m then
                 Dom.elt "form"
                   ~a:[ Dom.class_ "edit repository-form"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Save)) ]
                   [
                     Dom.div
                       ~a:[ Dom.class_ "row-fields" ]
                       [
                         field ~cls:"edit-url" ~label:"URL" ~placeholder:"git@github.com:owner/repo.git" m.url (fun s ->
                             Set_url s);
                         field ~cls:"edit-branch" ~label:"Branch" ~placeholder:"main" m.branch (fun s -> Set_branch s);
                       ];
                     Dom.div
                       ~a:[ Dom.class_ "buttons" ]
                       ([ Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary"; Dom.disabled m.busy ] [ Dom.text "Save" ] ]
                       @ (if i.repository <> None then
                            [
                              Dom.elt "button"
                                ~a:[ Dom.type_button; Dom.class_ "remove-repository"; Dom.disabled m.busy; Dom.onclick (fun _ -> Remove) ]
                                [ Dom.text "Remove" ];
                            ]
                          else [])
                       @ match m.saved with Some s -> [ Dom.txt_span ~a:[ Dom.class_ "saved muted" ] s ] | None -> []);
                   ]
               else Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "Only the project's admins can change it." ]);
              Dom.elt "h3" [ Dom.text "Reviewers" ];
              Dom.elt "p" ~a:[ Dom.class_ "muted" ]
                [
                  Dom.text
                    "Asked to review every pull request: humans on GitHub (their GitHub login, set on their page), \
                     agents in a review task of their own.";
                ];
              (if is_admin m then
                 Dom.elt "form"
                   ~a:[ Dom.class_ "edit reviewers-form"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Save_reviewers)) ]
                   [
                     field ~cls:"edit-reviewers" ~label:"Handles" ~placeholder:"ilias, reviewer-bot" m.reviewers (fun s ->
                         Set_reviewers s);
                     Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary"; Dom.disabled m.busy ] [ Dom.text "Save" ];
                   ]
               else
                 Dom.elt "p" ~a:[ Dom.class_ "muted" ]
                   [ Dom.text (match i.reviewers with [] -> "None." | l -> String.concat ", " (List.map Handle.to_string l)) ]);
              (* The artifact limit (ydc9why4): shown; changed with
                 coalesce project set --max-artifacts (editing here: frpf4jfv). *)
              Dom.elt "h3" [ Dom.text "Artifacts" ];
              Dom.elt "p" ~a:[ Dom.class_ "max-artifacts" ]
                [
                  Dom.text
                    (Printf.sprintf "At most %d a task (or the project). Project admins change it with coalesce project set --max-artifacts N."
                       i.max_artifacts);
                ];
              Common.error_line m.error;
            ]);
    ]
