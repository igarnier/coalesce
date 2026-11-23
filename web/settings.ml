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
  dirty : bool;  (** the form differs from what was fetched *)
  busy : bool;
  error : string option;
  saved : string option;  (** what the last write did *)
  reviewers : string;  (** the reviewers field: handles, separated by commas or spaces *)
  warnings : string list;
      (** the project's warnings (SPEC §3.6, W1–W4), from the last load
          (a save's answer has none) *)
}

type msg =
  | Got_info of (V1.Project_info.t, Api.error) result
  | Refresh
  | Set_url of string
  | Set_branch of string
  | Save
  | Remove
  | Saved of string * (V1.Project_info.t, Api.error) result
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
      dirty = false;
      busy = false;
      error = None;
      saved = None;
      reviewers = "";
      warnings = [];
    },
    [ fetch project ] )

(* The form as the fetched settings have it. *)
let reset m (i : V1.Project_info.t) =
  let m = { m with reviewers = String.concat ", " (List.map Handle.to_string i.reviewers) } in
  match i.repository with
  | Some r -> { m with info = Some i; url = r.url; branch = r.branch; dirty = false }
  | None -> { m with info = Some i; url = ""; branch = "main"; dirty = false }

let is_admin m = match m.info with Some i -> i.role = V1.Role.Admin | None -> false

let write ?(field = "repository") m ~what value =
  let body = Api.Json (`Assoc [ (field, value) ]) in
  ( { m with busy = true; error = None; saved = None },
    [
      Api.Http
        (Api.request Api.PATCH [ "projects"; m.project ] ~body, fun r -> Saved (what, Api.decode V1.Project_info.of_json r));
    ] )

let update m = function
  (* A load that succeeds clears an earlier one's error (84jyqfmf §5). *)
  | Got_info (Ok i) ->
      let m = { m with load_error = None; warnings = i.warnings } in
      ((if m.dirty then { m with info = Some i } else reset m i), [])
  | Got_info (Error e) -> ({ m with load_error = Some (Api.describe e) }, [])
  | Refresh -> (m, [ fetch m.project ])
  | Set_url url -> ({ m with url; dirty = true; saved = None }, [])
  | Set_branch branch -> ({ m with branch; dirty = true; saved = None }, [])
  | (Save | Remove) when m.busy -> (m, [])
  | Save -> (
      let url = String.trim m.url and branch = String.trim m.branch in
      let branch = if branch = "" then "main" else branch in
      if url = "" then ({ m with error = Some "A URL is required."; saved = None }, [])
      else
        (* The server checks the url and the branch as the CLI does
           (Project_file.check_repository): its message is shown as is. *)
        write m ~what:"Saved."
          (V1.Project_info.repository_to_json { kind = "git"; url; branch }))
  | Remove -> write m ~what:"Removed." `Null
  | Set_reviewers s -> ({ m with reviewers = s; dirty = true; saved = None }, [])
  | Save_reviewers when m.busy -> (m, [])
  | Save_reviewers ->
      let l =
        String.split_on_char ',' m.reviewers
        |> List.concat_map (String.split_on_char ' ')
        |> List.map String.trim
        |> List.filter (( <> ) "")
      in
      (* The server checks each is a member: its message shown as is. *)
      write ~field:"reviewers" m ~what:"Reviewers saved." (`List (List.map (fun h -> `String h) l))
  | Saved (what, Ok i) -> ({ (reset m i) with busy = false; saved = Some what }, [])
  | Saved (_, Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])

(* ---------- View ---------- *)

let field ~cls ~label ?(placeholder = "") value f =
  Vdom.elt "label"
    ~a:[ Vdom.class_ "field" ]
    [
      Vdom.txt_span label;
      Vdom.input ~a:[ Vdom.class_ cls; Vdom.value value; Vdom.attr "placeholder" placeholder; Vdom.oninput f ] [];
    ]

let current (i : V1.Project_info.t) =
  match i.repository with
  | Some r ->
      Vdom.elt "p" ~a:[ Vdom.class_ "repository" ]
        [ Vdom.elt "code" [ Vdom.text r.url ]; Vdom.text ", branch "; Vdom.elt "code" [ Vdom.text r.branch ] ]
  | None -> Vdom.elt "p" ~a:[ Vdom.class_ "repository muted" ] [ Vdom.text "No repository." ]

let view m =
  Vdom.div
    ~a:[ Vdom.class_ "settings" ]
    [
      Vdom.elt "h2" [ Vdom.text "Settings" ];
      (match (m.info, m.load_error) with
      | _, Some e -> Common.error_line (Some e)
      | None, None -> Vdom.elt "p" ~a:[ Vdom.class_ "loading" ] [ Vdom.text "Loading…" ]
      | Some i, None ->
          Vdom.div
            [
              Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
                [ Vdom.text (Printf.sprintf "Project %s (%s). Your role: %s." i.name i.id (V1.Role.to_string i.role)) ];
              (* What is allowed but worth a look (SPEC §3.6): tasks left
                 with someone who is no longer a member, a review a subtask
                 escapes, … For the project's admins, who can act on them. *)
              (match (m.warnings, i.role) with
              | (_ :: _ as l), V1.Role.Admin ->
                  Vdom.div ~a:[ Vdom.class_ "warnings" ]
                    [
                      Vdom.elt "h3" [ Vdom.text "Warnings" ];
                      Vdom.elt "ul" (List.map (fun w -> Vdom.elt "li" (Common.linkify i.id w)) l);
                    ]
              | _ -> Vdom.text "");
              Vdom.elt "h3" [ Vdom.text "Repository" ];
              Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
                [
                  Vdom.text
                    "The code the project's agents work on (git). An agent host running sandboxes seeds them from \
                     its branch and pushes each finished task to a coalesce/<task> branch there.";
                ];
              current i;
              (if is_admin m then
                 Vdom.elt "form"
                   ~a:[ Vdom.class_ "edit repository-form"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Save)) ]
                   [
                     Vdom.div
                       ~a:[ Vdom.class_ "row-fields" ]
                       [
                         field ~cls:"edit-url" ~label:"URL" ~placeholder:"git@github.com:owner/repo.git" m.url (fun s ->
                             Set_url s);
                         field ~cls:"edit-branch" ~label:"Branch" ~placeholder:"main" m.branch (fun s -> Set_branch s);
                       ];
                     Vdom.div
                       ~a:[ Vdom.class_ "buttons" ]
                       ([ Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary"; Vdom.disabled m.busy ] [ Vdom.text "Save" ] ]
                       @ (if i.repository <> None then
                            [
                              Vdom.elt "button"
                                ~a:[ Vdom.type_button; Vdom.class_ "remove-repository"; Vdom.disabled m.busy; Vdom.onclick (fun _ -> Remove) ]
                                [ Vdom.text "Remove" ];
                            ]
                          else [])
                       @ match m.saved with Some s -> [ Vdom.txt_span ~a:[ Vdom.class_ "saved muted" ] s ] | None -> []);
                   ]
               else Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text "Only the project's admins can change it." ]);
              Vdom.elt "h3" [ Vdom.text "Reviewers" ];
              Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
                [
                  Vdom.text
                    "Asked to review every pull request: humans on GitHub (their GitHub login, set on their page), \
                     agents in a review task of their own.";
                ];
              (if is_admin m then
                 Vdom.elt "form"
                   ~a:[ Vdom.class_ "edit reviewers-form"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Save_reviewers)) ]
                   [
                     field ~cls:"edit-reviewers" ~label:"Handles" ~placeholder:"ilias, reviewer-bot" m.reviewers (fun s ->
                         Set_reviewers s);
                     Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary"; Vdom.disabled m.busy ] [ Vdom.text "Save" ];
                   ]
               else
                 Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
                   [ Vdom.text (match i.reviewers with [] -> "None." | l -> String.concat ", " (List.map Handle.to_string l)) ]);
              Common.error_line m.error;
            ]);
    ]
