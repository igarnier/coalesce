(* The task page (SPEC §10.2): fields (editable, with If-Match), the
   operations the caller may perform, prerequisites, dependents and
   children as links, the timeline with a message composer, and the
   artifacts (download, upload). Pure: data from GET .../context, writes as
   Api commands; app.ml lifts them.

   The page refetches the context after each write: a write changes derived
   data (statuses, readiness, the timeline) beyond the task itself. *)

open Coalesce_core
open Coalesce_api

type form = {
  title : string;
  description : string;
  priority : string;
  labels : string;  (** separated by commas or spaces *)
  due : string;  (** YYYY-MM-DD, or empty *)
  acceptance : string;
  links : string;  (** one per line: REL TARGET *)
  fields : string;  (** custom fields, one per line: KEY=VALUE *)
  watchers : string;  (** handles, separated by commas or spaces *)
  reviewers : string;  (** handles: done once they all approve (project admins set them) *)
}

type form_field = Title | Description | Priority | Labels | Due | Acceptance | Links | Fields | Watchers | Reviewers

(** Operations that need a reason. *)
type reasoned = Reopen | Cancel | Force_done | Request_changes

type action = Claim | Steal | Take | Start | Release | Done | Submit | Withdraw | Approve

(** The assign prompt: the project's possible owners (None while loading),
    and the chosen handle ("" until one is chosen). *)
type assign = { candidates : (Handle.t list, string) result option; pick : string }

(** What text on the page needs to link task ids: see {!Common.linkify}. *)
type refs = { r_project : string; known : Id.Set.t }

type t = {
  project : string;
  id : Id.t;
  ctx : V1.Context.t option;
  load_error : string option;
  form : form option;  (** the edit form, when open *)
  form_base : form;  (** the task's values the form started from *)
  form_conflicts : string list;
      (** fields edited in the open form and changed meanwhile by someone
          else (all the refreshes since it opened): shown beside Save, which
          would replace them; cleared when it is saved or cancelled *)
  busy : bool;  (** a write is in flight *)
  error : string option;  (** of the last write *)
  reason : (reasoned * string) option;  (** the reason prompt, when open *)
  reason_round : int option;
      (** the round shown when it was opened: changes are requested on that
          one, whatever was loaded since (4dpmaecz) *)
  assign : assign option;  (** the assign prompt, when open *)
  composer : string;
  composer_kind : string;
  mentions : Mentions.state;  (** the composer's caret and the members a mention notifies (e6mqzxka) *)
  upload : string option;  (** status line of the last upload or download *)
  project_ids : Id.Set.t;
      (** Every task of the project, fetched once, so that any id in text
          links, including those without a digit. *)
  rows : (refs * V1.Timeline.item) list;
      (** The timeline as [Dom.memo] arguments: physically unchanged while
          neither the item nor the page's known ids change. *)
  offline : Handle.Set.t;  (** agents whose host is not running (presence) *)
  show_all : bool;
      (** the whole timeline fetched and shown, not only its latest
          [shown_at_first] items (n230e9a9, j8kjmqq1: a task of thousands
          of entries is not downloaded unless asked); kept across live
          updates *)
  prereq_input : string;  (** the "add a prerequisite" field: an id or a prefix *)
  move : string option;  (** the move prompt, when open: the new parent (an id or a prefix; empty: the root) *)
  confirm_delete : bool;  (** the delete confirmation, when open *)
  deleted : bool;  (** the task was deleted: the app leaves the page *)
}

type msg =
  | Loaded of (V1.Context.t, Api.error) result
  | Refresh
  | Edit
  | Edit_cancel
  | Set_form of form_field * string
  | Save
  | Act of action
  | Ask_reason of reasoned
  | Reason_input of string
  | Reason_confirm
  | Reason_cancel
  | Ask_assign
  | Got_members of (V1.Member.t list, Api.error) result
  | Got_ids of (V1.Task_view.t list, Api.error) result  (** the project's tasks *)
  | Assign_pick of string
  | Assign_confirm
  | Assign_cancel
  | Written of string * (V1.Write_result.t, Api.error) result  (** what was done, result *)
  | Prereq_input of string
  | Ask_move
  | Move_input of string
  | Move_confirm
  | Move_cancel
  | Ask_delete
  | Delete_confirm
  | Delete_cancel
  | Deleted of (unit, Api.error) result
  | Set_watching of Handle.t * bool  (** watch (true) or stop watching the task, as this principal *)
  | Remove_artifact of string
  | Artifact_removed of string * (unit, Api.error) result
  | Add_prereq
  | Remove_prereq of Id.t
  | Composer_input of string * int  (** the composer's text, and its caret in UTF-16 units *)
  | Got_mention_members of (V1.Member.t list, Api.error) result
  | Got_mention_principals of V1.Member.t list * (V1.Principal.t list, Api.error) result
  | Pick_mention of Handle.t  (** a suggested handle, in place of the [@token] at the caret *)
  | Composer_kind of string
  | Post
  | Answer of string  (** post this choice as the answer to the open question *)
  | Post_and_close  (** post the composer's text, closing the open question *)
  | Posted of (unit, Api.error) result
  | Show_earlier  (** the whole timeline, not only its latest items *)
  | Download of string
  | Downloaded of string * Api.response
  | Upload of string * Dom.js_object  (** file name, File *)
  | Uploaded of string * (unit, Api.error) result

(** The agents now offline (presence). *)
let set_offline m offline = if Handle.Set.equal offline m.offline then m else { m with offline }

(* The timeline's items shown at first: the latest; the rest on demand. *)
let shown_at_first = 300

(* The project's ids, for resolving a prefix and linking ids in texts:
   fetched with the page, and again at each refresh (a revision of the
   project), so that a task made since resolves (frpf4jfv). *)
let fetch_ids project = Api.Http (Api.tasks project, fun r -> Got_ids (Api.decode (J.get_list V1.Task_view.of_json) r))

let init ~project id =
  ( {
      project;
      id;
      ctx = None;
      load_error = None;
      form = None;
      form_base =
        { title = ""; description = ""; priority = ""; labels = ""; due = ""; acceptance = ""; links = ""; fields = ""; watchers = ""; reviewers = "" };
      form_conflicts = [];
      busy = false;
      error = None;
      reason = None;
      reason_round = None;
      assign = None;
      composer = "";
      composer_kind = "message";
      mentions = Mentions.init;
      upload = None;
      rows = [];
      offline = Handle.Set.empty;
      show_all = false;
      project_ids = Id.Set.empty;
      prereq_input = "";
      move = None;
      confirm_delete = false;
      deleted = false;
    },
    [
      Api.Http (Api.context ~limit:shown_at_first project id, fun r -> Loaded (Api.decode V1.Context.of_json r));
      fetch_ids project;
    ] )

let refetch m =
  let limit = if m.show_all then None else Some shown_at_first in
  Api.Http (Api.context ?limit m.project m.id, fun r -> Loaded (Api.decode V1.Context.of_json r))

(* Keep the items of the old list that did not change, physically, so that
   [Dom.memo] skips them. *)
let reuse ~equal old fresh =
  let rec go old fresh =
    match (old, fresh) with
    | o :: os, f :: fs -> (if equal o f then o else f) :: go os fs
    | [], fs -> fs
    | _, [] -> []
  in
  go old fresh

let timeline_equal (a : V1.Timeline.item) b = a == b || a = b

let merge_context (old : V1.Context.t option) (c : V1.Context.t) : V1.Context.t =
  match old with
  | None -> c
  | Some o ->
      {
        c with
        task = Common.merge_view (Some o.task) c.task;
        timeline = reuse ~equal:timeline_equal o.timeline c.timeline;
      }

(* The ids a context shows, so that text naming them links even without a
   digit in them. *)
let known_ids m (c : V1.Context.t) =
  let ids (l : V1.Task_view.t list) = List.map (fun (v : V1.Task_view.t) -> v.task.id) l in
  Id.Set.union m.project_ids
    (Id.Set.of_list (c.task.task.id :: List.concat [ ids c.ancestors; ids c.children; ids c.prerequisites; ids c.dependents ]))

let rows_of m (c : V1.Context.t) =
  let refs = { r_project = m.project; known = known_ids m c } in
  let refs =
    match m.rows with
    | (r, _) :: _ when r.r_project = refs.r_project && Id.Set.equal r.known refs.known -> r
    | _ -> refs
  in
  reuse ~equal:(fun (r1, i1) (r2, i2) -> r1 == r2 && i1 == i2) m.rows (List.map (fun i -> (refs, i)) c.timeline)

(* A field value the KEY=VALUE editor cannot hold (frpf4jfv). *)
let multi_line v = String.contains v '\n' || String.contains v '\r'

(* The user's fields the editor leaves alone: shown, not edited, not in a
   patch, so that a change by someone else is not overwritten. *)
let untouched_fields (t : Task.t) =
  List.filter (fun (_, v) -> multi_line v) (Task.String_map.bindings (Task.Host.drop t.fields))

let form_of_task (t : Task.t) =
  {
    title = t.title;
    description = t.description;
    priority = Task.priority_to_string t.priority;
    labels = String.concat ", " (Task.String_set.elements t.labels);
    due = (match t.due with Some d -> Date.to_string d | None -> "");
    acceptance = Option.value t.acceptance ~default:"";
    links = String.concat "\n" (List.map (fun (l : Task.link) -> Task.link_rel_to_string l.rel ^ " " ^ l.target) t.links);
    (* The user's fields only: the agent host's (host.) are its state,
       shown read-only, never in the form (84jyqfmf §3.1); nor one whose
       value has a line break, which one KEY=VALUE line would flatten
       (frpf4jfv): shown read-only beside, never in a patch. *)
    fields =
      String.concat "\n"
        (List.filter_map
           (fun (k, v) -> if multi_line v then None else Some (k ^ "=" ^ v))
           (Task.String_map.bindings (Task.Host.drop t.fields)));
    watchers = String.concat ", " (List.map Handle.to_string (Handle.Set.elements t.watchers));
    reviewers = String.concat ", " (List.map Handle.to_string (Handle.Set.elements t.reviewers));
  }

let split_labels s =
  String.split_on_char ',' s
  |> List.concat_map (String.split_on_char ' ')
  |> List.map String.trim
  |> List.filter (( <> ) "")

(** The patch from the task to the form: only the fields that changed. *)
let patch_of_form (t : Task.t) (f : form) : (Op.patch, string) result =
  let ( let* ) = Result.bind in
  let changed a b = if a = b then None else Some b in
  let* priority =
    if f.priority = Task.priority_to_string t.priority then Ok None
    else Result.map Option.some (Task.priority_of_string f.priority)
  in
  let* due =
    match (String.trim f.due, t.due) with
    | "", None -> Ok None
    | "", Some _ -> Ok (Some None)
    | s, old -> (
        match Date.of_string s with
        | Ok d -> Ok (match old with Some o when Date.equal o d -> None | _ -> Some (Some d))
        | Error e -> Error e)
  in
  let labels = Task.String_set.of_list (split_labels f.labels) in
  let lines s = String.split_on_char '\n' s |> List.map String.trim |> List.filter (( <> ) "") in
  let* links =
    List.fold_right
      (fun l acc ->
        let* acc = acc in
        match String.index_opt l ' ' with
        | None -> Error (Printf.sprintf "Link %S: give REL TARGET, e.g. pr https://…" l)
        | Some i -> (
            let rel = String.sub l 0 i and target = String.trim (String.sub l i (String.length l - i)) in
            match Task.link_rel_of_string rel with
            | Ok rel -> Ok ({ Task.rel; target } :: acc)
            | Error e -> Error ("Link: " ^ e)))
      (lines f.links) (Ok [])
  in
  let* fields =
    List.fold_right
      (fun l acc ->
        let* acc = acc in
        match String.index_opt l '=' with
        | Some i when i > 0 && Task.Host.is_key (String.trim (String.sub l 0 i)) ->
            Error (Printf.sprintf "Field %S: host. fields are the agent host's, not editable here" (String.trim (String.sub l 0 i)))
        | Some i when i > 0 ->
            Ok ((String.trim (String.sub l 0 i), String.trim (String.sub l (i + 1) (String.length l - i - 1))) :: acc)
        | _ -> Error (Printf.sprintf "Field %S: give KEY=VALUE" l))
      (lines f.fields) (Ok [])
  in
  let* watchers =
    List.fold_right
      (fun h acc ->
        let* acc = acc in
        match Handle.of_string h with Ok h -> Ok (Handle.Set.add h acc) | Error e -> Error ("Watcher: " ^ e))
      (split_labels f.watchers) (Ok Handle.Set.empty)
  in
  let* reviewers =
    List.fold_right
      (fun h acc ->
        let* acc = acc in
        match Handle.of_string h with Ok h -> Ok (Handle.Set.add h acc) | Error e -> Error ("Reviewer: " ^ e))
      (split_labels f.reviewers) (Ok Handle.Set.empty)
  in
  let acceptance =
    match (String.trim f.acceptance, t.acceptance) with
    | "", None -> None
    | "", Some _ -> Some None
    | a, Some o when a = String.trim o -> None
    | _, _ -> Some (Some f.acceptance)
  in
  let set_fields = List.filter (fun (k, v) -> Task.String_map.find_opt k t.fields <> Some v) fields in
  let unset_fields =
    List.filter
      (fun k -> not (List.mem_assoc k fields || List.mem_assoc k (untouched_fields t)))
      (List.map fst (Task.String_map.bindings (Task.Host.drop t.fields)))
  in
  Ok
    {
      Op.title = changed t.title (String.trim f.title);
      description = changed t.description f.description;
      priority;
      labels = (if Task.String_set.equal labels t.labels then None else Some labels);
      due;
      acceptance;
      links = (if links = t.links then None else Some links);
      watchers = (if Handle.Set.equal watchers t.watchers then None else Some watchers);
      set_fields;
      unset_fields;
      reviewers = (if Handle.Set.equal reviewers t.reviewers then None else Some reviewers);
    }

(* Reassigning an in-progress leaf takes it from whoever works on it: the
   prompt says so, and the request sets [steal] (SPEC §4, O6). *)
let in_progress_leaf (v : V1.Task_view.t) = v.leaf && (Task.status v.task) = Task.In_progress

let shown_round m = Option.map (fun (c : V1.Context.t) -> c.task.task.round) m.ctx
let with_round round fields = fields @ match round with Some r -> [ ("round", `Int r) ] | None -> []

let action_request m (a : action) =
  let p = m.project and id = m.id in
  match a with
  | Claim -> ("claim", Api.action p id "claim" [ ("steal", `Bool false) ])
  | Steal -> ("steal", Api.action p id "claim" [ ("steal", `Bool true) ])
  | Take -> ("take", Api.action p id "assign" [ ("steal", `Bool false) ])
  | Start -> ("start", Api.action p id "start" [])
  | Release -> ("release", Api.action p id "release" [])
  | Done -> ("done", Api.action p id "complete" [ ("force", `Bool false) ])
  | Submit -> ("submit for review", Api.action p id "complete" [ ("force", `Bool false) ])
  | Withdraw -> ("withdraw from review", Api.action p id "start" [])
  | Approve -> ("approve", Api.action p id "review" (with_round (shown_round m) [ ("verdict", `String "approve") ]))

let reasoned_request m r reason =
  let p = m.project and id = m.id in
  match r with
  | Reopen -> ("reopen", Api.action p id "reopen" [ ("reason", `String reason) ])
  | Cancel -> ("cancel", Api.action p id "cancel" [ ("reason", `String reason) ])
  | Force_done -> ("done", Api.action p id "complete" [ ("force", `Bool true); ("reason", `String reason) ])
  | Request_changes ->
      ( "request changes",
        Api.action p id "review" (with_round m.reason_round [ ("verdict", `String "request_changes"); ("body", `String reason) ]) )

let write m (what, req) =
  ({ m with busy = true; error = None }, [ Api.Http (req, fun r -> Written (what, Api.decode V1.Write_result.of_json r)) ])

(* The task changed while the form is open (another writer): the fields
   the user did not touch follow the new values, the others keep the edits. *)
let rebase ~base ~fresh (f : form) =
  let pick b n f = if f = b then n else f in
  {
    title = pick base.title fresh.title f.title;
    description = pick base.description fresh.description f.description;
    priority = pick base.priority fresh.priority f.priority;
    labels = pick base.labels fresh.labels f.labels;
    due = pick base.due fresh.due f.due;
    acceptance = pick base.acceptance fresh.acceptance f.acceptance;
    links = pick base.links fresh.links f.links;
    fields = pick base.fields fresh.fields f.fields;
    watchers = pick base.watchers fresh.watchers f.watchers;
    reviewers = pick base.reviewers fresh.reviewers f.reviewers;
  }

(* The fields changed both in the open form and by someone else since it
   started from [base], to different values: those a save would overwrite. *)
let conflicts ~base ~fresh (f : form) =
  let c name b n f = if f <> b && n <> b && n <> f then [ name ] else [] in
  List.concat
    [
      c "title" base.title fresh.title f.title;
      c "description" base.description fresh.description f.description;
      c "priority" base.priority fresh.priority f.priority;
      c "labels" base.labels fresh.labels f.labels;
      c "due date" base.due fresh.due f.due;
      c "acceptance criteria" base.acceptance fresh.acceptance f.acceptance;
      c "links" base.links fresh.links f.links;
      c "fields" base.fields fresh.fields f.fields;
      c "watchers" base.watchers fresh.watchers f.watchers;
      c "reviewers" base.reviewers fresh.reviewers f.reviewers;
    ]

(* A task of the project named by its id or a prefix (Id.resolve_prefix,
   the server's and the CLI's resolution). *)
(* A task of the project named by its id or a prefix (Id.resolve_prefix,
   the server's and the CLI's resolution) over the ids last fetched. A full
   id passes straight through, known or not: the server checks it, and a
   task made since the last fetch is still found (frpf4jfv). *)
let resolve ids s =
  match Id.of_string s with Ok id -> Ok id | Error _ -> Id.resolve_prefix ~mem:(fun id -> Id.Set.mem id ids) (Id.Set.to_seq ids) s

(* An unresolved prefix: the ids are as of the page's last refresh, and a
   full id works for a task made since. *)
let not_found s = "No task of this project starts with " ^ s ^ " (as of the page's last refresh); its full id works for a task made since."

let update m = function
  | Loaded (Ok c) ->
      let c = merge_context m.ctx c in
      let m = { m with ctx = Some c; rows = rows_of m c; load_error = None } in
      let fresh = form_of_task c.task.task in
      let m =
        match m.form with
        | Some f when fresh <> m.form_base ->
            (* A field edited here and changed meanwhile: said beside Save
               until the form closes, not overwritten silently (84jyqfmf §5). *)
            let found = conflicts ~base:m.form_base ~fresh f in
            let form_conflicts = m.form_conflicts @ List.filter (fun x -> not (List.mem x m.form_conflicts)) found in
            { m with form = Some (rebase ~base:m.form_base ~fresh f); form_base = fresh; form_conflicts }
        | _ -> m
      in
      (m, [])
  | Loaded (Error e) -> ({ m with load_error = Some (Api.describe e) }, [])
  | Got_ids (Ok l) ->
      let m = { m with project_ids = Id.Set.of_list (List.map (fun (v : V1.Task_view.t) -> v.task.id) l) } in
      ((match m.ctx with Some c -> { m with rows = rows_of m c } | None -> m), [])
  | Got_ids (Error _) -> (m, [])  (* ids without a digit then stay plain text *)
  | Refresh -> (m, [ refetch m; fetch_ids m.project ])
  | Edit -> (
      match m.ctx with
      | Some c ->
          let f = form_of_task c.task.task in
          ({ m with form = Some f; form_base = f; form_conflicts = []; error = None }, [])
      | None -> (m, []))
  | Edit_cancel -> ({ m with form = None; form_conflicts = []; error = None }, [])
  | Set_form (field, v) -> (
      match m.form with
      | None -> (m, [])
      | Some f ->
          let f =
            match field with
            | Title -> { f with title = v }
            | Description -> { f with description = v }
            | Priority -> { f with priority = v }
            | Labels -> { f with labels = v }
            | Due -> { f with due = v }
            | Acceptance -> { f with acceptance = v }
            | Links -> { f with links = v }
            | Fields -> { f with fields = v }
            | Watchers -> { f with watchers = v }
            | Reviewers -> { f with reviewers = v }
          in
          ({ m with form = Some f }, []))
  | Save -> (
      match (m.form, m.ctx) with
      | Some f, Some c -> (
          match patch_of_form c.task.task f with
          | Error e -> ({ m with error = Some e }, [])
          | Ok patch when patch = Op.empty_patch -> ({ m with form = None }, [])
          | Ok patch -> write m ("edit", Api.patch ~etag:c.task.etag m.project m.id patch))
      | _ -> (m, []))
  | Act a -> write m (action_request m a)
  | Ask_reason r -> ({ m with reason = Some (r, ""); reason_round = shown_round m; error = None }, [])
  | Reason_input s -> ({ m with reason = Option.map (fun (r, _) -> (r, s)) m.reason }, [])
  | Reason_cancel -> ({ m with reason = None }, [])
  (* One in flight: not sent twice (the prompt stays open until it is done). *)
  | Reason_confirm when m.busy -> (m, [])
  | Reason_confirm -> (
      match m.reason with
      | Some (_, s) when String.trim s = "" -> ({ m with error = Some "A reason is required." }, [])
      | Some (r, s) -> write m (reasoned_request m r (String.trim s))
      | None -> (m, []))
  | Ask_assign ->
      ( { m with assign = Some { candidates = None; pick = "" }; reason = None; error = None },
        [ Api.read (Api.members m.project) (fun r -> Got_members r) ] )
  | Got_members r -> (
      match m.assign with
      | None -> (m, [])
      | Some a ->
          (* Viewers cannot own tasks (SPEC §1.3); the current owner is no choice. *)
          let owner = Option.map (fun (c : V1.Context.t) -> c.task.task.owner) m.ctx in
          let candidates =
            match r with
            | Error e -> Error ("Cannot list the members: " ^ Api.describe e)
            | Ok l ->
                Ok
                  (List.filter_map
                     (fun (x : V1.Member.t) ->
                       if x.role = V1.Role.Viewer || Some x.handle = owner then None else Some x.handle)
                     l
                  |> List.sort Handle.compare)
          in
          ({ m with assign = Some { a with candidates = Some candidates } }, []))
  | Assign_pick pick -> ({ m with assign = Option.map (fun a -> { a with pick }) m.assign }, [])
  | Assign_cancel -> ({ m with assign = None }, [])
  | Assign_confirm -> (
      match (m.assign, m.ctx) with
      | Some { pick = ""; _ }, _ -> ({ m with error = Some "Choose the new owner." }, [])
      | Some { pick; _ }, Some c ->
          let m, cmds =
            write m
              ( "assign",
                Api.action m.project m.id "assign" [ ("owner", `String pick); ("steal", `Bool (in_progress_leaf c.task)) ] )
          in
          ({ m with assign = None }, cmds)
      | _ -> (m, []))
  | Written (what, Ok w) ->
      let ctx =
        match (m.ctx, w.task) with
        | Some c, Some v -> Some { c with task = Common.merge_view (Some c.task) v }
        | c, _ -> c
      in
      let form, form_conflicts = if what = "edit" then (None, []) else (m.form, m.form_conflicts) in
      (* The reason prompt closes once its write is done: refused, what was
         typed is still there (4dpmaecz). *)
      let reason = match m.reason with Some (r, _) when fst (reasoned_request m r "") = what -> None | r -> r in
      ({ m with ctx; busy = false; form; form_conflicts; reason }, [ refetch m ])
  | Written (what, Error e) ->
      let error = Printf.sprintf "Cannot %s: %s" what (Api.describe e) in
      (* 412: someone changed the task meanwhile. Show the current version and
         keep the edits, so that saving again overwrites knowingly. *)
      if e.code = "precondition_failed" then
        ( {
            m with
            busy = false;
            error =
              Some
                "The task was changed meanwhile: the page now shows the current version, with your \
                 edits on top. Save again to apply them, or cancel.";
          },
          [ refetch m ] )
      else ({ m with busy = false; error = Some error }, [])
  | Ask_move -> ({ m with move = Some ""; confirm_delete = false; error = None }, [])
  | Move_input s -> ({ m with move = Option.map (fun _ -> s) m.move }, [])
  | Move_cancel -> ({ m with move = None }, [])
  | Move_confirm when m.busy -> (m, [])
  | Move_confirm -> (
      match m.move with
      | None -> (m, [])
      | Some input -> (
          let s = String.lowercase_ascii (String.trim input) in
          let target =
            if s = "" then Ok None
            else
              match resolve m.project_ids s with
              | Ok p when Id.equal p m.id -> Error "A task cannot be its own parent."
              | Ok p -> Ok (Some p)
              | Error `Not_found -> Error (not_found s)
              | Error (`Ambiguous _) -> Error ("Several tasks start with " ^ s ^ ": type more of the id.")
          in
          match target with
          | Error e -> ({ m with error = Some e }, [])
          | Ok parent ->
              let m, cmds =
                write m
                  ( "move",
                    Api.action m.project m.id "move" [ ("parent", match parent with Some p -> `String (Id.to_string p) | None -> `Null) ] )
              in
              ({ m with move = None }, cmds)))
  | Ask_delete -> ({ m with confirm_delete = true; move = None; error = None }, [])
  | Delete_cancel -> ({ m with confirm_delete = false }, [])
  | Delete_confirm when m.busy -> (m, [])
  | Delete_confirm ->
      ( { m with busy = true; error = None },
        [
          Api.Http
            ( Api.request Api.DELETE [ "projects"; m.project; "tasks"; Id.to_string m.id ],
              fun r -> Deleted (if Api.ok r then Ok () else Error (Api.error_of_response r)) );
        ] )
  | Deleted (Ok ()) -> ({ m with busy = false; confirm_delete = false; deleted = true }, [])
  | Deleted (Error e) -> ({ m with busy = false; confirm_delete = false; error = Some ("Cannot delete: " ^ Api.describe e) }, [])
  | Set_watching (_, _) when m.busy -> (m, [])
  | Set_watching (h, on) -> (
      match m.ctx with
      | None -> (m, [])
      | Some c ->
          let w = c.task.task.watchers in
          let watchers = if on then Handle.Set.add h w else Handle.Set.remove h w in
          if Handle.Set.equal w watchers then (m, [])
          else write m ((if on then "watch" else "stop watching"), Api.patch ~etag:c.task.etag m.project m.id { Op.empty_patch with watchers = Some watchers }))
  | Remove_artifact _ when m.busy -> (m, [])
  | Remove_artifact path ->
      ( { m with busy = true; error = None },
        [
          Api.Http
            ( Api.request Api.DELETE (Api.artifact_path m.project m.id path),
              fun r -> Artifact_removed (path, if Api.ok r then Ok () else Error (Api.error_of_response r)) );
        ] )
  | Prereq_input s -> ({ m with prereq_input = s }, [])
  | Add_prereq when m.busy -> (m, [])
  | Add_prereq -> (
      (* An id, or a prefix of exactly one of the project's tasks. *)
      let s = String.lowercase_ascii (String.trim m.prereq_input) in
      match resolve m.project_ids s with
      | _ when s = "" -> (m, [])
      | Ok p when Id.equal p m.id -> ({ m with error = Some "A task cannot wait for itself." }, [])
      | Ok p ->
          let m, cmds =
            write m
              ( "add the prerequisite",
                Api.request Api.PUT [ "projects"; m.project; "tasks"; Id.to_string m.id; "deps"; Id.to_string p ] )
          in
          ({ m with prereq_input = "" }, cmds)
      | Error `Not_found -> ({ m with error = Some (not_found s) }, [])
      | Error (`Ambiguous _) -> ({ m with error = Some ("Several tasks start with " ^ s ^ ": type more of the id.") }, []))
  | Remove_prereq _ when m.busy -> (m, [])
  | Remove_prereq p ->
      write m
        ( "remove the prerequisite",
          Api.request Api.DELETE [ "projects"; m.project; "tasks"; Id.to_string m.id; "deps"; Id.to_string p ] )
  | Composer_input (s, caret) ->
      let mentions, load = Mentions.typed m.mentions ~text:s ~caret_utf16:caret in
      ({ m with composer = s; mentions }, if load then [ Api.read (Api.members m.project) (fun r -> Got_mention_members r) ] else [])
  (* The members a mention notifies (Mentions.notified): the list, then the
     principals for who is disabled; none on a failure (no suggestion). *)
  | Got_mention_members (Ok l) -> (m, [ Api.read Api.principals (fun r -> Got_mention_principals (l, r)) ])
  | Got_mention_members (Error _) -> ({ m with mentions = Mentions.loaded m.mentions [] }, [])
  | Got_mention_principals (l, r) ->
      ({ m with mentions = Mentions.loaded m.mentions (Mentions.notified l (match r with Ok p -> p | Error _ -> [])) }, [])
  | Pick_mention h -> (
      match Mentions.token ~text:m.composer ~caret:(Mentions.caret m.mentions) with
      | None -> (m, [])
      | Some t ->
          let text, caret = Mentions.insert ~text:m.composer t h in
          let caret16 = Mentions.byte_to_utf16 text caret in
          let mentions, _ = Mentions.typed m.mentions ~text ~caret_utf16:caret16 in
          ({ m with composer = text; mentions }, [ Effects.Set_caret { selector = "textarea.composer-body"; caret = caret16 } ]))
  | Show_earlier ->
      (* Fetched now, not revealed: the page held only the latest. *)
      let m = { m with show_all = true } in
      (m, [ refetch m ])
  | Composer_kind k -> ({ m with composer_kind = k }, [])
  | Post ->
      if String.trim m.composer = "" then (m, [])
      else
        ( { m with busy = true; error = None },
          [
            Api.Http
              ( Api.post_entry m.project m.id m.composer_kind m.composer,
                fun r -> Posted (Result.map ignore (Api.decode (fun _ -> ()) r)) );
          ] )
  | Post_and_close ->
      if String.trim m.composer = "" then (m, [])
      else
        ( { m with busy = true; error = None },
          [
            Api.Http
              ( Api.post_entry ~resolve:true m.project m.id m.composer_kind m.composer,
                fun r -> Posted (Result.map ignore (Api.decode (fun _ -> ()) r)) );
          ] )
  | Answer choice ->
      ( { m with busy = true; error = None },
        [
          Api.Http
            ( Api.post_entry m.project m.id "message" choice,
              fun r -> Posted (Result.map ignore (Api.decode (fun _ -> ()) r)) );
        ] )
  | Posted (Ok ()) -> ({ m with busy = false; composer = ""; mentions = Mentions.reset m.mentions }, [ refetch m ])
  | Posted (Error e) -> ({ m with busy = false; error = Some ("Cannot post: " ^ Api.describe e) }, [])
  | Download path ->
      let name = match List.rev (String.split_on_char '/' path) with n :: _ -> n | [] -> path in
      ( { m with upload = Some ("Downloading " ^ path ^ "…") },
        [ Api.Download (Api.get (Api.artifact_path m.project m.id path), name, fun r -> Downloaded (path, r)) ] )
  | Downloaded (path, r) ->
      let upload =
        if Api.ok r then None else Some (Printf.sprintf "Cannot download %s: %s" path (Api.describe (Api.error_of_response r)))
      in
      ({ m with upload }, [])
  | Upload (name, file) ->
      ( { m with upload = Some ("Uploading " ^ name ^ "…") },
        [
          Api.Http
            (Api.put_artifact m.project m.id name file, fun r -> Uploaded (name, Result.map ignore (Api.decode (fun _ -> ()) r)));
        ] )
  | Artifact_removed (path, Ok ()) -> ({ m with busy = false; upload = Some ("Removed " ^ path ^ ".") }, [ refetch m ])
  | Artifact_removed (path, Error e) ->
      ({ m with busy = false; error = Some (Printf.sprintf "Cannot remove %s: %s" path (Api.describe e)) }, [])
  | Uploaded (name, Ok ()) -> ({ m with upload = Some ("Uploaded " ^ name ^ ".") }, [ refetch m ])
  | Uploaded (name, Error e) -> ({ m with upload = Some (Printf.sprintf "Cannot upload %s: %s" name (Api.describe e)) }, [])

(* ---------- Which operations the caller may perform (SPEC §4) ---------- *)

(** The buttons to show; the server checks again. *)
let actions ~me (v : V1.Task_view.t) =
  let t = v.task in
  let mine = Handle.equal t.owner me in
  let terminal = Eff.is_terminal v.effective_status in
  let reviewed = not (Handle.Set.is_empty t.reviewers) in
  let in_review = (Task.status t) = Task.In_review in
  List.concat
    [
      (* Review (SPEC §3.2): a reviewer's verdict. *)
      (if v.leaf && in_review && Handle.Set.mem me t.reviewers then [ `Act Approve; `Ask Request_changes ] else []);
      (if v.leaf && (Task.status t) = Task.Todo && not mine then [ `Act Claim ] else []);
      (if v.leaf && (Task.status t) = Task.In_progress && not mine then [ `Act Steal ] else []);
      (if (not terminal) && (not mine) && not (v.leaf && ((Task.status t) = Task.In_progress || in_review)) then [ `Act Take ]
       else []);
      (if v.leaf && (Task.status t) = Task.Todo && mine then [ `Act Start ] else []);
      (if v.leaf && in_review && mine then [ (if Task.approved t then `Act Done else `Act Withdraw) ] else []);
      (if v.leaf && (not terminal) && (not in_review) && mine then
         [ (if not (V1.Task_view.is_ready v.readiness) then `Ask Force_done else if reviewed then `Act Submit else `Act Done) ]
       else []);
      (if v.leaf && (Task.status t) = Task.In_progress && mine then [ `Act Release ] else []);
      (if v.leaf && (Task.status t) = Task.Done then [ `Ask Reopen ] else []);
      (if not terminal then [ `Assign ] else []);
      (if not terminal then [ `Ask Cancel ] else []);
    ]

let action_label = function
  | `Act Claim -> "Claim"
  | `Act Steal -> "Steal"
  | `Act Take -> "Take"
  | `Act Start -> "Start"
  | `Act Release -> "Give back"
  | `Act Done -> "Done"
  | `Act Submit -> "Submit for review"
  | `Act Withdraw -> "Withdraw from review"
  | `Act Approve -> "Approve"
  | `Ask Request_changes -> "Request changes…"
  | `Ask Force_done -> "Done (force)…"
  | `Ask Reopen -> "Reopen…"
  | `Ask Cancel -> "Cancel…"
  | `Assign -> "Assign…"

let action_title = function
  | `Act Claim -> "Become the owner and start it (claim)"
  | `Act Steal -> "Take it from its owner, who has it in progress, and start it"
  | `Act Take -> "Become the owner"
  | `Act Start -> "Mark it in progress"
  | `Act Release -> "Stop working on it: back to todo, still yours"
  | `Act Done -> "Mark it done"
  | `Act Submit -> "Done when its reviewers all approve: ask them"
  | `Act Withdraw -> "Back to in progress, to change it before its reviewers answer"
  | `Act Approve -> "Approve it: done once every reviewer approves"
  | `Ask Request_changes -> "Send it back to its owner, saying what to change"
  | `Ask Force_done -> "Some prerequisites are not satisfied: completing needs a reason"
  | `Ask Reopen -> "Back to todo; dependents are notified"
  | `Ask Cancel -> "Cancel it and every open task below it"
  | `Assign -> "Make another member the owner"

let reasoned_label = function
  | Reopen -> "Reopen"
  | Cancel -> "Cancel the task"
  | Force_done -> "Complete anyway"
  | Request_changes -> "Request changes"

(* ---------- View ---------- *)

let text_block refs cls s =
  Dom.elt "div"
    ~a:[ Dom.class_ ("text md " ^ cls); Dom.attr "dir" "auto" ]
    (Markdown.render ~text:(Common.linkify ~known:refs.known refs.r_project) s)

let task_line project (v : V1.Task_view.t) extra =
  let t = v.task in
  Dom.elt "li" ~key:(Id.to_string t.id)
    ~a:[ Dom.class_ ("task-line " ^ Common.status_class v.effective_status); Dom.attr "data-id" (Id.to_string t.id) ]
    (extra
    @ [
        Common.link ~cls:"id" (Common.task_href project t.id) [ Dom.text (Id.to_string t.id) ];
        Common.link ~cls:"title" (Common.task_href project t.id) [ Dom.line t.title ];
        Common.status_badge v.effective_status;
        Common.readiness_badge v.readiness;
        Dom.txt_span ~a:[ Dom.class_ "owner" ] (Handle.to_string t.owner);
      ])

let task_list ?(empty = "None.") items =
  match items with
  | [] -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text empty ]
  | items -> Dom.elt "ul" ~a:[ Dom.class_ "task-lines" ] items

let section title children = Dom.elt "section" (Dom.elt "h3" [ Dom.line title ] :: children)


let timeline_item ((refs, item) : refs * V1.Timeline.item) =
  match item with
  | Entry e ->
      let kind = Entry.kind_to_string e.kind in
      Dom.elt "li"
        ~a:[ Dom.class_ ("entry kind-" ^ kind) ]
        [
          Dom.div
            ~a:[ Dom.class_ "entry-head" ]
            [
              Dom.txt_span ~a:[ Dom.class_ "author" ] (Handle.to_string e.author);
              Dom.txt_span ~a:[ Dom.class_ "badge kind" ] kind;
              (* Written by the author's agent host as itself (SPEC §5.1). *)
              (if e.via_host then Dom.txt_span ~a:[ Dom.class_ "badge host"; Dom.attr "title" "Written by its agent host, not by the agent" ] "agent host"
               else Dom.text "");
              Dom.txt_span ~a:[ Dom.class_ "at" ] (Common.time e.at);
            ];
          text_block refs "body" e.body;
          (match e.choices with
          | [] -> Dom.text ""
          | l -> Dom.elt "p" ~a:[ Dom.class_ "choices muted" ] [ Dom.text ("Choices: " ^ String.concat " · " l) ]);
        ]
  | Revision r ->
      Dom.elt "li"
        ~a:[ Dom.class_ "revision" ]
        [
          Dom.txt_span ~a:[ Dom.class_ "at" ] (Common.time r.at);
          Dom.txt_span ~a:[ Dom.class_ "author" ] r.actor;
          Dom.elt "span" ~a:[ Dom.class_ "summary" ] (Common.linkify ~known:refs.known refs.r_project r.summary);
          (* Its reason, its author's words (ba0yx3ht), as an entry's body. *)
          (match r.reason with Some reason -> text_block refs "body reason" reason | None -> Dom.text "");
        ]

(* The open question (§5.1): who asked, whose turn it is, and its choices
   as buttons for those it was asked of (picking one closes it). *)
let open_question (c : V1.Context.t) =
  match c.task.task.waiting with
  | Some w when not (Eff.is_terminal c.task.effective_status) -> Some w
  | _ -> None

(* The asker and the task's owner may close it (from the composer). *)
let can_close ~me (c : V1.Context.t) =
  match open_question c with
  | Some w -> Handle.equal me w.by || Handle.Set.mem me w.on || Handle.equal me c.task.task.owner
  | None -> false

let answer_box ~me m (c : V1.Context.t) =
  match open_question c with
  | None -> Dom.text ""
  | Some w ->
      let names s = String.concat ", " (List.map Handle.to_string (Handle.Set.elements s)) in
      let turn = Task.waiting_for w in
      let status =
        Printf.sprintf "Question by %s, open since %s; %s." (Handle.to_string w.by) (Common.time w.since)
          (if Handle.Set.mem me turn then "your turn" else "waiting on " ^ names turn)
      in
      let buttons =
        if Handle.Set.mem me w.on && w.choices <> [] then
          List.map
            (fun choice ->
              Dom.elt "button"
                ~a:[ Dom.type_button; Dom.class_ "choice"; Dom.disabled m.busy; Dom.onclick (fun _ -> Answer choice) ]
                [ Dom.text choice ])
            w.choices
        else []
      in
      Dom.div ~a:[ Dom.class_ "answer" ] (Dom.txt_span ~a:[ Dom.class_ "muted" ] status :: buttons)

let field_input ?(tag = "input") ~cls ~label value field =
  Dom.elt "label"
    ~a:[ Dom.class_ ("field " ^ cls) ]
    [
      Dom.txt_span label;
      Dom.elt tag ~a:[ Dom.class_ cls; Dom.value value; Dom.oninput (fun s -> Set_form (field, s)) ] [];
    ]

let edit_form ?(untouched = []) m (f : form) =
  Dom.elt "form"
    ~a:[ Dom.class_ "edit"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Save)) ]
    [
      field_input ~cls:"edit-title" ~label:"Title" f.title Title;
      field_input ~tag:"textarea" ~cls:"edit-description" ~label:"Description (markdown)" f.description Description;
      Dom.div
        ~a:[ Dom.class_ "row-fields" ]
        [
          Dom.elt "label"
            ~a:[ Dom.class_ "field" ]
            [
              Dom.txt_span "Priority";
              Dom.elt "select"
                ~a:[ Dom.class_ "edit-priority"; Dom.onchange (fun s -> Set_form (Priority, s)) ]
                (List.map
                   (fun p -> Dom.elt "option" ~a:[ Dom.value p; Dom.bool_prop "selected" (p = f.priority) ] [ Dom.text p ])
                   [ "p0"; "p1"; "p2"; "p3" ]);
            ];
          field_input ~cls:"edit-labels" ~label:"Labels" f.labels Labels;
          field_input ~cls:"edit-due" ~label:"Due (YYYY-MM-DD)" f.due Due;
        ];
      field_input ~tag:"textarea" ~cls:"edit-acceptance" ~label:"Acceptance criteria" f.acceptance Acceptance;
      field_input ~tag:"textarea" ~cls:"edit-links" ~label:"Links, one per line: REL TARGET (rel: commit, pr, issue, file, url, other)"
        f.links Links;
      field_input ~tag:"textarea" ~cls:"edit-fields" ~label:"Custom fields, one per line: KEY=VALUE" f.fields Fields;
      (match untouched with
      | [] -> Dom.text ""
      | l ->
          Dom.elt "p"
            ~a:[ Dom.class_ "muted untouched-fields" ]
            [
              Dom.text
                ("Not editable here, their values having several lines (kept as they are): "
                ^ String.concat ", " (List.map fst l)
                ^ ". Edit them with the CLI: coalesce task edit --set KEY=VALUE.");
            ]);
      field_input ~cls:"edit-watchers" ~label:"Watchers (handles)" f.watchers Watchers;
      field_input ~cls:"edit-reviewers" ~label:"Reviewers (handles; done once they all approve; project admins set them)"
        f.reviewers Reviewers;
      Dom.div
        ~a:[ Dom.class_ "buttons" ]
        ([
           Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary save"; Dom.disabled m.busy ] [ Dom.text "Save" ];
           Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Edit_cancel) ] [ Dom.text "Cancel" ];
         ]
        @
        match m.form_conflicts with
        | [] -> []
        | l ->
            [
              Dom.txt_span ~a:[ Dom.class_ "form-conflicts" ]
                (Printf.sprintf "Changed meanwhile by someone else: %s. Saving replaces what they wrote." (String.concat ", " l));
            ]);
    ]

let rec actions_bar ~me m (v : V1.Task_view.t) =
  let buttons =
    List.map
      (fun a ->
        let msg = match a with `Act x -> Act x | `Ask r -> Ask_reason r | `Assign -> Ask_assign in
        Dom.elt "button"
          ~a:
            [
              Dom.type_button;
              Dom.class_ "action";
              Dom.attr "title" (action_title a);
              Dom.disabled (m.busy || m.reason <> None || m.assign <> None);
              Dom.onclick (fun _ -> msg);
            ]
          [ Dom.text (action_label a) ])
      (actions ~me v)
    @
    (if m.form = None then
       [ Dom.elt "button" ~a:[ Dom.type_button; Dom.class_ "action edit-button"; Dom.onclick (fun _ -> Edit) ] [ Dom.text "Edit" ] ]
     else [])
    @ (let watching = Handle.Set.mem me v.task.watchers in
       [
         Dom.elt "button"
           ~a:
             [
               Dom.type_button;
               Dom.class_ "action watch-button";
               Dom.attr "title" (if watching then "Stop being notified of its changes" else "Be notified of its changes");
               Dom.disabled m.busy;
               Dom.onclick (fun _ -> Set_watching (me, not watching));
             ]
           [ Dom.text (if watching then "Unwatch" else "Watch") ];
         Dom.elt "button"
           ~a:[ Dom.type_button; Dom.class_ "action move-button"; Dom.disabled m.busy; Dom.onclick (fun _ -> Ask_move) ]
           [ Dom.text "Move…" ];
       ]
       (* O10: a leaf nothing depends on. *)
       @
       if v.leaf && v.dependents = [] then
         [
           Dom.elt "button"
             ~a:[ Dom.type_button; Dom.class_ "action delete-button"; Dom.disabled m.busy; Dom.onclick (fun _ -> Ask_delete) ]
             [ Dom.text "Delete…" ];
         ]
       else [])
    @
    (* O1: the parent is not effectively cancelled and not a done leaf. *)
    if v.effective_status = Eff.Cancelled || (v.leaf && (Task.status v.task) = Task.Done) then []
    else
      [
        Common.link ~cls:"button add-subtask"
          (Route.to_hash (Route.New_task (m.project, Some m.id)))
          [ Dom.text "Add subtask" ];
      ]
  in
  Dom.div
    ~a:[ Dom.class_ "actions" ]
    (buttons
    @ (match m.reason with
    | None -> []
    | Some (r, s) ->
        [
          Dom.elt "form"
            ~a:[ Dom.class_ "reason"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Reason_confirm)) ]
            [
              Dom.input
                ~a:
                  [
                    Dom.class_ "reason-input";
                    Dom.attr "placeholder" "Reason";
                    Dom.value s;
                    Dom.oninput (fun s -> Reason_input s);
                    Dom.autofocus;
                  ]
                [];
              Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary" ] [ Dom.text (reasoned_label r) ];
              Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Reason_cancel) ] [ Dom.text "Back" ];
            ];
        ])
    @ (match m.move with
      | None -> []
      | Some s ->
          [
            Dom.elt "form"
              ~a:[ Dom.class_ "move"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Move_confirm)) ]
              [
                Dom.input
                  ~a:
                    [
                      Dom.class_ "move-input";
                      Dom.attr "placeholder" "New parent: its id or a prefix (empty: the root)";
                      Dom.value s;
                      Dom.oninput (fun s -> Move_input s);
                      Dom.autofocus;
                    ]
                  [];
                Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary" ]
                  [ Dom.text (if String.trim s = "" then "Move to the root" else "Move") ];
                Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Move_cancel) ] [ Dom.text "Back" ];
              ];
          ])
    @ (if m.confirm_delete then
         [
           Dom.div
             ~a:[ Dom.class_ "confirm-delete" ]
             [
               Dom.txt_span "Delete this task and its log for good? Cancelling keeps the history.";
               Dom.elt "button"
                 ~a:[ Dom.type_button; Dom.class_ "primary danger"; Dom.onclick (fun _ -> Delete_confirm) ]
                 [ Dom.text "Delete" ];
               Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Delete_cancel) ] [ Dom.text "Back" ];
             ];
         ]
       else [])
    @ match m.assign with None -> [] | Some a -> [ assign_prompt v a ])

and assign_prompt (v : V1.Task_view.t) a =
  let back = Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Assign_cancel) ] [ Dom.text "Back" ] in
  match a.candidates with
  | None -> Dom.div ~a:[ Dom.class_ "assign" ] [ Dom.txt_span ~a:[ Dom.class_ "muted" ] "Loading the members…"; back ]
  | Some (Error e) -> Dom.div ~a:[ Dom.class_ "assign" ] [ Dom.txt_span ~a:[ Dom.class_ "error" ] e; back ]
  | Some (Ok []) ->
      Dom.div ~a:[ Dom.class_ "assign" ]
        [ Dom.txt_span ~a:[ Dom.class_ "muted" ] "No other member can own tasks in this project."; back ]
  | Some (Ok handles) ->
      let option h = Dom.elt "option" ~a:[ Dom.value h; Dom.bool_prop "selected" (h = a.pick) ] [ Dom.text h ] in
      Dom.elt "form"
        ~a:[ Dom.class_ "assign"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Assign_confirm)) ]
        ([
           Dom.elt "select"
             ~a:[ Dom.class_ "assign-owner"; Dom.onchange (fun s -> Assign_pick s) ]
             (Dom.elt "option" ~a:[ Dom.value ""; Dom.bool_prop "selected" (a.pick = "") ] [ Dom.text "New owner…" ]
             :: List.map (fun h -> option (Handle.to_string h)) handles);
           Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary" ] [ Dom.text "Assign" ];
           back;
         ]
        @
        if in_progress_leaf v then
          [
            Dom.txt_span ~a:[ Dom.class_ "muted" ]
              (Handle.to_string v.task.owner ^ " has it in progress; they will be notified.");
          ]
        else [])

let dl items = Dom.elt "dl" (List.concat_map (fun (k, v) -> [ Dom.elt "dt" [ Dom.text k ]; Dom.elt "dd" [ v ] ]) items)

let details ?(offline = Handle.Set.empty) project (v : V1.Task_view.t) =
  let t = v.task in
  let opt k f = function Some x -> [ (k, f x) ] | None -> [] in
  let txt s = Dom.text s in
  dl
    (List.concat
       [
         [
           ( "Owner",
             if (Task.status t) = Task.In_progress && Handle.Set.mem t.owner offline then
               txt (Handle.to_string t.owner ^ " (offline: its agent host is not running)")
             else txt (Handle.to_string t.owner) );
           ("Priority", txt (Task.priority_to_string t.priority));
         ];
         (if Task.String_set.is_empty t.labels then [] else [ ("Labels", Common.labels t) ]);
         opt "Due" (fun d -> txt (Date.to_string d)) t.due;
         (if v.leaf then [] else [ ("Stored status", txt (Task.status_to_string (Task.status t))) ]);
         [ ("Created", txt (Common.time t.created_at ^ " by " ^ Handle.to_string t.created_by)) ];
         opt "Closed" (fun (c : Task.closure) -> txt (Common.time c.at ^ " by " ^ Handle.to_string c.by)) (Task.closed t);
         opt "Reason" txt (Task.close_reason t);
         opt "Cancelled via" (fun i -> Common.link (Common.task_href project i) [ txt (Id.to_string i) ]) (Task.cancelled_via t);
         (if Id.Set.is_empty (Task.forced_over t) then []
          else
            [
              ( "Forced over",
                Dom.elt "span"
                  (List.concat_map
                     (fun i -> [ Dom.text " "; Common.link ~cls:"id-ref" (Common.task_href project i) [ txt (Id.to_string i) ] ])
                     (Id.Set.elements (Task.forced_over t))) );
            ]);
         (if Handle.Set.is_empty t.watchers then []
          else [ ("Watchers", txt (String.concat ", " (List.map Handle.to_string (Handle.Set.elements t.watchers)))) ]);
         (match t.links with
         | [] -> []
         | l ->
             [
               ( "Links",
                 Dom.elt "ul" ~a:[ Dom.class_ "links" ]
                   (List.map
                      (fun (k : Task.link) ->
                        Dom.elt "li"
                          [
                            Dom.text (Task.link_rel_to_string k.rel ^ ": ");
                            (if String.starts_with ~prefix:"http://" k.target || String.starts_with ~prefix:"https://" k.target
                             then Dom.elt "a" ~a:[ Dom.attr "href" k.target; Dom.attr "rel" "noopener noreferrer" ] [ Dom.line k.target ]
                             else
                               match Id.of_string k.target with
                               | Ok i -> Common.link ~cls:"id-ref" (Common.task_href project i) [ Dom.line k.target ]
                               | Error _ -> Dom.line k.target);
                          ])
                      l) );
             ]);
         (* Its fields; the agent host's (host.) last, read-only. *)
         List.map
           (* One-line values: escaped whole (Shown.inline), then linked. *)
           (fun (k, x) -> (k, Dom.elt "span" (Common.linkify project (Coalesce_core.Shown.to_string (Coalesce_core.Shown.inline x)))))
           (Task.String_map.bindings (Task.Host.drop t.fields) @ Task.String_map.bindings (Task.Host.only t.fields));
       ])

let view ~me m =
  match (m.ctx, m.load_error) with
  | None, Some e -> Common.error_line (Some e)
  | None, None -> Dom.elt "p" ~a:[ Dom.class_ "loading" ] [ Dom.text "Loading…" ]
  | Some c, _ ->
      let v = c.task and t = c.task.task in
      let project = m.project in
      let direct = t.depends_on in
      let state_of id = Option.value (List.assoc_opt id v.prerequisites) ~default:"" in
      let refs = { r_project = project; known = known_ids m c } in
      Dom.div
        ~a:[ Dom.class_ "task-page" ]
        [
          (* A refresh that failed, the page already loaded (frpf4jfv): said,
             not hidden behind what was shown before (a deletion elsewhere,
             the network). Cleared by the next one that succeeds. *)
          (match m.load_error with
          | Some e ->
              Dom.elt "p"
                ~a:[ Dom.class_ "error stale" ]
                [ Dom.text ("Could not refresh this page: " ^ e ^ ". What is shown was loaded before, and may be out of date.") ]
          | None -> Dom.text "");
          Dom.elt "nav"
            ~a:[ Dom.class_ "breadcrumb" ]
            (Common.link (Route.to_hash (Route.Tree project)) [ Dom.text "Tasks" ]
            :: List.concat_map
                 (fun (a : V1.Task_view.t) ->
                   [ Dom.text " › "; Common.link (Common.task_href project a.task.id) [ Dom.line a.task.title ] ])
                 c.ancestors);
          Dom.elt "h2"
            ~a:[ Dom.class_ (Common.status_class v.effective_status) ]
            [
              Dom.line_span ~a:[ Dom.class_ "task-title" ] t.title;
              Dom.txt_span ~a:[ Dom.class_ "id" ] (Id.to_string t.id);
              Common.status_badge v.effective_status;
              Common.readiness_badge v.readiness;
              Common.waiting_badge v;
            ];
          actions_bar ~me m v;
          Common.error_line m.error;
          (match m.form with Some f -> edit_form ~untouched:(untouched_fields t) m f | None -> Dom.text "");
          details ~offline:m.offline project v;
          section "Description" [ text_block refs "description" t.description ];
          (match t.acceptance with Some a -> section "Acceptance" [ text_block refs "acceptance" a ] | None -> Dom.text "");
          section "Prerequisites"
            [
              task_list
                (List.map
                   (fun (p : V1.Task_view.t) ->
                     let st = state_of p.task.id in
                     task_line project p
                       ([ Dom.txt_span ~a:[ Dom.class_ ("badge prereq-" ^ st) ] st ]
                       @
                       if Id.Set.mem p.task.id direct then
                         [
                           Dom.elt "button"
                             ~a:
                               [
                                 Dom.type_button;
                                 Dom.class_ "link remove-prereq";
                                 Dom.attr "title" "This task no longer waits for it";
                                 Dom.disabled m.busy;
                                 Dom.onclick (fun _ -> Remove_prereq p.task.id);
                               ]
                             [ Dom.text "Remove" ];
                         ]
                       else [ Dom.txt_span ~a:[ Dom.class_ "via"; Dom.attr "title" "Inherited from an ancestor: remove it there" ] "inherited" ]))
                   c.prerequisites);
              Dom.elt "form"
                ~a:[ Dom.class_ "add-prereq"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Add_prereq)) ]
                [
                  Dom.input
                    ~a:
                      [
                        Dom.class_ "add-prereq-input";
                        Dom.attr "placeholder" "Wait for another task: its id or a prefix";
                        Dom.value m.prereq_input;
                        Dom.oninput (fun s -> Prereq_input s);
                      ]
                    [];
                  Dom.elt "button"
                    ~a:[ Dom.type_ "submit"; Dom.disabled (m.busy || String.trim m.prereq_input = "") ]
                    [ Dom.text "Add" ];
                ];
            ];
          section "Dependents"
            [ task_list ~empty:"No task depends on this one." (List.map (fun d -> task_line project d []) c.dependents) ];
          (if v.leaf then Dom.text ""
           else section "Children" [ task_list (List.map (fun ch -> task_line project ch []) c.children) ]);
          section "Artifacts"
            [
              (match c.artifacts with
              | [] -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "None." ]
              | l ->
                  Dom.elt "ul" ~a:[ Dom.class_ "artifacts" ]
                    (List.map
                       (fun (path, _) ->
                         Dom.elt "li" ~key:path
                           [
                             Dom.elt "button"
                               ~a:[ Dom.type_button; Dom.class_ "link download"; Dom.onclick (fun _ -> Download path) ]
                               [ Dom.text path ];
                             Dom.text " ";
                             Dom.elt "button"
                               ~a:
                                 [
                                   Dom.type_button;
                                   Dom.class_ "link remove-artifact";
                                   Dom.disabled m.busy;
                                   Dom.onclick (fun _ -> Remove_artifact path);
                                 ]
                               [ Dom.text "Remove" ];
                           ])
                       l));
              Dom.elt "label"
                ~a:[ Dom.class_ "upload" ]
                [
                  Dom.text "Upload a file: ";
                  Dom.input
                    ~a:
                      [
                        Dom.type_ "file";
                        Dom.class_ "upload-input";
                        Dom.on "change"
                          Dom.Decoder.(
                            try_
                              (map2
                                 (fun name file -> Upload (name, file))
                                 (field "target.files.0.name" string) (field "target.files.0" object_)));
                      ]
                    [];
                ];
              (match m.upload with Some s -> Dom.elt "p" ~a:[ Dom.class_ "upload-status muted" ] [ Dom.text s ] | None -> Dom.text "");
            ];
          section "Timeline"
            [
              (* Its latest items at first (n230e9a9), the earlier ones on
                 demand. *)
              (let shown = List.length m.rows in
               let hidden = if m.show_all then 0 else max 0 (c.timeline_total - shown) in
               let rows = m.rows in
               Dom.div
                 [
                   (if hidden = 0 then Dom.text ""
                    else
                      Dom.elt "button"
                        ~a:[ Dom.class_ "show-earlier"; Dom.attr "type" "button"; Dom.onclick (fun _ -> Show_earlier) ]
                        [ Dom.text (Printf.sprintf "Show the %d earlier" hidden) ]);
                   Dom.elt "ol" ~a:[ Dom.class_ "timeline" ] (List.map (fun r -> Dom.memo timeline_item r) rows);
                 ]);
              answer_box ~me m c;
              Dom.elt "form"
                ~a:[ Dom.class_ "composer"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Post)) ]
                [
                  Dom.elt "textarea"
                    ~a:
                      [
                        Dom.class_ "composer-body";
                        Dom.attr "rows" "4";
                        Dom.attr "placeholder" "Write a message (markdown; @handle mentions)";
                        Dom.value m.composer;
                        (* The text and the caret, wherever it moves
                           (typing, the arrows, a click): the token for the
                           mentions is the one at the caret. *)
                        Dom.on "input" (Mentions.decoder (fun s c -> Composer_input (s, c)));
                        Dom.on "keyup" (Mentions.decoder (fun s c -> Composer_input (s, c)));
                        Dom.on "click" (Mentions.decoder (fun s c -> Composer_input (s, c)));
                      ]
                    [];
                  Mentions.view m.mentions ~text:m.composer ~pick:(fun h -> Pick_mention h);
                  Dom.div
                    ~a:[ Dom.class_ "buttons" ]
                    [
                      Dom.elt "select"
                        ~a:[ Dom.class_ "composer-kind"; Dom.onchange (fun s -> Composer_kind s) ]
                        (List.map
                           (fun k -> Dom.elt "option" ~a:[ Dom.value k; Dom.bool_prop "selected" (k = m.composer_kind) ] [ Dom.text k ])
                           [ "message"; "question"; "note"; "decision"; "handoff" ]);
                      Dom.elt "button"
                        ~a:[ Dom.type_ "submit"; Dom.class_ "primary post"; Dom.disabled (m.busy || String.trim m.composer = "") ]
                        [ Dom.text "Post" ];
                      (if can_close ~me c then
                         Dom.elt "button"
                           ~a:
                             [
                               Dom.type_button;
                               Dom.class_ "post-close";
                               Dom.attr "title" "Post, and close the open question";
                               Dom.disabled (m.busy || String.trim m.composer = "");
                               Dom.onclick (fun _ -> Post_and_close);
                             ]
                           [ Dom.text "Post and close" ]
                       else Dom.text "");
                    ];
                ];
            ];
        ]
