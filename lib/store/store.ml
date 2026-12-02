(* One project's store: a branch of a bare git repository holding the files
   of SPEC §7. The server is the only writer through this module; other
   commits (pushes) are picked up by [sync].

   Writes are serialized per store by a mutex. Each operation becomes exactly
   one commit (§8.1), the branch moves by compare-and-swap, and on a lost race
   the operation is re-applied on the new head (§8.2). *)

open Coalesce_core
open Coalesce_format

let committer = { Git.name = "coalesce"; email = "coalesce@coalesce.invalid"; date = "" }
let author_email h = Handle.to_string h ^ "@coalesce.invalid"

(* ---------- Snapshots ---------- *)

type snapshot = {
  commit : Git.oid;
  project : Project_file.t;
  state : State.t;
  etags : string Id.Map.t;
      (** each task's etag (SPEC §8.3): a digest of its task.md printed
          without the host's value, so that the host's writes (O14) do
          not fail the If-Match of people's and agents' edits; a file
          that does not parse: its blob *)
  parse_errors : (string * string) list;  (** path, message *)
  refused : (string * Validate.violation list) list;
      (** path, and why its task's fields make no state (fn442ta6): the
          violations Validate gave such a record before the type *)
  problems : string list Lazy.t;
      (** Every problem that makes the store invalid: unparseable files and
          invariant violations. A store with problems is read-only (§8.4).
          Lazy: a snapshot produced by a validated operation is known valid. *)
}

let problems snap = Lazy.force snap.problems

(* The violations to report, given the files reported as unreadable: a
   dangling parent or prerequisite naming a task whose own file is reported
   is the same problem seen again (its children and dependents would each
   say so, burying the cause), so it is not reported (fn442ta6). Only the
   report: the state still lacks that task, and the store stays read-only
   by the file's own problem. A reference to a task that does not exist at
   all is still I2. *)
let reported_violations parse_errors refused state =
  let unreadable =
    List.fold_left
      (fun s path -> match Layout.classify path with Layout.Task_file id -> Id.Set.add id s | _ -> s)
      Id.Set.empty
      (List.map fst parse_errors @ List.map fst refused)
  in
  List.filter
    (function
      | Validate.Dangling_parent { parent = p; _ } | Dangling_dep { prereq = p; _ } -> not (Id.Set.mem p unreadable)
      | _ -> true)
    (Validate.violations state)

(* A refused task's violations, first, by the printer Validate's use: the
   same words as before the type (fn442ta6). *)
let refused_violations refused = List.concat_map snd refused

let check_problems parse_errors refused state =
  lazy
    (List.map (fun (path, msg) -> Printf.sprintf "%s: %s" path msg) parse_errors
    @ List.map (Format.asprintf "%a" Validate.pp_violation)
        (refused_violations refused @ reported_violations parse_errors refused state))

let rechecked snap = { snap with problems = check_problems snap.parse_errors snap.refused snap.state }

(* The question a task's waiting is on, in its log at [commit]: the one
   its file names ([given]), which must be a question of that task by its
   asker; or, in a file written before waitings named their entry, the
   question by its asker at its time (the latest such). None: the store is
   inconsistent, said as a problem (not invented). *)
(* A new entry's key in [target]'s log at [snap] (Entry.Key.fresh: after
   the same second's), and its file's path. *)
let fresh_key git rs (snap : snapshot) target (entry : Entry.t) =
  let dir = Layout.entries_dir target in
  let existing = List.filter_map (fun (e : Git.entry) -> Entry.Key.of_filename (Filename.basename e.path)) (Git.ls_tree ~dir git snap.commit) in
  let key = Entry.Key.fresh ~existing ~at:entry.at rs in
  (key, dir ^ "/" ^ Entry.Key.filename key)

let resolve_waiting git commit id ~by ~since given =
  let dir = Layout.entries_dir (Entry.Task id) in
  (* The question asked at [since] (the key holds the entry's time): read
     directly; absent, it is no question. *)
  let question_by_asker key =
    Entry.Key.at_matches key since
    &&
    match Git.show git commit (dir ^ "/" ^ Entry.Key.filename key) with
    | Some content -> (
        match Entry_file.parse content with
        | Ok e -> e.kind = Entry.Question && Handle.equal e.author by
        | Error _ -> false)
    | None -> false
  in
  match given with
  | Some key ->
      if question_by_asker key then Ok key
      else Error (Entry.Key.to_string key ^ " is no question of this task by its asker at its time")
  | None -> (
      let names = List.map (fun (e : Git.entry) -> Filename.basename e.path) (Git.ls_tree ~dir git commit) in
      let at_since = List.filter_map (fun n -> match Entry.Key.of_filename n with Some k when Entry.Key.at_matches k since -> Some k | _ -> None) names in
      match List.find_opt question_by_asker (List.rev (List.sort Entry.Key.compare at_since)) with
      | Some key -> Ok key
      | None -> Error "no question of this task by its asker at that time")

(* A task's etag (SPEC §8.3): its file printed without the host's value,
   digested, so that a host's write leaves people's If-Match standing. *)
let task_etag (t : Task.t) = Digest.to_hex (Digest.string (Task_file.print { t with hosted = Hosted.empty }))

let parse_task git commit path id content =
  match Task_file.parse ~resolve_waiting:(resolve_waiting git commit id) ~id content with
  | Ok t -> Ok t
  | Error e -> Error (path, e)

(* A task file's failure, kept where it is reported. *)
let file_error (snap_errors, snap_refused) (path, (e : Task_file.error)) =
  match e with
  | Syntax msg -> (snap_errors @ [ (path, msg) ], snap_refused)
  | Refused vs -> (snap_errors, snap_refused @ [ (path, vs) ])

(* The load check of an entry file (xqx4jqjp): whether the store can read
   it, that is, show it in its log, by its key. Only that: its content
   parses, and its name is a key named after its time. FROZEN: this is also
   the definition of what a push may repair (delete, or replace with a
   readable entry), so a rule added here would make entries that were
   valid deletable. New rules for entries go in the push check, never
   here. *)
let entry_problem ~path content =
  match Entry_file.parse content with
  | Error msg -> Some msg
  | Ok e -> (
      match Entry.Key.of_filename (Filename.basename path) with
      | Some key when Entry.Key.at_matches key e.at -> None
      | _ -> Some "its file name is not named after the entry's time (at)")

(* Every entry file of [commit] the store cannot read, with why: a pass of
   its own (the whole log of every task), made when a store is opened, not
   by every load (a push's check loads snapshots too). *)
let entry_errors git commit =
  let files = List.filter (fun (e : Git.entry) -> match Layout.classify e.path with Entry _ -> true | _ -> false) (Git.ls_tree git commit) in
  List.combine files (Git.cat_blobs git (List.map (fun (e : Git.entry) -> e.oid) files))
  |> List.filter_map (fun ((e : Git.entry), content) -> Option.map (fun m -> (e.path, m)) (entry_problem ~path:e.path content))

let load_snapshot git commit =
  let files = Git.ls_tree git commit in
  let wanted =
    List.filter_map
      (fun (e : Git.entry) ->
        match Layout.classify e.path with
        | Project_file -> Some (e, `Project)
        | Task_file id -> Some (e, `Task id)
        | _ -> None)
      files
  in
  let contents = Git.cat_blobs git (List.map (fun ((e : Git.entry), _) -> e.oid) wanted) in
  let project = ref None and tasks = ref [] and etags = ref Id.Map.empty and errors = ref [] and refused = ref [] in
  let etag_of id oid = function Ok t -> etags := Id.Map.add id (task_etag t) !etags | Error _ -> etags := Id.Map.add id (oid : Git.oid :> string) !etags in
  List.iter2
    (fun ((e : Git.entry), kind) content ->
      match kind with
      | `Project -> (
          match Project_file.parse content with
          | Ok p -> project := Some p
          | Error msg -> errors := (e.path, msg) :: !errors)
      | `Task id -> (
          let parsed = parse_task git commit e.path id content in
          etag_of id e.oid parsed;
          match parsed with
          | Ok t -> tasks := t :: !tasks
          | Error (path, Task_file.Syntax msg) -> errors := (path, msg) :: !errors
          | Error (path, Task_file.Refused vs) -> refused := (path, vs) :: !refused))
    wanted contents;
  match !project with
  | None -> Error (Printf.sprintf "%s: missing or invalid %s" (commit :> string) Layout.project_file)
  | Some project ->
      let state = State.of_tasks !tasks and parse_errors = List.rev !errors and refused = List.rev !refused in
      Ok
        {
          commit;
          project;
          state;
          etags = !etags;
          parse_errors;
          refused;
          problems = check_problems parse_errors refused state;
        }

(* Entries added by a diff, with their parsed contents. *)
type added_entry = { target : Entry.target; entry : Entry.t }

(** Move a snapshot forward to [commit] using the tree diff. Returns the
    entries added on the way (for event computation) and the changed paths. *)
let advance git snap commit =
  let diff = Git.diff_tree git snap.commit commit in
  let paths = List.map (fun (d : Git.diff_entry) -> d.path) diff in
  let blobs =
    List.filter_map
      (fun (d : Git.diff_entry) ->
        if d.change = Deleted then None
        else
          match Layout.classify d.path with
          | Project_file | Task_file _ | Entry _ -> Some d.new_oid
          | _ -> None)
      diff
  in
  let contents = Hashtbl.create 16 in
  List.iter2 (Hashtbl.replace contents) blobs (Git.cat_blobs git blobs);
  let without_error path errs = List.filter (fun (p, _) -> p <> path) errs in
  let snap, added =
    List.fold_left
      (fun (snap, added) (d : Git.diff_entry) ->
        let snap =
          { snap with parse_errors = without_error d.path snap.parse_errors; refused = without_error d.path snap.refused }
        in
        match (Layout.classify d.path, d.change) with
        | Task_file id, Deleted ->
            ({ snap with state = State.remove snap.state id; etags = Id.Map.remove id snap.etags }, added)
        | Task_file id, _ -> (
            let parsed = parse_task git commit d.path id (Hashtbl.find contents d.new_oid) in
            let etag = match parsed with Ok t -> task_etag t | Error _ -> (d.new_oid :> string) in
            let etags = Id.Map.add id etag snap.etags in
            match parsed with
            | Ok t -> ({ snap with state = State.add snap.state t; etags }, added)
            | Error err ->
                let parse_errors, refused = file_error (snap.parse_errors, snap.refused) err in
                ({ snap with state = State.remove snap.state id; etags; parse_errors; refused }, added))
        | Project_file, Deleted ->
            ({ snap with parse_errors = snap.parse_errors @ [ (d.path, "deleted") ] }, added)
        | Project_file, _ -> (
            match Project_file.parse (Hashtbl.find contents d.new_oid) with
            | Ok project -> ({ snap with project }, added)
            | Error msg -> ({ snap with parse_errors = snap.parse_errors @ [ (d.path, msg) ] }, added))
        | Entry (target, _), Added -> (
            let content = Hashtbl.find contents d.new_oid in
            match (entry_problem ~path:d.path content, Entry_file.parse content) with
            | None, Ok entry -> (snap, { target; entry } :: added)
            | Some msg, _ | None, Error msg -> ({ snap with parse_errors = snap.parse_errors @ [ (d.path, msg) ] }, added))
        | _ -> (snap, added))
      ({ snap with commit }, [])
      diff
  in
  (rechecked snap, List.rev added, paths)

(* ---------- Pushes (SPEC §8.4) ---------- *)

(* The pre-receive hook only hands the ref updates over to
   [coalesce admin pre-receive], which calls [check_push]. *)
let hook_script ~exe ~branch ~sizes =
  Printf.sprintf
    "#!/bin/sh\n\
     # Installed by coalesce (SPEC 8.4): rejects pushes that would break the\n\
     # store's invariants. Generated: rewritten whenever the server opens this store,\n\
     # with the server's sizes (vebfwbj9).\n\
     exec %s admin pre-receive --branch %s --sizes %s\n"
    (Filename.quote exe) (Filename.quote branch) (Filename.quote (Sizes.to_arg sizes))

(** Install (or update) the pre-receive hook of a bare repository, running
    the coalesce executable [exe]. Also sets [core.hooksPath] in the
    repository's own configuration, so that a [core.hooksPath] in the
    configuration of the user running git cannot disable the hook. *)
let install_hook ~sizes (git : Git.t) ~exe ~branch =
  let exe = if Filename.is_relative exe then Filename.concat (Sys.getcwd ()) exe else exe in
  let hooks = Filename.concat (Git.git_dir git) "hooks" in
  (try Unix.mkdir hooks 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let path = Filename.concat hooks "pre-receive" in
  let content = hook_script ~exe ~branch ~sizes in
  let current = try Some (In_channel.with_open_bin path In_channel.input_all) with Sys_error _ -> None in
  if current <> Some content then begin
    (* Replaced atomically: a push may be running the old hook. *)
    let tmp = path ^ ".tmp" in
    Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o755 tmp (fun oc ->
        Out_channel.output_string oc content);
    Unix.chmod tmp 0o755;
    Unix.rename tmp path
  end;
  if Git.get_config git "core.hooksPath" <> Some "hooks" then Git.set_config git "core.hooksPath" "hooks"

let is_zero_oid (s : Git.oid) = String.for_all (( = ) '0') (s :> string)

(** Ref updates [(old, new, ref)] read from a pre-receive hook's input. *)
let parse_push_input s =
  String.split_on_char '\n' s
  |> List.filter_map (fun line ->
         match String.split_on_char ' ' (String.trim line) with
         | [ old_; new_; ref_name ] -> Some (old_, new_, ref_name)
         | _ -> None)

(** Reasons to reject a push made of [updates] (empty: accept it). Only the
    store branch may be pushed; it must move forward (no deletion, no forced
    update), and its new head must have no problems: no unparseable file and
    no broken invariant I1-I8. Within a pre-receive hook, [git] must be
    created with [~quarantine:true] to see the pushed objects. *)
let check_push ~sizes git ~branch updates =
  let branch_ref = Git.branch_ref branch in
  List.concat_map
    (fun (old_s, new_s, ref_name) ->
      (* git writes these: an oid that is not one never reaches a command
         (the type: only Git.oid makes one, checked). *)
      match (Git.oid old_s, Git.oid new_s) with
      | None, _ | _, None -> [ Printf.sprintf "%s: not an object id (%S, %S)" ref_name old_s new_s ]
      | Some old_, Some new_ ->
      if ref_name <> branch_ref then
        [ Printf.sprintf "%s: only %s can be pushed to this repository" ref_name branch_ref ]
      else if is_zero_oid new_ then [ Printf.sprintf "%s: the store branch cannot be deleted" ref_name ]
      else if (not (is_zero_oid old_)) && not (Git.is_ancestor git ~ancestor:old_ new_) then
        [ Printf.sprintf "%s: not a fast-forward of %s; merge or rebase, then push again" ref_name (old_ :> string) ]
      else
        (* The state before the push, loaded once for every rule below
           (None: a first push, or a state that does not load: a push is
           also how a broken store is repaired). *)
        let before = if is_zero_oid old_ then None else Result.to_option (load_snapshot git old_) in
        (* The project file before the push, read by itself (it parses on
           its own, whatever else is broken): what the artifact limit's
           rules judge by. *)
        let project_before =
          if is_zero_oid old_ then None
          else Option.bind (Git.show git old_ Layout.project_file) (fun c -> Result.to_option (Project_file.parse c))
        in
        (* As the server will take it (84jyqfmf §1.8): the whole snapshot,
           and the entries the push adds or replaces (a repair, below),
           parsed as [advance] parses them (a first push: all of them). *)
        let entry_errors () =
          let entries =
            if is_zero_oid old_ then
              List.filter_map
                (fun (e : Git.entry) -> match Layout.classify e.path with Entry _ -> Some (e.path, e.oid) | _ -> None)
                (Git.ls_tree git new_)
            else
              List.filter_map
                (fun (d : Git.diff_entry) ->
                  match (Layout.classify d.path, d.change) with
                  | Entry _, (Added | Modified) -> Some (d.path, d.new_oid)
                  | _ -> None)
                (Git.diff_tree git old_ new_)
          in
          List.filter_map
            (fun ((path, _), content) ->
              match Entry_file.parse content with
              | Ok e when not (Text.is_valid_utf8 e.Entry.body && List.for_all Text.is_valid_utf8 e.choices) ->
                  Some (path, "not valid UTF-8")
              (* The host's mark is the server's to set, from the host's own
                 write (SPEC §5.1): never by a push. *)
              | Ok e when e.Entry.via_host -> Some (path, "via_host is set by the server only: a push cannot set it")
              (* No more than a post may hold (hyvyfy85). *)
              | Ok e when Result.is_error (Sizes.body sizes e.body) -> Some (path, Result.get_error (Sizes.body sizes e.body))
              (* The file's name is the entry's key in its log: named after
                 its time (log order and identity rest on it). *)
              | Ok e
                when match Entry.Key.of_filename (Filename.basename path) with
                     | Some key -> not (Entry.Key.at_matches key e.at)
                     | None -> true ->
                  Some (path, "its file name is not named after the entry's time (at)")
              | Ok _ -> None
              | Error msg -> Some (path, msg))
            (List.combine entries (Git.cat_blobs git (List.map snd entries)))
        in
        (* Entries are append-only (SPEC §7): a push adds entry files, and
           never modifies or deletes one, except with its task (a task
           deleted by the push goes with its entries), or one that is
           unreadable before the push (xqx4jqjp, Ilias's choice): a repair,
           its file deleted or replaced with a readable entry (checked as an
           added one, above). Unreadable is the load check's, as the file
           stands before the push; every readable entry stays as it is. *)
        let unreadable_before path =
          match Git.show git old_ path with Some content -> entry_problem ~path content <> None | None -> false
        in
        let rewritten (snap : snapshot) =
          if is_zero_oid old_ then []
          else
            List.filter_map
              (fun (d : Git.diff_entry) ->
                match (Layout.classify d.path, d.change) with
                | Entry _, (Modified | Deleted) when unreadable_before d.path -> None
                | Entry _, Modified -> Some (Printf.sprintf "%s: entries are append-only: it cannot be modified" d.path)
                | Entry (Entry.Task id, _), Deleted when not (State.mem snap.state id) -> None
                | Entry _, Deleted -> Some (Printf.sprintf "%s: entries are append-only: it cannot be deleted" d.path)
                | _ -> None)
              (Git.diff_tree git old_ new_)
        in
        (* The review is not bypassed by a push (84jyqfmf §3.2): what has an
           operation of its own, checked against roles there (reviewers:
           project admins; verdicts: reviewers), a push may not change (a
           task's reviewers, verdicts and round), nor may it move a task with
           reviewers into or out of review, or to done. *)
        let review_changes (snap : snapshot) =
          match before with
          | None -> []
          | Some before ->
                Id.Map.fold
                  (fun id (t : Task.t) acc ->
                    match State.find before.state id with
                    | Some b
                      when not
                             (Handle.Set.equal b.reviewers t.reviewers
                             && List.equal Task.equal_verdict b.verdicts t.verdicts
                             && b.round = t.round) ->
                        Printf.sprintf "%s: reviewers, verdicts and rounds change through the API only (review, edit)"
                          (Id.to_string id)
                        :: acc
                    | Some b
                      when (Task.status b) <> (Task.status t)
                           (* Before or after: a push changing the owner to a
                              reviewer would otherwise leave none. *)
                           && not
                                (Handle.Set.is_empty (Task.effective_reviewers b)
                                && Handle.Set.is_empty (Task.effective_reviewers t))
                           && ((Task.status t) = In_review || (Task.status b) = In_review || (Task.status t) = Done) ->
                        Printf.sprintf "%s: a task with reviewers is submitted, withdrawn and completed through the API only"
                          (Id.to_string id)
                        :: acc
                    (* The host's state (the host. fields): the owner's host writes it,
                       through the API only (84jyqfmf §3.1). *)
                    | Some b when not (Task.String_map.equal String.equal (Task.Host.only b.fields) (Task.Host.only t.fields)) ->
                        Printf.sprintf "%s: host.* fields change through the API only" (Id.to_string id) :: acc
                    (* The host's typed value: O14 only, from the host's
                       marked client (its rights and edges are there). *)
                    | Some b when not (Hosted.equal b.hosted t.hosted) ->
                        Printf.sprintf "%s: the host's value ([hosted]) changes through the API only (O14)" (Id.to_string id)
                        :: acc
                    | Some b when (not (Handle.equal b.owner t.owner)) && not (Hosted.is_empty b.hosted) ->
                        Printf.sprintf
                          "%s: its owner changes through the API only while it has a host's value (assign resets it)"
                          (Id.to_string id)
                        :: acc
                    (* Nor the two ways their state would go stale, which
                       the API's operations drop it on (22he4gt9): a change
                       of owner, and an exit from done. *)
                    | Some b when (not (Handle.equal b.owner t.owner)) && not (Task.String_map.is_empty (Task.Host.only b.fields)) ->
                        Printf.sprintf "%s: its owner changes through the API only while it has host.* fields (assign drops them)"
                          (Id.to_string id)
                        :: acc
                    | Some b
                      when Task.Host.has_export_state b.fields
                           && State.eff before.state id = Eff.Done
                           && State.eff snap.state id <> Eff.Done ->
                        Printf.sprintf
                          "%s: done with its work exported (host.export): taken back to work through the API only (reopen drops the export)"
                          (Id.to_string id)
                        :: acc
                    | Some _ -> acc
                    (* Nor a subtask that would escape its parent's review:
                       created by a push, it has no reviewers (a7fbb3f9). *)
                    | None
                      when match Option.bind t.parent (State.find snap.state) with
                           | Some parent -> not (Handle.Set.is_empty parent.reviewers)
                           | None -> false ->
                        Printf.sprintf "%s: a subtask of a task with reviewers is created through the API only (it takes them)"
                          (Id.to_string id)
                        :: acc
                    | None when not (Task.String_map.is_empty (Task.Host.only t.fields)) ->
                        Printf.sprintf "%s: a task created by a push has no host.* fields" (Id.to_string id) :: acc
                    | None when not (Hosted.is_empty t.hosted) ->
                        Printf.sprintf "%s: a task created by a push has no host's value ([hosted])" (Id.to_string id) :: acc
                    | None when not (Handle.Set.is_empty t.reviewers && t.verdicts = [] && t.round = 0) ->
                        Printf.sprintf "%s: a task created by a push has no reviewers, verdicts or round" (Id.to_string id)
                        :: acc
                    | None -> acc)
                  (State.tasks snap.state) []
        in
        (* No more than a write may hold (hyvyfy85), checked against what
           changes: the tasks the push changes (their changed fields), the
           artifacts it adds or modifies. What was there before still loads. *)
        let size_changes (snap : snapshot) =
          let tasks =
            Id.Map.fold
              (fun id (t : Task.t) acc ->
                let b = Option.bind before (fun (b : snapshot) -> State.find b.state id) in
                List.map (fun m -> Printf.sprintf "%s: %s" (Id.to_string id) m) (Sizes.task_changes sizes ~before:b t) @ acc)
              (State.tasks snap.state) []
          in
          let artifacts =
            let changed =
              if is_zero_oid old_ then
                List.filter_map
                  (fun (e : Git.entry) -> match Layout.classify e.path with Artifact _ -> Some (e.path, e.oid) | _ -> None)
                  (Git.ls_tree git new_)
              else
                List.filter_map
                  (fun (d : Git.diff_entry) ->
                    match (Layout.classify d.path, d.change) with
                    | Artifact _, (Added | Modified) -> Some (d.path, d.new_oid)
                    | _ -> None)
                  (Git.diff_tree git old_ new_)
            in
            List.filter_map
              (fun ((path, _), content) ->
                match Sizes.artifact sizes content with Error m -> Some (Printf.sprintf "%s: %s" path m) | Ok () -> None)
              (List.combine changed (Git.cat_blobs git (List.map snd changed)))
          in
          tasks @ artifacts
        in
        (* Artifacts as the API takes them (ydc9why4): a path the push adds
           or changes follows the strict rule, beside no file or directory
           of its name; and nothing it adds or changes but plain files (no
           symlink, no gitlink). What was there before still loads and
           does not block a push (a whole-store check is the validator's,
           xqx4jqjp). *)
        let artifact_errors () =
          let before = Hashtbl.create 64 in
          if not (is_zero_oid old_) then List.iter (fun e -> Hashtbl.replace before e ()) (Git.entries_all git old_);
          let modes =
            List.filter_map
              (fun ((mode, kind, path) as e) ->
                if Hashtbl.mem before e || (kind = "blob" && (mode = "100644" || mode = "100755")) then None
                else Some (Printf.sprintf "%s: a %s (mode %s): the store holds plain files only" path kind mode))
              (Git.entries_all git new_)
          in
          let changed =
            if is_zero_oid old_ then
              List.filter_map (fun (e : Git.entry) -> match Layout.classify e.path with Artifact (t, p) -> Some (t, p, e.path) | _ -> None) (Git.ls_tree git new_)
            else
              List.filter_map
                (fun (d : Git.diff_entry) ->
                  match (Layout.classify d.path, d.change) with Artifact (t, p), (Added | Modified) -> Some (t, p, d.path) | _ -> None)
                (Git.diff_tree git old_ new_)
          in
          let paths =
            List.filter_map
              (fun (_, p, full) -> match Artifact_path.Fresh.of_string p with Ok _ -> None | Error e -> Some (Printf.sprintf "%s: %s" full e))
              changed
          in
          let clashes =
            List.filter_map
              (fun (target, p, full) ->
                let dir = Layout.artifacts_dir target in
                let others =
                  List.map (fun (e : Git.entry) -> String.sub e.path (String.length dir + 1) (String.length e.path - String.length dir - 1)) (Git.ls_tree ~dir git new_)
                in
                if List.exists (fun q -> String.starts_with ~prefix:(q ^ "/") p || String.starts_with ~prefix:(p ^ "/") q) others then
                  Some (full ^ ": a file and a directory of one name cannot both be")
                else None)
              changed
          in
          (* The limit in force before the push (a push may not change it,
             below): a target the push adds an artifact to may not end up
             past it. *)
          let limit =
            match project_before with Some p -> Project_file.max_artifacts p | None -> Project_file.default_max_artifacts
          in
          let added_to =
            let added =
              if is_zero_oid old_ then List.map (fun (_, _, full) -> full) changed
              else List.filter_map (fun (d : Git.diff_entry) -> if d.change = Added then Some d.path else None) (Git.diff_tree git old_ new_)
            in
            List.sort_uniq compare
              (List.filter_map (fun (target, _, full) -> if List.mem full added then Some (Layout.artifacts_dir target) else None) changed)
          in
          let counts =
            List.filter_map
              (fun dir ->
                let n = List.length (Git.ls_tree ~dir git new_) in
                if n > limit then Some (Printf.sprintf "%s: %d artifacts, past the project's limit of %d (max_artifacts)" dir n limit) else None)
              added_to
          in
          modes @ paths @ clashes @ counts
        in
        (* The artifact limit changes through the API only (project admins):
           the hook does not know who pushes (§8.4). *)
        let limit_changed (snap : snapshot) =
          let was = Option.bind project_before (fun (p : Project_file.t) -> p.max_artifacts) in
          if was <> snap.project.max_artifacts then [ Layout.project_file ^ ": max_artifacts changes through the API only" ] else []
        in
        (* The host's trailer is the server's to write (O14): the timeline
           skips its revisions, so a pushed commit carrying it would hide
           itself from every task's history. *)
        let server_trailers () =
          List.filter_map
            (fun ((c : Git.oid), ops) ->
              if List.mem "host" ops then
                Some (Printf.sprintf "%s: \"Coalesce-Op: host\" is the server's to write (an agent host's own writes)" (c :> string))
              else None)
            (Git.op_trailers git ~from:(if is_zero_oid old_ then None else Some old_) ~to_:new_)
        in
        match load_snapshot git new_ with
        | Error e -> [ e ]
        | Ok snap ->
            rewritten snap
            @ server_trailers ()
            @ review_changes snap
            @ size_changes snap
            @ artifact_errors ()
            @ limit_changed snap
            @ List.map (fun (path, msg) -> Printf.sprintf "%s: %s" path msg) (snap.parse_errors @ entry_errors ())
            @ List.map
                (fun v ->
                  Format.asprintf "%s %s: %a" (Validate.invariant v) (Validate.code v) Validate.pp_violation v)
                (refused_violations snap.refused @ reported_violations snap.parse_errors snap.refused snap.state))
    updates

(* ---------- Stores ---------- *)

type revision = {
  commit : Git.oid;
  actor : Handle.t option;
  op : string option;
  events : Event.t list;
  paths : string list;
}

(* A message's operation, from its Coalesce-Op trailer. *)
let op_of_message m =
  List.find_map
    (fun l -> if String.starts_with ~prefix:"Coalesce-Op: " l then Some (String.sub l 13 (String.length l - 13)) else None)
    (String.split_on_char '\n' m)

(** What the store needs to know of principals, from the server (it knows
    none itself): given at construction. *)
type principals = {
  sponsor : Handle.t -> Handle.t option;  (** an agent's sponsor, for the events that notify sponsors (SPEC §6.2) *)
  answerers : Handle.t -> Handle.Set.t;  (** whom an agent's questions go to by default (SPEC §5.1) *)
  can_answer : Handle.t -> bool;  (** may a question wait on them (members and admins, §1.3) *)
}

(* For tests and read-only tools: no sponsors, anyone may answer. *)
let anyone = { sponsor = (fun _ -> None); answerers = (fun _ -> Handle.Set.empty); can_answer = (fun _ -> true) }

type t = {
  git : Git.t;
  branch : string;
  mutex : Eio.Mutex.t;
  rs : Random.State.t;
  mutable snap : snapshot;
  principals : principals;
  sizes : Sizes.t;  (** what one write may hold, the server's (vebfwbj9) *)
  mutable carried : revision list;
      (** revisions pulled by a write that then failed: returned by the next
          write or sync, so that their events are not lost (84jyqfmf §3.4) *)
}

exception Invalid_store of string

let ref_ t = Git.branch_ref t.branch
let snapshot t = t.snap
let git t = t.git

let now () = Timestamp.of_unix_seconds (Unix.time ())

let open_ ~sizes ~principals git ~branch =
  match Git.rev_parse git (Git.branch_ref branch) with
  | None -> raise (Invalid_store (Printf.sprintf "branch %s does not exist" branch))
  | Some head -> (
      match load_snapshot git head with
      | Ok snap ->
          (* Opened: the entries the store cannot read, said (xqx4jqjp). *)
          let snap = rechecked { snap with parse_errors = snap.parse_errors @ entry_errors git head } in
          { git; branch; mutex = Eio.Mutex.create (); rs = Random.State.make_self_init (); snap; principals; sizes; carried = [] }
      | Error e -> raise (Invalid_store e))

(** Create a bare repository holding an empty project. With [hook_exe],
    install the pre-receive hook running that coalesce executable. *)
let init ?hook_exe ~sizes ~principals mgr ~git_dir ~branch (project : Project_file.t) ~actor =
  let git = Git.init_bare mgr ~git_dir ~branch in
  Option.iter (fun exe -> install_hook ~sizes git ~exe ~branch) hook_exe;
  let date = Timestamp.to_string (now ()) in
  let tree = Git.write_tree git ~base:None [ (Layout.project_file, Some (Project_file.print project)) ] in
  let commit =
    Git.commit_tree git ~tree ~parent:None
      ~author:{ name = Handle.to_string actor; email = author_email actor; date }
      ~committer:{ committer with date }
      ~message:
        (Printf.sprintf "init: %s\n\nCoalesce-Op: init\nCoalesce-Actor: %s\n" project.id
           (Handle.to_string actor))
  in
  (match Git.update_ref git ~ref_:(Git.branch_ref branch) ~old:None ~new_:commit with
  | Ok () -> ()
  | Error `Conflict -> raise (Invalid_store "branch already exists"));
  open_ ~sizes ~principals git ~branch

(* ---------- Events ---------- *)

(** Events of one revision; notification ids are [<commit>-<index>].
    [paths] are the files the commit changed (added, modified or deleted). *)
let events_of_step t ~actor before after added =
  Event.diff ~sponsor:t.principals.sponsor
    ~entries:(List.map (fun { target; entry } -> (target, entry)) added)
    ~actor before.state after.state
  @ List.concat_map (fun { target; entry } -> Event.of_entry ~sponsor:t.principals.sponsor after.state target entry) added

let actor_of_commit git commit =
  Result.to_option (Handle.of_string (Git.author_name git commit))

(** Bring the in-memory snapshot up to the branch head, returning the events
    of every commit on the way (first-parent order). *)
let sync_unlocked t =
  match Git.rev_parse t.git (ref_ t) with
  | None -> raise (Invalid_store "branch disappeared")
  | Some head when head = t.snap.commit -> ()
  | Some head ->
      let commits = Git.rev_list t.git ~from:(Some t.snap.commit) ~to_:head in
      (* Each revision queued as the snapshot passes it ([carried]): an
         exception half-way loses none (84jyqfmf §3.4). *)
      List.iter
        (fun commit ->
          let before = t.snap in
          let after, added, paths = advance t.git before commit in
          let actor = actor_of_commit t.git commit in
          let rev = { commit; actor; op = None; events = events_of_step t ~actor before after added; paths } in
          t.snap <- after;
          t.carried <- t.carried @ [ rev ])
        commits;
      (* A non-fast-forward move (should not happen: pushes must fast-forward)
         leaves rev-list empty: reload from scratch. *)
      if t.snap.commit <> head then begin
        match load_snapshot t.git head with
        | Ok s -> t.snap <- s
        | Error e -> raise (Invalid_store e)
      end

(* Pulled revisions are queued at once ([carried]) and handed out only by
   a call that succeeds: an error, or an exception, leaves them for the next
   write or sync (84jyqfmf §3.4). *)
let pull_unlocked t = sync_unlocked t

let take_pulled t =
  let l = t.carried in
  t.carried <- [];
  l

let sync t =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      pull_unlocked t;
      take_pulled t)

(** Events of the revisions after [from] up to the current head, recomputed
    from git (used to catch up after a restart, §9.3). *)
let events_since t ~from =
  match load_snapshot t.git from with
  | Error e -> raise (Invalid_store e)
  | Ok start ->
      let commits = Git.rev_list t.git ~from:(Some from) ~to_:t.snap.commit in
      let _, revs =
        List.fold_left
          (fun (snap, acc) commit ->
            let after, added, paths = advance t.git snap commit in
            let actor = actor_of_commit t.git commit in
            (after, { commit; actor; op = None; events = events_of_step t ~actor snap after added; paths } :: acc))
          (start, []) commits
      in
      List.rev revs

(* ---------- Writes ---------- *)

type error =
  | Op_error of Op.error
  | Read_only of string list  (** the store has problems (§8.4) *)
  | Precondition_failed of { task : Id.t; expected : string; actual : string option }
      (** etag mismatch (§8.3) *)
  | Bad_request of string
  | Question_open of Handle.t  (** a question by this principal is open on the task (§5.1) *)
  | Path_conflict of string  (** an artifact where a directory of its name is, or the reverse *)
  | Too_many_artifacts of int  (** a new artifact past the project's limit (this many) *)
  | Host_question of Handle.t
      (** its agent host's open question, which this agent's own write
          would replace or close (§5.1) *)
  | Holds_tasks of Handle.t * Id.t list  (** leaving the project with open tasks, and no one named to take them *)
  | Not_a_person of string  (** a person's operation (named), asked by an agent *)
  | Busy  (** lost the compare-and-swap race too many times *)

let pp_error ppf = function
  | Op_error e -> Op.pp_error ppf e
  | Read_only ps ->
      Format.fprintf ppf "the store is read-only until fixed: %s" (String.concat "; " ps)
  | Precondition_failed { task; _ } -> Format.fprintf ppf "%a was modified concurrently" Id.pp task
  | Bad_request msg -> Format.pp_print_string ppf msg
  | Not_a_person op -> Format.fprintf ppf "%s is a person's, never an agent's" op
  | Holds_tasks (h, ids) ->
      Format.fprintf ppf "%a owns open tasks (%s): name who takes them" Handle.pp h
        (String.concat ", " (List.map Id.to_string ids))
  | Question_open by ->
      Format.fprintf ppf "a question by %a is open on this task: reply in it, or wait until it is closed" Handle.pp by
  | Path_conflict m -> Format.pp_print_string ppf m
  | Too_many_artifacts n ->
      Format.fprintf ppf "this already has %d artifacts, the project's limit (max_artifacts): remove one first" n
  | Host_question h ->
      Format.fprintf ppf
        "the open question on this task is %a's agent host's: only the host replaces or closes it, or those it asks answer it"
        Handle.pp h
  | Busy -> Format.pp_print_string ppf "too many concurrent updates; retry"

let max_attempts = 5

(* Number of lost compare-and-swap races, for tests and monitoring. *)
let retry_count = ref 0
let retries () = !retry_count

(* Commit [changes] on top of the current snapshot, retrying [prepare] on a
   lost race. [prepare] computes, from a fresh snapshot, the file changes,
   the new state and the commit message, or an error. *)
let write t ~actor ~prepare =
  Eio.Mutex.use_rw ~protect:true t.mutex @@ fun () ->
  let rec attempt n =
    pull_unlocked t;
    if n > max_attempts then Error Busy
    else
      let snap = t.snap in
      match problems snap with
      | _ :: _ as ps -> Error (Read_only ps)
      | [] -> (
          match prepare snap with
          | Error e -> Error e
          | Ok None -> Ok (take_pulled t, None)
          | Ok (Some (changes, state, added, message)) -> (
              let date = Timestamp.to_string (now ()) in
              let tree = Git.write_tree t.git ~base:(Some snap.commit) changes in
              let commit =
                Git.commit_tree t.git ~tree ~parent:(Some snap.commit)
                  ~author:{ name = Handle.to_string actor; email = author_email actor; date }
                  ~committer:{ committer with date } ~message
              in
              match Git.update_ref t.git ~ref_:(ref_ t) ~old:(Some snap.commit) ~new_:commit with
              | Error `Conflict ->
                  retry_count := !retry_count + 1;
                  attempt (n + 1)
              | Ok () ->
                  (* Etags of rewritten task files: of their tasks, as
                     written (no git process). *)
                  let etags =
                    List.fold_left
                      (fun etags (path, content) ->
                        match (Layout.classify path, content) with
                        | Task_file id, Some c ->
                            Id.Map.add id
                              (match State.find state id with Some x -> task_etag x | None -> Digest.to_hex (Digest.string c))
                              etags
                        | Task_file id, None -> Id.Map.remove id etags
                        | _ -> etags)
                      snap.etags changes
                  in
                  (* The operation was validated against all invariants, and
                     the store had no problems before it. *)
                  let problems = if state == snap.state then snap.problems else lazy [] in
                  (* A rewritten coalesce.toml (set_project). *)
                  let project =
                    List.fold_left
                      (fun p (path, content) ->
                        match (Layout.classify path, content) with
                        | Project_file, Some c -> ( match Project_file.parse c with Ok p' -> p' | Error _ -> p)
                        | _ -> p)
                      snap.project changes
                  in
                  let after = { snap with commit; state; etags; problems; project } in
                  t.snap <- after;
                  let rev =
                    {
                      commit;
                      actor = Some actor;
                      op = op_of_message message;
                      events = events_of_step t ~actor:(Some actor) snap after added;
                      paths = List.map fst changes;
                    }
                  in
                  Ok (take_pulled t, Some rev)))
  in
  attempt 0

let trailers ~op ~actor =
  Printf.sprintf "Coalesce-Op: %s\nCoalesce-Actor: %s\n" op (Handle.to_string actor)

let message ~summary ?body ~op ~actor () =
  let body = match body with None | Some "" -> "" | Some b -> b ^ "\n\n" in
  Printf.sprintf "%s\n\n%s%s" summary body (trailers ~op ~actor)

let op_body = function
  | Op.Complete { reason = Some r; _ } | Reopen { reason = r; _ } | Cancel { reason = r; _ } | Give_up { reason = r; _ } -> Some r
  | _ -> None

(* All files of a task directory (entries and artifacts included). *)
let task_files t (snap : snapshot) id =
  List.map (fun (e : Git.entry) -> e.path) (Git.ls_tree ~dir:(Layout.task_dir id) t.git snap.commit)

(** Apply a task operation (SPEC §4). [if_match] is an etag check on the
    operation's subject (§8.3). Returns the revisions produced: those pulled
    from the branch first, then the operation's own (absent for a no-op). *)
(* Who answers for an author (an agent): as set by the server, or its
   sponsor. *)
let answerers_of t = t.principals.answerers

(** Apply [op]; with [say], a message by the actor on its task in the same
    revision (a verdict's, SPEC §3.2: one operation, one revision, 84jyqfmf
    §3.3), with the effect a message has on the task's open question. *)
let apply t ~(ctx : Op.ctx) ?if_match ?say op =
  (* The message, built once and checked as a posted entry is. *)
  let said_entry =
    Option.map
      (fun say ->
        match Entry.make ~author:ctx.actor ~at:ctx.now ~kind:Entry.Message say with
        | Ok e when Result.is_error (Sizes.body t.sizes e.body) -> Error (Result.get_error (Sizes.body t.sizes e.body))
        | r -> r)
      say
  in
  let prepare (snap : snapshot) =
    let subject = Op.subject op in
    (* A request's If-Match is any string: compared, never used as an oid. *)
    let etag = Id.Map.find_opt subject snap.etags in
    match if_match with
    | Some expected when Some expected <> etag ->
        Error (Precondition_failed { task = subject; expected; actual = etag })
    | _ when (match said_entry with Some (Error _) -> true | _ -> false) ->
        Error
          (Bad_request
             (match said_entry with
             | Some (Error e) -> "the verdict's message is not a valid entry: " ^ e
             | _ -> "the verdict's message is not a valid entry"))
    | _ -> (
        match Op.apply ctx snap.state op with
        | Error e -> Error (Op_error e)
        | Ok (_, change) when Op.is_noop change -> Ok None
        | Ok (state, change) -> (
        (* What changes must fit (hyvyfy85): checked against what was. And
           the operation's reason, which a reopen keeps in its commit only:
           at the body's bound, as SPEC's sizes say, so that the timeline
           shows every reason given whole (ba0yx3ht). *)
        let reason_too_long =
          match op_body op with
          | Some r when String.length r > Sizes.get t.sizes Body ->
              [ Printf.sprintf "the reason: longer than %s" (Sizes.kib (Sizes.get t.sizes Body)) ]
          | _ -> []
        in
        match
          reason_too_long
          @ List.concat_map
            (fun id -> Sizes.task_changes t.sizes ~before:(State.find snap.state id) (State.get state id))
            (Id.Set.elements change.upserted)
        with
        | _ :: _ as too_large -> Error (Bad_request (String.concat "; " too_large))
        | [] ->
            let writes =
              List.map
                (fun id -> (Layout.task_file id, Some (Task_file.print (State.get state id))))
                (Id.Set.elements change.upserted)
            in
            let deletes =
              List.concat_map
                (fun id -> List.map (fun p -> (p, None)) (task_files t snap id))
                (Id.Set.elements change.deleted)
            in
            let title =
              match State.find state subject with
              | Some task -> task.title
              | None -> (State.get snap.state subject).title
            in
            (* Read with git log, in a terminal: the title escaped. *)
            let summary = Printf.sprintf "%s: %s %s" (Op.name op) (Id.to_string subject) (Shown.to_string (Shown.inline title)) in
            let said, state, writes =
              match said_entry with
              | Some (Ok entry) when State.mem state subject ->
                  let target = Entry.Task subject in
                  let key, path = fresh_key t.git t.rs snap target entry in
                  let task = State.get state subject in
                  let closed = Eff.is_terminal (State.eff state subject) in
                  let state, writes =
                    match Question.waiting_after ~answerers:(answerers_of t) ~key ~closed task entry with
                    | Ok w when not (Task.equal_waiting w task.waiting) ->
                        let task = { task with waiting = w } in
                        ( State.add state task,
                          List.filter (fun (p, _) -> p <> Layout.task_file subject) writes
                          @ [ (Layout.task_file subject, Some (Task_file.print task)) ] )
                    | _ -> (state, writes)
                  in
                  ([ { target; entry } ], state, (path, Some (Entry_file.print entry)) :: writes)
              | _ -> ([], state, writes)
            in
            Ok
              (Some
                 ( writes @ deletes,
                   state,
                   said,
                   message ~summary ?body:(op_body op) ~op:(Op.name op) ~actor:ctx.actor () ))))
  in
  write t ~actor:ctx.actor ~prepare

let target_exists snap = function
  | Entry.Project -> true
  | Entry.Task id -> State.mem snap.state id

let target_name = function Entry.Project -> "project" | Entry.Task id -> Id.to_string id

(** Append an entry to a task's or the project's log (SPEC §5.1). *)
(* [author]'s write takes [before], an open question its agent host asked
   (an entry marked via_host), to [after]: another question, or none. *)
let replaces_host_question t (snap : snapshot) id ~author (before : Task.waiting option) (after : Task.waiting option) =
  match before with
  | Some w when Handle.equal author w.by && not (Option.fold ~none:false ~some:(fun (a : Task.waiting) -> Entry.Key.equal a.entry w.entry) after) -> (
      match Git.show t.git snap.commit (Layout.entries_dir (Entry.Task id) ^ "/" ^ Entry.Key.filename w.entry) with
      | Some src -> ( match Entry_file.parse src with Ok e -> e.via_host | Error _ -> false)
      | None -> false)
  | _ -> false

type posted = { key : Entry.Key.t; asks : Handle.Set.t option }

let post ?(choices = []) ?(resolves = false) ?(via_host = false) t ~actor ~now target kind body =
  (* The key chosen by the attempt that commits (each attempt chooses), and
     whom the question it opens asks. *)
  let chosen = ref None and asks = ref None in
  let prepare snap =
    if not (target_exists snap target) then Error (Bad_request (target_name target ^ ": no such task"))
    else
      (* Checked by Entry.make: normalized, non-empty, valid UTF-8 (served
         inside the task's timeline: 84jyqfmf §3.2), choices well-formed. *)
      match Entry.make ~author:actor ~at:now ~kind ~choices ~resolves ~via_host body with
      | Error e -> Error (Bad_request e)
      (* The server's bound (vebfwbj9); Entry.make keeps only a ceiling. *)
      | Ok entry when Result.is_error (Sizes.body t.sizes entry.body) -> Error (Bad_request (Result.get_error (Sizes.body t.sizes entry.body)))
      | Ok entry ->
      (* Its file, and so its key in the log, chosen first: a question it
         opens is known by it. *)
      let key, path = fresh_key t.git t.rs snap target entry in
      chosen := Some key;
      asks := None;
      (* Questions and answers change the task's waiting state (§5.1), in
         the same commit as the entry. *)
      let task_change =
        match target with
        | Entry.Project when kind = Entry.Question -> Error (Bad_request "questions are posted on tasks")
        | Entry.Project when resolves -> Error (Bad_request "questions are posted on tasks")
        | Entry.Project -> Ok None
        | Entry.Task id -> (
            let task = State.get snap.state id in
            let closed = Eff.is_terminal (State.eff snap.state id) in
            match Question.waiting_after ~answerers:(answerers_of t) ~key ~closed task entry with
            | Error (`Bad e) -> Error (Bad_request e)
            | Error (`Question_open by) -> Error (Question_open by)
            (* A question waits only on principals who can answer it:
               not viewers, nor handles that are no principal at all. *)
            | Ok (Some w) when kind = Entry.Question && not (Handle.Set.for_all t.principals.can_answer w.on) ->
                let cannot = List.filter (fun h -> not (t.principals.can_answer h)) (Handle.Set.elements w.on) in
                Error
                  (Bad_request
                     (Printf.sprintf "%s cannot answer a question here (not a member of the project): ask a member"
                        (String.concat ", " (List.map Handle.to_string cannot))))
            | Ok w when Task.equal_waiting w task.waiting -> Ok None
            (* The host's question (§5.1, ymjr1x7s): its asker's own
               (unmarked) write may not replace or close it. Answering it is
               for those it asks; the host's own writes are marked. *)
            | Ok waiting when (not via_host) && replaces_host_question t snap id ~author:actor task.waiting waiting ->
                Error (Host_question actor)
            | Ok waiting ->
                (match waiting with Some w when Entry.Key.equal w.entry key -> asks := Some w.on | _ -> ());
                Ok (Some { task with waiting }))
      in
      match task_change with
      | Error e -> Error e
      | Ok task_change ->
          let summary = Printf.sprintf "post: %s %s" (target_name target) (Entry.kind_to_string kind) in
          let changes, state =
            match task_change with
            | None -> ([], snap.state)
            | Some task -> ([ (Layout.task_file task.id, Some (Task_file.print task)) ], State.add snap.state task)
          in
          Ok
            (Some
               ( (path, Some (Entry_file.print entry)) :: changes,
                 state,
                 [ { target; entry } ],
                 message ~summary ~op:"post" ~actor () ))
  in
  (* A post always adds its entry (never a no-op), so a key was chosen. *)
  Result.map (fun r -> (r, { key = Option.get !chosen; asks = !asks })) (write t ~actor ~prepare)

(** [h] leaves the project, or may no longer work on it (SPEC §1.3: removed,
    made a viewer, disabled), in one commit by [ctx.actor]:
    - its open tasks go to [reassign_to]; without it, refused
      ([Holds_tasks]) when it has any;
    - it is no longer a watcher, nor a reviewer (tasks in review settle);
    - questions waiting only on it turn back to their asker; others stop
      waiting on it.
    Each task changed gets a note saying what changed and why. *)
let leave t ~(ctx : Op.ctx) ?reassign_to ?(keep_tasks = false) h =
  let prepare (snap : snapshot) =
    match Op.leave ctx snap.state ?reassign_to ~keep_tasks h with
    | Error (`Holds_tasks ids) -> Error (Holds_tasks (h, ids))
    | Error (`Invalid vs) -> Error (Bad_request (Format.asprintf "%a" (Format.pp_print_list Validate.pp_violation) vs))
    | Ok (state, changed) ->
        let hs = Handle.to_string h in
        (* The project's reviewers too, in the same revision (84jyqfmf §3.3). *)
        let project_write =
          if List.exists (Handle.equal h) snap.project.reviewers then
            [
              ( Layout.project_file,
                Some
                  (Project_file.print
                     { snap.project with reviewers = List.filter (fun x -> not (Handle.equal x h)) snap.project.reviewers }) );
            ]
          else []
        in
        if changed = [] && project_write = [] then Ok None
        else
              let notes =
                List.map
                  (fun ((x : Task.t), said) ->
                    let target = Entry.Task x.id in
                    let entry =
                      Entry.stored ~author:ctx.actor ~at:ctx.now ~kind:Entry.Note ~choices:[] ~resolves:false
                        (Printf.sprintf "**%s left the project** (or may no longer work on it): %s." hs (String.concat "; " said))
                    in
                    ((snd (fresh_key t.git t.rs snap target entry), Some (Entry_file.print entry)), { target; entry }))
                  changed
              in
              let writes = List.map (fun ((x : Task.t), _) -> (Layout.task_file x.id, Some (Task_file.print x))) changed in
              Ok
                (Some
                   ( writes @ List.map fst notes @ project_write,
                     state,
                     List.map snd notes,
                     message ~summary:(Printf.sprintf "leave: %s" hs) ~op:"leave" ~actor:ctx.actor () ))
  in
  write t ~actor:ctx.actor ~prepare

(* C1's wipe (80f2dfbq, 7b1b): every task's typed value emptied, in one
   commit with a note on the project naming them. *)
let wipe_hosted t ~(ctx : Op.ctx) =
  let prepare (snap : snapshot) =
    match Op.wipe_hosted ctx snap.state with
    | Error `Not_a_person -> Error (Not_a_person "the typed values' wipe")
    | Error (`Invalid vs) -> Error (Bad_request (Format.asprintf "%a" (Format.pp_print_list Validate.pp_violation) vs))
    | Ok (_, []) -> Ok None
    | Ok (state, changed) ->
        let n = List.length changed in
        let ids = String.concat ", " (List.map (fun (x : Task.t) -> Id.to_string x.id) changed) in
        (* The people's decisions it keeps (Hosted.wiped), named. *)
        let given_up =
          Id.Map.fold
            (fun id (x : Task.t) acc -> match x.hosted.work with Refused { refusal = Given_up _; _ } -> Id.to_string id :: acc | _ -> acc)
            (State.tasks state) []
          |> List.rev
        in
        let entry =
          Entry.stored ~author:ctx.actor ~at:ctx.now ~kind:Entry.Note ~choices:[] ~resolves:false
            (Printf.sprintf
               "**The agent hosts' typed values wiped** (C1, for a switch after going back): %d task%s, %s. Every one is \
                compared again from its sandbox and the forge at the hosts' next pass.%s"
               n (if n = 1 then "" else "s") ids
               (if given_up = [] then ""
                else Printf.sprintf " Kept, a person's decision: the give-up of %s (lift it to have it tried again)." (String.concat ", " given_up)))
        in
        let note = (snd (fresh_key t.git t.rs snap Entry.Project entry), Some (Entry_file.print entry)) in
        let writes = List.map (fun (x : Task.t) -> (Layout.task_file x.id, Some (Task_file.print x))) changed in
        Ok
          (Some
             ( writes @ [ note ],
               state,
               [ { target = Entry.Project; entry } ],
               message ~summary:(Printf.sprintf "wipe_hosted: %d task%s" n (if n = 1 then "" else "s")) ~op:"wipe_hosted" ~actor:ctx.actor () ))
  in
  write t ~actor:ctx.actor ~prepare

(* An artifact written or (with [None]) removed (SPEC §5.2): a written one's
   path is Fresh (the strict rule), a removed one's what is stored. *)
let artifact_exists t (snap : snapshot) target path =
  let dir = Layout.artifacts_dir target in
  List.exists (fun (e : Git.entry) -> e.path = dir ^ "/" ^ path) (Git.ls_tree ~dir t.git snap.commit)

let write_artifact ?(kind = Op.Human) t ~actor target path content =
  let prepare snap =
    if not (target_exists snap target) then Error (Bad_request (target_name target ^ ": no such task"))
    else
      match target with
      | Entry.Task id when not (Op.may_change_as kind actor snap.state id) && (content = None || artifact_exists t snap target path) ->
          (* An agent's, on a task outside the subtrees it owns
             (qcx8sb59): replacing or removing one is an edit, refused;
             adding a new one is as posting, allowed (a visit's
             transcript, on the task it reviewed). On the project, all
             allowed, as posting to it is. *)
          Error (Op_error (Op.Not_yours { task = id; op = (if content = None then "remove an artifact of" else "replace an artifact of") }))
      | _ ->
      let dir = Layout.artifacts_dir target in
      let full = dir ^ "/" ^ path in
      let existing =
        List.map (fun (e : Git.entry) -> String.sub e.path (String.length dir + 1) (String.length e.path - String.length dir - 1)) (Git.ls_tree ~dir t.git snap.commit)
      in
      let exists = List.mem path existing in
      (* A file and a directory of one name cannot both be (ydc9why4). *)
      let clash =
        List.find_opt (fun q -> String.starts_with ~prefix:(q ^ "/") path || String.starts_with ~prefix:(path ^ "/") q) existing
      in
      match (content, clash) with
      | None, _ when not exists -> Error (Bad_request ("no such artifact " ^ path))
      | Some _, Some q -> Error (Path_conflict (Printf.sprintf "%s: %s is there already, a file and a directory of one name cannot both be" path q))
      (* At most max_artifacts a task (or the project), ydc9why4: a new one
         past it refused; existing ones still replaced and removed. *)
      | Some _, None when (not exists) && List.length existing >= Project_file.max_artifacts snap.project ->
          Error (Too_many_artifacts (Project_file.max_artifacts snap.project))
      (* At most 10 MiB (hyvyfy85). *)
      | Some c, _ when Result.is_error (Sizes.artifact t.sizes c) -> Error (Bad_request (Result.get_error (Sizes.artifact t.sizes c)))
      | _ ->
          let op = if content = None then "artifact_rm" else "artifact_put" in
          let summary = Printf.sprintf "%s: %s %s" op (target_name target) (Shown.to_string (Shown.inline path)) in
          Ok (Some ([ (full, content) ], snap.state, [], message ~summary ~op ~actor ()))
  in
  write t ~actor ~prepare

let put_artifact ?kind t ~actor target (p : Artifact_path.Fresh.t) content = write_artifact ?kind t ~actor target (Artifact_path.Fresh.to_string p) (Some content)
let remove_artifact ?kind t ~actor target (p : Artifact_path.t) = write_artifact ?kind t ~actor target (Artifact_path.to_string p) None

(** Edit the project's own settings (coalesce.toml: its name, its
    repository). [f] gets the current ones; returning them unchanged is a
    no-op. *)
let set_project t ~actor f =
  let prepare snap =
    match f snap.project with
    | Error e -> Error (Bad_request e)
    | Ok p when p = snap.project -> Ok None
    | Ok p ->
        let summary = Printf.sprintf "project_edit: %s" p.Project_file.id in
        Ok
          (Some
             ( [ (Layout.project_file, Some (Project_file.print p)) ],
               snap.state,
               [],
               message ~summary ~op:"project_edit" ~actor () ))
  in
  write t ~actor ~prepare

(* ---------- Reads ---------- *)

let entries t target =
  let snap = t.snap in
  let files = Git.ls_tree ~dir:(Layout.entries_dir target) t.git snap.commit in
  let files = List.sort (fun (a : Git.entry) b -> compare a.path b.path) files in
  List.combine files (Git.cat_blobs t.git (List.map (fun (e : Git.entry) -> e.oid) files))
  |> List.filter_map (fun ((f : Git.entry), content) ->
         match (Entry.Key.of_filename (Filename.basename f.path), Entry_file.parse content) with
         | Some key, Ok entry -> Some { Entry.key; entry }
         | _ -> None)
  |> List.stable_sort (fun (a : Entry.logged) (b : Entry.logged) -> Timestamp.compare a.entry.at b.entry.at)

let artifacts t target =
  let dir = Layout.artifacts_dir target in
  Git.ls_tree ~dir t.git t.snap.commit
  |> List.filter_map (fun (e : Git.entry) ->
         Result.to_option (Artifact_path.stored (String.sub e.path (String.length dir + 1) (String.length e.path - String.length dir - 1))))

let artifacts_sized t target =
  let dir = Layout.artifacts_dir target in
  Git.ls_tree_sized ~dir t.git t.snap.commit
  |> List.filter_map (fun ((e : Git.entry), n) ->
         Option.map
           (fun p -> (p, n))
           (Result.to_option
              (Artifact_path.stored (String.sub e.path (String.length dir + 1) (String.length e.path - String.length dir - 1)))))

let artifact t target (p : Artifact_path.t) = Git.show t.git t.snap.commit (Layout.artifacts_dir target ^ "/" ^ Artifact_path.to_string p)

(** Commits that touched a task's file, newest first (SPEC §5.1 timeline). *)
let task_history t id = Git.log_path t.git t.snap.commit (Layout.task_file id)

(* A revision's reason (ba0yx3ht): for the operations that take one
   ([op_body]), its commit's body as [message] wrote it, "reason, blank
   line, trailers": the store's two trailer lines taken off by position
   from the end (never by what a line looks like: a reason may end with
   a paragraph of trailer-like lines), then the surrounding whitespace.
   Cut at the server's bound for a body, marked: a pushed commit can carry
   the trailer and any body. *)
let reasoned_ops = [ "complete"; "reopen"; "cancel"; "give_up" ]

let revision_reason t (l : Git.log_entry) =
  match l.op with
  | Some op when List.mem op reasoned_ops ->
      let lines = String.split_on_char '\n' l.body in
      let rec drop_empty = function "" :: rest -> drop_empty rest | ls -> ls in
      let rev = drop_empty (List.rev lines) in
      let rev =
        match rev with
        | actor :: op_line :: rest when String.starts_with ~prefix:"Coalesce-Actor: " actor && String.starts_with ~prefix:"Coalesce-Op: " op_line -> rest
        | ls -> ls
      in
      let reason = String.trim (String.concat "\n" (List.rev rev)) in
      let max = Sizes.get t.sizes Body in
      if reason = "" then None
      else if String.length reason <= max then Some reason
      else
        (* Cut on a character's start, not inside one. *)
        let rec start i = if i > 0 && Char.code reason.[i] land 0xC0 = 0x80 then start (i - 1) else i in
        Some (String.sub reason 0 (start max) ^ "\n\n[… cut: over " ^ Sizes.kib max ^ "]")
  | _ -> None
