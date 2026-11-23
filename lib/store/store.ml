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
  etags : Git.oid Id.Map.t;  (** blob of each task.md (SPEC §8.3) *)
  parse_errors : (string * string) list;  (** path, message *)
  problems : string list Lazy.t;
      (** Every problem that makes the store invalid: unparseable files and
          invariant violations. A store with problems is read-only (§8.4).
          Lazy: a snapshot produced by a validated operation is known valid. *)
}

let problems snap = Lazy.force snap.problems

let check_problems parse_errors state =
  lazy
    (List.map (fun (path, msg) -> Printf.sprintf "%s: %s" path msg) parse_errors
    @ List.map (Format.asprintf "%a" Validate.pp_violation) (Validate.violations state))

let rechecked snap = { snap with problems = check_problems snap.parse_errors snap.state }

let parse_task path id content =
  match Task_file.parse ~id content with
  | Ok t -> Ok t
  | Error e -> Error (path, e)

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
  let project = ref None and tasks = ref [] and etags = ref Id.Map.empty and errors = ref [] in
  List.iter2
    (fun ((e : Git.entry), kind) content ->
      match kind with
      | `Project -> (
          match Project_file.parse content with
          | Ok p -> project := Some p
          | Error msg -> errors := (e.path, msg) :: !errors)
      | `Task id -> (
          etags := Id.Map.add id e.oid !etags;
          match parse_task e.path id content with
          | Ok t -> tasks := t :: !tasks
          | Error err -> errors := err :: !errors))
    wanted contents;
  match !project with
  | None -> Error (Printf.sprintf "%s: missing or invalid %s" commit Layout.project_file)
  | Some project ->
      let state = State.of_tasks !tasks and parse_errors = List.rev !errors in
      Ok
        {
          commit;
          project;
          state;
          etags = !etags;
          parse_errors;
          problems = check_problems parse_errors state;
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
        let snap = { snap with parse_errors = without_error d.path snap.parse_errors } in
        match (Layout.classify d.path, d.change) with
        | Task_file id, Deleted ->
            ({ snap with state = State.remove snap.state id; etags = Id.Map.remove id snap.etags }, added)
        | Task_file id, _ -> (
            let etags = Id.Map.add id d.new_oid snap.etags in
            match parse_task d.path id (Hashtbl.find contents d.new_oid) with
            | Ok t -> ({ snap with state = State.add snap.state t; etags }, added)
            | Error err ->
                ( {
                    snap with
                    state = State.remove snap.state id;
                    etags;
                    parse_errors = snap.parse_errors @ [ err ];
                  },
                  added ))
        | Project_file, Deleted ->
            ({ snap with parse_errors = snap.parse_errors @ [ (d.path, "deleted") ] }, added)
        | Project_file, _ -> (
            match Project_file.parse (Hashtbl.find contents d.new_oid) with
            | Ok project -> ({ snap with project }, added)
            | Error msg -> ({ snap with parse_errors = snap.parse_errors @ [ (d.path, msg) ] }, added))
        | Entry (target, _), Added -> (
            match Entry_file.parse (Hashtbl.find contents d.new_oid) with
            | Ok entry -> (snap, { target; entry } :: added)
            | Error msg -> ({ snap with parse_errors = snap.parse_errors @ [ (d.path, msg) ] }, added))
        | _ -> (snap, added))
      ({ snap with commit }, [])
      diff
  in
  (rechecked snap, List.rev added, paths)

(* ---------- Pushes (SPEC §8.4) ---------- *)

(* The pre-receive hook only hands the ref updates over to
   [coalesce admin pre-receive], which calls [check_push]. *)
let hook_script ~exe ~branch =
  Printf.sprintf
    "#!/bin/sh\n\
     # Installed by coalesce (SPEC 8.4): rejects pushes that would break the\n\
     # store's invariants. Generated: rewritten whenever the server opens this store.\n\
     exec %s admin pre-receive --branch %s\n"
    (Filename.quote exe) (Filename.quote branch)

(** Install (or update) the pre-receive hook of a bare repository, running
    the coalesce executable [exe]. Also sets [core.hooksPath] in the
    repository's own configuration, so that a [core.hooksPath] in the
    configuration of the user running git cannot disable the hook. *)
let install_hook (git : Git.t) ~exe ~branch =
  let exe = if Filename.is_relative exe then Filename.concat (Sys.getcwd ()) exe else exe in
  let hooks = Filename.concat git.git_dir "hooks" in
  (try Unix.mkdir hooks 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let path = Filename.concat hooks "pre-receive" in
  let content = hook_script ~exe ~branch in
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

let is_zero_oid s = s <> "" && String.for_all (( = ) '0') s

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
let check_push git ~branch updates =
  let branch_ref = Git.branch_ref branch in
  List.concat_map
    (fun (old_, new_, ref_name) ->
      if ref_name <> branch_ref then
        [ Printf.sprintf "%s: only %s can be pushed to this repository" ref_name branch_ref ]
      else if is_zero_oid new_ then [ Printf.sprintf "%s: the store branch cannot be deleted" ref_name ]
      else if (not (is_zero_oid old_)) && not (Git.is_ancestor git ~ancestor:old_ new_) then
        [ Printf.sprintf "%s: not a fast-forward of %s; merge or rebase, then push again" ref_name old_ ]
      else
        (* As the server will take it (84jyqfmf §1.8): the whole snapshot,
           and the entries the push adds, parsed as [advance] parses them
           (a first push: all of them). *)
        let entry_errors () =
          let entries =
            if is_zero_oid old_ then
              List.filter_map
                (fun (e : Git.entry) -> match Layout.classify e.path with Entry _ -> Some (e.path, e.oid) | _ -> None)
                (Git.ls_tree git new_)
            else
              List.filter_map
                (fun (d : Git.diff_entry) ->
                  match (Layout.classify d.path, d.change) with Entry _, Added -> Some (d.path, d.new_oid) | _ -> None)
                (Git.diff_tree git old_ new_)
          in
          List.filter_map
            (fun ((path, _), content) ->
              match Entry_file.parse content with
              | Ok e when not (Text.is_valid_utf8 e.Entry.body && List.for_all Text.is_valid_utf8 e.choices) ->
                  Some (path, "not valid UTF-8")
              | Ok _ -> None
              | Error msg -> Some (path, msg))
            (List.combine entries (Git.cat_blobs git (List.map snd entries)))
        in
        (* Entries are append-only (SPEC §7): a push adds entry files, and
           never modifies or deletes one, except with its task (a task
           deleted by the push goes with its entries). *)
        let rewritten (snap : snapshot) =
          if is_zero_oid old_ then []
          else
            List.filter_map
              (fun (d : Git.diff_entry) ->
                match (Layout.classify d.path, d.change) with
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
          if is_zero_oid old_ then []
          else
            match load_snapshot git old_ with
            | Error _ -> []
            | Ok before ->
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
                      when b.status <> t.status
                           (* Before or after: a push changing the owner to a
                              reviewer would otherwise leave none. *)
                           && not
                                (Handle.Set.is_empty (Task.effective_reviewers b)
                                && Handle.Set.is_empty (Task.effective_reviewers t))
                           && (t.status = In_review || b.status = In_review || t.status = Done) ->
                        Printf.sprintf "%s: a task with reviewers is submitted, withdrawn and completed through the API only"
                          (Id.to_string id)
                        :: acc
                    (* The host's state (the host. fields): the owner's host writes it,
                       through the API only (84jyqfmf §3.1). *)
                    | Some b when not (Task.String_map.equal String.equal (Task.Host.only b.fields) (Task.Host.only t.fields)) ->
                        Printf.sprintf "%s: host.* fields change through the API only" (Id.to_string id) :: acc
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
                    | None when not (Handle.Set.is_empty t.reviewers && t.verdicts = [] && t.round = 0) ->
                        Printf.sprintf "%s: a task created by a push has no reviewers, verdicts or round" (Id.to_string id)
                        :: acc
                    | None -> acc)
                  (State.tasks snap.state) []
        in
        match load_snapshot git new_ with
        | Error e -> [ e ]
        | Ok snap ->
            rewritten snap
            @ review_changes snap
            @ List.map (fun (path, msg) -> Printf.sprintf "%s: %s" path msg) (snap.parse_errors @ entry_errors ())
            @ List.map
                (fun v ->
                  Format.asprintf "%s %s: %a" (Validate.invariant v) (Validate.code v) Validate.pp_violation v)
                (Validate.violations snap.state))
    updates

(* ---------- Stores ---------- *)

type revision = { commit : Git.oid; actor : Handle.t option; events : Event.t list; paths : string list }

type t = {
  git : Git.t;
  branch : string;
  mutex : Eio.Mutex.t;
  rs : Random.State.t;
  mutable snap : snapshot;
  mutable sponsor : Handle.t -> Handle.t option;  (** see [set_sponsor] *)
  mutable answerers : (Handle.t -> Handle.Set.t) option;  (** see [set_answerers] *)
  mutable carried : revision list;
      (** revisions pulled by a write that then failed: returned by the next
          write or sync, so that their events are not lost (84jyqfmf §3.4) *)
  mutable can_answer : Handle.t -> bool;  (** see [set_can_answer] *)
}

exception Invalid_store of string

let ref_ t = Git.branch_ref t.branch
let snapshot t = t.snap
let git t = t.git

let now () =
  let tm = Unix.gmtime (Unix.time ()) in
  Timestamp.make ~year:(tm.tm_year + 1900) ~month:(tm.tm_mon + 1) ~day:tm.tm_mday ~hour:tm.tm_hour
    ~minute:tm.tm_min ~second:(min tm.tm_sec 59)
  |> Result.get_ok

let open_ git ~branch =
  match Git.rev_parse git (Git.branch_ref branch) with
  | None -> raise (Invalid_store (Printf.sprintf "branch %s does not exist" branch))
  | Some head -> (
      match load_snapshot git head with
      | Ok snap ->
          { git; branch; mutex = Eio.Mutex.create (); rs = Random.State.make_self_init (); snap; sponsor = (fun _ -> None); answerers = None; carried = []; can_answer = (fun _ -> true) }
      | Error e -> raise (Invalid_store e))

(** Create a bare repository holding an empty project. With [hook_exe],
    install the pre-receive hook running that coalesce executable. *)
let init ?hook_exe mgr ~git_dir ~branch (project : Project_file.t) ~actor =
  let git = Git.init_bare mgr ~git_dir ~branch in
  Option.iter (fun exe -> install_hook git ~exe ~branch) hook_exe;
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
  open_ git ~branch

(* ---------- Events ---------- *)

(** Events of one revision; notification ids are [<commit>-<index>].
    [paths] are the files the commit changed (added, modified or deleted). *)
(** Who sponsors an agent, for the events that notify sponsors (SPEC §6.2).
    The store knows no principals: the server sets this when it opens a
    store. Default: nobody. *)
let set_sponsor t f = t.sponsor <- f

(** Whom an agent's questions go to by default (SPEC §5.1): its sponsor,
    or others when its sponsor cannot answer. Default: the sponsor. *)
let set_answerers t f = t.answerers <- Some f

(** Who may answer a question (SPEC §1.3, §5.1): the project's members and
    admins; a question asked of anyone else is refused. Set by the server,
    like [set_sponsor]. Default: everyone. *)
let set_can_answer t f = t.can_answer <- f

let events_of_step t ~actor before after added =
  Event.diff ~sponsor:t.sponsor
    ~entries:(List.map (fun { target; entry } -> (target, entry)) added)
    ~actor before.state after.state
  @ List.concat_map (fun { target; entry } -> Event.of_entry ~sponsor:t.sponsor after.state target entry) added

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
          let rev = { commit; actor; events = events_of_step t ~actor before after added; paths } in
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
            (after, { commit; actor; events = events_of_step t ~actor snap after added; paths } :: acc))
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
  | Holds_tasks of Handle.t * Id.t list  (** leaving the project with open tasks, and no one named to take them *)
  | Busy  (** lost the compare-and-swap race too many times *)

let pp_error ppf = function
  | Op_error e -> Op.pp_error ppf e
  | Read_only ps ->
      Format.fprintf ppf "the store is read-only until fixed: %s" (String.concat "; " ps)
  | Precondition_failed { task; _ } -> Format.fprintf ppf "%a was modified concurrently" Id.pp task
  | Bad_request msg -> Format.pp_print_string ppf msg
  | Holds_tasks (h, ids) ->
      Format.fprintf ppf "%a owns open tasks (%s): name who takes them" Handle.pp h
        (String.concat ", " (List.map Id.to_string ids))
  | Question_open by ->
      Format.fprintf ppf "a question by %a is open on this task: reply in it, or wait until it is closed" Handle.pp by
  | Busy -> Format.pp_print_string ppf "too many concurrent updates; retry"

let max_attempts = 5

(* Number of lost compare-and-swap races, for tests and monitoring. *)
let retries = ref 0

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
                  retries := !retries + 1;
                  attempt (n + 1)
              | Ok () ->
                  (* Etags of rewritten task files. *)
                  let etags =
                    List.fold_left
                      (fun etags (path, content) ->
                        match (Layout.classify path, content) with
                        | Task_file id, Some c -> Id.Map.add id (Git.hash_object t.git c) etags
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
  | Op.Complete { reason = Some r; _ } | Reopen { reason = r; _ } | Cancel { reason = r; _ } -> Some r
  | _ -> None

(* All files of a task directory (entries and artifacts included). *)
let task_files t (snap : snapshot) id =
  List.map (fun (e : Git.entry) -> e.path) (Git.ls_tree ~dir:(Layout.task_dir id) t.git snap.commit)

(** Apply a task operation (SPEC §4). [if_match] is an etag check on the
    operation's subject (§8.3). Returns the revisions produced: those pulled
    from the branch first, then the operation's own (absent for a no-op). *)
(** Apply [op]; with [say], a message by the actor on its task in the same
    revision (a verdict's, SPEC §3.2: one operation, one revision, 84jyqfmf
    §3.3), with the effect a message has on the task's open question. *)
let apply t ~(ctx : Op.ctx) ?if_match ?say op =
  let prepare (snap : snapshot) =
    let subject = Op.subject op in
    let etag = Id.Map.find_opt subject snap.etags in
    match if_match with
    | Some expected when Some expected <> etag ->
        Error (Precondition_failed { task = subject; expected; actual = etag })
    (* The message, checked as a posted entry is (84jyqfmf §3.2). *)
    | _ when (match say with Some b -> not (Text.is_valid_utf8 b) | None -> false) ->
        Error (Bad_request "the entry is not valid UTF-8")
    | _ -> (
        match Op.apply ctx snap.state op with
        | Error e -> Error (Op_error e)
        | Ok (_, change) when Op.is_noop change -> Ok None
        | Ok (state, change) ->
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
            let summary = Printf.sprintf "%s: %s %s" (Op.name op) (Id.to_string subject) title in
            let said, state, writes =
              match say with
              | Some body when State.mem state subject ->
                  let entry =
                    { Entry.author = ctx.actor; at = ctx.now; kind = Entry.Message; body = Text.normalize_body body; choices = []; resolves = false }
                  in
                  let target = Entry.Task subject in
                  let dir = Layout.entries_dir target in
                  let existing = List.map (fun (e : Git.entry) -> Filename.basename e.path) (Git.ls_tree ~dir t.git snap.commit) in
                  let path = dir ^ "/" ^ Entry_file.filename ~existing entry t.rs in
                  let task = State.get state subject in
                  let closed = Eff.is_terminal (State.eff state subject) in
                  let state, writes =
                    match Question.waiting_after ~sponsor:t.sponsor ?answerers:t.answerers ~closed task entry with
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
                   message ~summary ?body:(op_body op) ~op:(Op.name op) ~actor:ctx.actor () )))
  in
  write t ~actor:ctx.actor ~prepare

let target_exists snap = function
  | Entry.Project -> true
  | Entry.Task id -> State.mem snap.state id

let target_name = function Entry.Project -> "project" | Entry.Task id -> Id.to_string id

(** Append an entry to a task's or the project's log (SPEC §5.1). *)
let post ?(choices = []) ?(resolves = false) t ~actor ~now target kind body =
  let body = Text.normalize_body body in
  let prepare snap =
    if not (target_exists snap target) then Error (Bad_request (target_name target ^ ": no such task"))
    else if body = "" then Error (Bad_request "empty entry")
    (* Served inside the task's timeline: one invalid entry would make the
       whole answer unparsable for a strict client (84jyqfmf §3.2). *)
    else if not (Text.is_valid_utf8 body && List.for_all Text.is_valid_utf8 choices) then
      Error (Bad_request "the entry is not valid UTF-8")
    else if Result.is_error (Entry.check_choices kind choices) then
      Error (Bad_request (Result.get_error (Entry.check_choices kind choices)))
    else
      let entry = { Entry.author = actor; at = now; kind; body; choices; resolves } in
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
            match Question.waiting_after ~sponsor:t.sponsor ?answerers:t.answerers ~closed task entry with
            | Error (`Bad e) -> Error (Bad_request e)
            | Error (`Question_open by) -> Error (Question_open by)
            (* A question waits only on principals who can answer it:
               not viewers, nor handles that are no principal at all. *)
            | Ok (Some w) when kind = Entry.Question && not (Handle.Set.for_all t.can_answer w.on) ->
                let cannot = List.filter (fun h -> not (t.can_answer h)) (Handle.Set.elements w.on) in
                Error
                  (Bad_request
                     (Printf.sprintf "%s cannot answer a question here (not a member of the project): ask a member"
                        (String.concat ", " (List.map Handle.to_string cannot))))
            | Ok w when Task.equal_waiting w task.waiting -> Ok None
            | Ok waiting -> Ok (Some { task with waiting }))
      in
      match task_change with
      | Error e -> Error e
      | Ok task_change ->
          let dir = Layout.entries_dir target in
          let existing =
            List.map (fun (e : Git.entry) -> Filename.basename e.path) (Git.ls_tree ~dir t.git snap.commit)
          in
          let path = dir ^ "/" ^ Entry_file.filename ~existing entry t.rs in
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
  write t ~actor ~prepare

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
    let st = snap.state in
    let open_owned =
      List.filter_map
        (fun (x : Task.t) ->
          if Handle.equal x.owner h && not (Eff.is_terminal (State.eff st x.id)) then Some x.id else None)
        (List.map snd (Id.Map.bindings (State.tasks st)))
    in
    match (open_owned, reassign_to) with
    | _ :: _, None when not keep_tasks -> Error (Holds_tasks (h, open_owned))
    | _ ->
        let hs = Handle.to_string h in
        let changed =
          List.filter_map
            (fun (x : Task.t) ->
              let said = ref [] in
              let say s = said := s :: !said in
              let x' = x in
              let x' =
                match reassign_to with
                | None when keep_tasks && List.exists (Id.equal x.id) open_owned ->
                    (* Disabled before anyone was named (SPEC §1.3): it
                       stays its own, said so. *)
                    say "its owner can no longer work on it: assign it to someone";
                    x'
                | Some k when List.exists (Id.equal x.id) open_owned ->
                    say (Printf.sprintf "it is now %s's" (Handle.to_string k));
                    let x'' = Op.change_owner ctx x' k in
                    if x''.status <> x'.status then say ("the task is now " ^ Task.status_to_string x''.status);
                    x''
                | _ -> x'
              in
              let x' =
                if Handle.Set.mem h x'.watchers then (
                  say "no longer a watcher";
                  { x' with watchers = Handle.Set.remove h x'.watchers })
                else x'
              in
              let x' =
                if Handle.Set.mem h x'.reviewers then (
                  say "no longer a reviewer";
                  let x'' = Op.review_settled ctx { x' with reviewers = Handle.Set.remove h x'.reviewers } in
                  if x''.status <> x'.status then
                    say ("the task is now " ^ Task.status_to_string x''.status);
                  x'')
                else x'
              in
              let x' =
                match x'.waiting with
                | Some w when Handle.Set.mem h w.on ->
                    let on = Handle.Set.remove h w.on in
                    if Handle.Set.is_empty on then (
                      say (Printf.sprintf "the question waiting on it is %s's again: ask someone else, or close it" (Handle.to_string w.by));
                      { x' with waiting = Some { w with turn = Task.By } })
                    else (
                      say "the question no longer waits on it";
                      { x' with waiting = Some { w with on } })
                | _ -> x'
              in
              if Task.equal x x' && !said = [] then None else Some (x', List.rev !said))
            (List.map snd (Id.Map.bindings (State.tasks st)))
        in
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
          let state = List.fold_left (fun st (x, _) -> State.add st x) st changed in
          match Validate.check state with
          | _ :: _ as vs, _ ->
              Error (Bad_request (Format.asprintf "%a" (Format.pp_print_list Validate.pp_violation) vs))
          | [], _ ->
              let notes =
                List.map
                  (fun ((x : Task.t), said) ->
                    let target = Entry.Task x.id in
                    let entry =
                      {
                        Entry.author = ctx.actor;
                        at = ctx.now;
                        kind = Entry.Note;
                        body = Printf.sprintf "**%s left the project** (or may no longer work on it): %s." hs (String.concat "; " said);
                        choices = [];
                        resolves = false;
                      }
                    in
                    let dir = Layout.entries_dir target in
                    let existing = List.map (fun (e : Git.entry) -> Filename.basename e.path) (Git.ls_tree ~dir t.git snap.commit) in
                    ((dir ^ "/" ^ Entry_file.filename ~existing entry t.rs, Some (Entry_file.print entry)), { target; entry }))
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

(** Create, replace or (with [None]) remove an artifact (SPEC §5.2). *)
let put_artifact t ~actor target path content =
  let prepare snap =
    if not (target_exists snap target) then Error (Bad_request (target_name target ^ ": no such task"))
    else if not (Layout.valid_artifact_path path) then Error (Bad_request ("invalid artifact path " ^ path))
    else
      let full = Layout.artifacts_dir target ^ "/" ^ path in
      let exists = Git.show t.git snap.commit full <> None in
      match content with
      | None when not exists -> Error (Bad_request ("no such artifact " ^ path))
      | _ ->
          let op = if content = None then "artifact_rm" else "artifact_put" in
          let summary = Printf.sprintf "%s: %s %s" op (target_name target) path in
          Ok (Some ([ (full, content) ], snap.state, [], message ~summary ~op ~actor ()))
  in
  write t ~actor ~prepare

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
  |> List.filter_map (fun (_, content) -> Result.to_option (Entry_file.parse content))
  |> List.stable_sort (fun (a : Entry.t) b -> Timestamp.compare a.at b.at)

let artifacts t target =
  let dir = Layout.artifacts_dir target in
  Git.ls_tree ~dir t.git t.snap.commit
  |> List.map (fun (e : Git.entry) -> String.sub e.path (String.length dir + 1) (String.length e.path - String.length dir - 1))

let artifact t target path =
  if not (Layout.valid_artifact_path path) then None
  else Git.show t.git t.snap.commit (Layout.artifacts_dir target ^ "/" ^ path)

(** Commits that touched a task's file, newest first (SPEC §5.1 timeline). *)
let task_history t id = Git.log_path t.git t.snap.commit (Layout.task_file id)
