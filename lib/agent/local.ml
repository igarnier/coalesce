(* The local agent (SPEC §10.4, without sandboxes): one process serving
   every session, each in a worktree of the code repository on branch
   coalesce/<task>; once a task is done, what its agent left is committed
   there and linked from the task. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type ctx = {
  client : C.t;
  poster : C.As_host.t;  (** the host's own entry writes, marked as its (SPEC §5.1) *)
  project : string;
  me : Handle.t;
  repo : string option;  (** the code repository, if any *)
  worktrees : string;
  git : string list -> (string, string) result;
  log : string -> unit;
}

let errors ctx what = function Ok x -> Some x | Error e -> ctx.log (Format.asprintf "%s: %a" what C.pp_error e); None
let worktree ctx task = Filename.concat ctx.worktrees (Id.to_string task)
let branch task = (Code.Task_branch.of_task task :> string)

(* The sweep's memory (vaz0thbc), in memory, a run's: a lock per task,
   the tasks found settled (by their etag: a change to the task looks
   again), and the failures said; and why a task's path was last refused
   to its session, as said on the task (b7vre2z2). *)
type sweep = {
  locks : (Id.t, Eio.Mutex.t) Hashtbl.t;
  settled : (Id.t, string) Hashtbl.t;
  failed : (Id.t, unit) Hashtbl.t;
  refused : (Id.t, string) Hashtbl.t;
}

let sweep_state () = { locks = Hashtbl.create 8; settled = Hashtbl.create 8; failed = Hashtbl.create 8; refused = Hashtbl.create 8 }

let exclusive sw task f =
  let m =
    match Hashtbl.find_opt sw.locks task with
    | Some m -> m
    | None ->
        let m = Eio.Mutex.create () in
        Hashtbl.replace sw.locks task m;
        m
  in
  Eio.Mutex.use_ro m f

(* Quoted as an indented code block: no fence its text could close. *)
let indented e = String.concat "\n" (List.map (fun l -> "    " ^ l) (String.split_on_char '\n' e))

(* Why something failed, as a note says it: git's error, quoted. *)
let git_said e = "Git said:\n\n" ^ indented (Log_text.bounded ~max:1000 (String.trim e))

(* What is checked out at a task's path. *)
type checked_out = Its_branch | Detached | Another of string

(* What is at [task]'s path [dir], looked at before it is used (b7vre2z2):
   a worktree of the repository, with what it has checked out, or why it
   is not one. At its top: in a plain directory inside the repository, git
   works on the checkout around it, a person's. *)
let look ctx repo task dir =
  let ( let* ) = Result.bind in
  let git at args what = Result.map_error (fun e -> what ^ " " ^ git_said e) (ctx.git ("-C" :: at :: args)) in
  let common = [ "rev-parse"; "--path-format=absolute"; "--git-common-dir" ] in
  let* ours = git repo common (Printf.sprintf "The repository %s cannot be read." repo) in
  let* its = git dir common "It is not a git worktree." in
  let* top = git dir [ "rev-parse"; "--is-inside-work-tree"; "--show-prefix" ] "It is not a git worktree." in
  if String.trim its <> String.trim ours then Error (Printf.sprintf "It belongs to another repository, not to %s." repo)
  else if String.trim top <> "true" then Error (Printf.sprintf "It is a plain directory inside the repository %s, not a worktree of its own." repo)
  else
    (* symbolic-ref, not rev-parse: it names a branch with no commit yet, as
       in a new repository. Status 1, with -q: no branch, detached. *)
    match ctx.git [ "-C"; dir; "symbolic-ref"; "-q"; "HEAD" ] with
    | Ok h when String.trim h = "refs/heads/" ^ branch task -> Ok Its_branch
    | Ok h ->
        let h = String.trim h in
        Ok (Another (Option.value (Stringext.chop_prefix h ~prefix:"refs/heads/") ~default:h))
    | Error e when Code.ended e = Exited 1 -> Ok Detached
    | Error e -> Error ("What it has checked out cannot be read. " ^ git_said e)

let on_another task dir h =
  Printf.sprintf "It is on another branch:\n\n%s\n\nIf it is this task's worktree, switch it back:\n\n%s" (indented h)
    (indented (Printf.sprintf "git -C %s switch %s" (Filename.quote dir) (branch task)))

(* A path refused to the task's session, said on the task: once for each
   reason, until one is accepted. Remembered before the post (the inbox and
   the retry loop can both get here), and forgotten if it fails: with no
   session, the note is the only sign of it on the board. *)
let say_refused ctx sw task dir why =
  if Hashtbl.find_opt sw.refused task <> Some why then begin
    Hashtbl.replace sw.refused task why;
    ctx.log (Printf.sprintf "%s: no working directory: %s: %s" (Id.to_string task) dir (Log_text.shown ~max:1000 why));
    let note =
      Printf.sprintf
        "**Not started:** this task's session works in %s, a worktree of the repository on branch %s, and that path cannot be used. %s\n\nThe host changes nothing there. It tries again, and starts the session once the path is right, or free for it to make the worktree."
        dir (branch task) why
    in
    match errors ctx "note" (C.As_host.post ctx.poster ctx.project (Entry.Task task) Note note) with
    | Some _ -> ()
    | None -> if Hashtbl.find_opt sw.refused task = Some why then Hashtbl.remove sw.refused task
  end

(* The session's working directory: a worktree of the code repository on
   branch coalesce/<task>, made, or reused if the path holds that. Detached
   too: a rebase its agent was in when the host stopped leaves it so, and
   is the agent's to end; the integration refuses it. Under the task's
   lock: the inbox and the retry loop can both ask, and a worktree being
   made would be refused half-way. *)
let workdir ctx sw task =
  match ctx.repo with
  | None -> Ok (Sys.getcwd ())
  | Some repo -> (
      let dir = worktree ctx task in
      let found =
        exclusive sw task @@ fun () ->
        if Sys.file_exists dir then
          match look ctx repo task dir with
          | Ok (Its_branch | Detached) -> Ok dir
          | Ok (Another h) -> Error (on_another task dir h)
          | Error why -> Error why
        else
          match ctx.git [ "-C"; repo; "worktree"; "add"; "-b"; branch task; dir ] with
          | Ok _ -> Ok dir
          | Error _ -> (
              match ctx.git [ "-C"; repo; "worktree"; "add"; dir; branch task ] with
              | Ok _ -> Ok dir
              | Error e -> Error ("The worktree could not be made. " ^ git_said e))
      in
      match found with
      | Ok _ ->
          Hashtbl.remove sw.refused task;
          found
      | Error why ->
          say_refused ctx sw task dir why;
          found)

(* Commits on the task's branch that none of the repository's other local
   branches holds: what is left to merge, whatever branch is checked out. *)
let to_merge ctx repo task =
  match ctx.git [ "-C"; repo; "rev-list"; "--count"; branch task; "--not"; "--exclude=coalesce/*"; "--branches" ] with
  | Ok n -> Ok (Option.value (int_of_string_opt (String.trim n)) ~default:0)
  | Error e -> Error e

(** Once the task is done (SPEC §10.4): commit what is left in its worktree
    on its branch, under the agent's name, link the branch's head from the
    task and say how to merge it. Refused, as a failure, on anything but
    that branch checked out in a worktree of the repository (b7vre2z2).
    [by_sweep]: the host's sweep did it, no session open (the commit and the
    note say so: nobody's turn ended there, nobody reviewed it). A failure said on the task once a run
    ([sweep.failed]), cleared by a success. *)
let integrate ctx sw ?(by_sweep = false) task (v : Task_view.t) =
  match ctx.repo with
  | None -> ()
  | Some repo -> (
      let dir = worktree ctx task and me = Handle.to_string ctx.me in
      let p = ctx.project in
      let ( let* ) = Result.bind in
      let swept = "Committed by the coalesce host's sweep (no session open): not at a turn's end, and not reviewed." in
      let git args = Result.map_error git_said (ctx.git args) in
      let result =
        let* () =
          match look ctx repo task dir with
          | Ok Its_branch -> Ok ()
          | Ok Detached -> Error "It is on no branch (a detached HEAD: a rebase or a bisect not ended, or a commit checked out)."
          | Ok (Another h) -> Error (on_another task dir h)
          | Error why -> Error why
        in
        let* _ = git [ "-C"; dir; "add"; "-A" ] in
        let staged = Result.is_error (ctx.git [ "-C"; dir; "diff"; "--cached"; "--quiet" ]) in
        let* _ =
          if staged then
            git
              [
                (* The agent as the author: --author, since GIT_AUTHOR_* in
                   the host's environment (a sandbox's, say) would win over
                   -c user.name. The committer is whoever runs the host. *)
                "-C"; dir; "-c"; "user.name=" ^ me; "-c"; "user.email=" ^ me ^ "@coalesce"; "commit"; "-q";
                "--author=" ^ me ^ " <" ^ me ^ "@coalesce>"; "-m";
                (if by_sweep then Printf.sprintf "%s\n\n%s\n\nCoalesce-Task: %s" v.task.title swept (Id.to_string task)
                 else Printf.sprintf "%s\n\nCoalesce-Task: %s" v.task.title (Id.to_string task));
              ]
          else Ok ""
        in
        (* The head's full name (coalesce-e8 on 04fd0b66): a short one's
           length grows with the repository, so a link written with it
           would stop matching the same commit. *)
        let* sha = git [ "-C"; dir; "rev-parse"; "HEAD" ] in
        let* count = Result.map_error git_said (to_merge ctx repo task) in
        Ok (String.trim sha, count)
      in
      match result with
      | Error why ->
          ctx.log (Printf.sprintf "%s: cannot commit the work: %s" (Id.to_string task) (Log_text.shown ~max:1000 why));
          if not (Hashtbl.mem sw.failed task) then begin
            Hashtbl.replace sw.failed task ();
            ignore
              (errors ctx "note"
                 (C.As_host.post ctx.poster p (Entry.Task task) Note
                    (Printf.sprintf "**Integration failed:** the work in %s could not be committed on %s. %s\n\nThe host tries again; this is said once while it runs."
                       dir (branch task) why)))
          end
      | Ok (_, 0) ->
          Hashtbl.remove sw.failed task;
          ignore
            (errors ctx "note"
               (C.As_host.post ctx.poster p (Entry.Task task) Note
                  (Printf.sprintf "No changes to the code repository: branch %s has nothing to merge (none that your other branches lack)." (branch task))))
      | Ok (sha, n) ->
          Hashtbl.remove sw.failed task;
          let link = { Task.rel = Task.Commit; target = branch task ^ "@" ^ sha } in
          let links = List.filter (fun (l : Task.link) -> l.rel <> Task.Commit || not (String.starts_with ~prefix:(branch task ^ "@") l.target)) v.task.links in
          ignore (errors ctx "link the work" (C.edit_task ctx.client p task { Op.empty_patch with links = Some (links @ [ link ]) }));
          ignore
            (errors ctx "note"
               (C.As_host.post ctx.poster p (Entry.Task task) Note
                  (Printf.sprintf
                     "%sThe work is on branch %s (%d commit%s that your other branches lack, head %s), in the worktree %s. To review and merge, in %s:\n\n    git log -p HEAD..%s\n    git merge %s"
                     (if by_sweep then "**" ^ swept ^ "**\n\n" else "")
                     (branch task) n (if n = 1 then "" else "s") (String.sub sha 0 (min 12 (String.length sha))) dir repo (branch task) (branch task)))))

(* Something for the sweep to integrate: a worktree not clean, or commits
   to merge at a head the task does not link. [Error]: git could not tell,
   or the path is not the repository's worktree (integrated, which says the
   failure). *)
let needs_integration ctx repo task (v : Task_view.t) =
  let dir = worktree ctx task in
  let ( let* ) = Result.bind in
  let* checked_out = look ctx repo task dir in
  let* status = ctx.git [ "-C"; dir; "status"; "--porcelain" ] in
  if String.trim status <> "" then Ok true
  else
    (* The branch's head, whatever is checked out: a worktree switched to
       another branch after its integration is settled all the same. *)
    let* sha = ctx.git [ "-C"; repo; "rev-parse"; "--verify"; "refs/heads/" ^ branch task ] in
    let head = String.trim sha and prefix = branch task ^ "@" in
    (* Linked at this head: a link naming it in full, or by a short name
       written before (board data is live: an old link still reads). *)
    let linked (l : Task.link) =
      l.rel = Task.Commit
      && String.starts_with ~prefix l.target
      &&
      let named = String.sub l.target (String.length prefix) (String.length l.target - String.length prefix) in
      Code.commit_name named && String.starts_with ~prefix:named head
    in
    if List.exists linked v.task.links then Ok false
    else if checked_out <> Its_branch then Ok true (* refused by [integrate], and said: its agent may have committed there *)
    else Result.map (fun n -> n > 0) (to_merge ctx repo task)

let sweep ctx sw ~registered =
  match ctx.repo with
  | None -> ()
  | Some repo -> (
      match errors ctx "tasks" (C.tasks ctx.client ctx.project C.no_filter) with
      | None -> ()
      | Some l ->
          let started = Unix.gettimeofday () in
          List.iter
            (fun (v : Task_view.t) ->
              let task = v.task.id in
              if
                Handle.equal v.task.owner ctx.me
                && v.effective_status = Eff.Done
                && Sys.file_exists (worktree ctx task)
                && Hashtbl.find_opt sw.settled task <> Some v.etag
              then
                exclusive sw task @@ fun () ->
                (* Under the task's lock, which a session's registration
                   takes too: none registers while this runs. *)
                if not (registered task) then
                  match needs_integration ctx repo task v with
                  | Ok false -> Hashtbl.replace sw.settled task v.etag
                  | Ok true | Error _ ->
                      ctx.log (Printf.sprintf "%s: done with no session open: integrated by the sweep" (Id.to_string task));
                      integrate ctx sw ~by_sweep:true task v)
            l;
          let took = Unix.gettimeofday () -. started in
          if took > 10. then ctx.log (Printf.sprintf "the integration sweep took %.0f s" took))

let agents ctx sw ~protocol link : Agents.t =
  {
    protocol;
    reviews = false;
    answers = false;
    link_for = (fun _ -> Some link);
    owed_in = (fun _ -> Ok ());
    relink = ignore;
    idle = (fun _ ~prompt:_ ~channel:_ -> `Not_idle);
    workdir = workdir ctx sw;
    after_turn = ignore;
    finished = (fun s v -> exclusive sw s.task (fun () -> integrate ctx sw s.task v));
    exclusive = { run = (fun task f -> exclusive sw task f) };
  }
