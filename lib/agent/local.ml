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

(* The session's working directory: a worktree of the code repository on
   branch coalesce/<task>, reused if it exists. *)
let workdir ctx task =
  match ctx.repo with
  | None -> Ok (Sys.getcwd ())
  | Some repo ->
      let dir = worktree ctx task in
      if Sys.file_exists dir then Ok dir
      else
        match ctx.git [ "-C"; repo; "worktree"; "add"; "-b"; branch task; dir ] with
        | Ok _ -> Ok dir
        | Error _ -> Result.map (fun _ -> dir) (ctx.git [ "-C"; repo; "worktree"; "add"; dir; branch task ])

(** Once the session's task is done (SPEC §10.4): commit what the agent left
    in the worktree on its branch, under the agent's name, link the branch's
    head from the task and say how to merge it. *)
let integrate ctx (s : Sessions.session) (v : Task_view.t) =
  match ctx.repo with
  | None -> ()
  | Some repo -> (
      let dir = worktree ctx s.task and me = Handle.to_string ctx.me in
      let p = ctx.project in
      let ( let* ) = Result.bind in
      let result =
        let* _ = ctx.git [ "-C"; dir; "add"; "-A" ] in
        let staged = Result.is_error (ctx.git [ "-C"; dir; "diff"; "--cached"; "--quiet" ]) in
        let* _ =
          if staged then
            ctx.git
              [
                (* The agent as the author: --author, since GIT_AUTHOR_* in
                   the host's environment (a sandbox's, say) would win over
                   -c user.name. The committer is whoever runs the host. *)
                "-C"; dir; "-c"; "user.name=" ^ me; "-c"; "user.email=" ^ me ^ "@coalesce"; "commit"; "-q";
                "--author=" ^ me ^ " <" ^ me ^ "@coalesce>"; "-m";
                Printf.sprintf "%s\n\nCoalesce-Task: %s" v.task.title (Id.to_string s.task);
              ]
          else Ok ""
        in
        let* sha = ctx.git [ "-C"; dir; "rev-parse"; "--short"; "HEAD" ] in
        let* count = ctx.git [ "-C"; repo; "rev-list"; "--count"; "HEAD.." ^ branch s.task ] in
        Ok (String.trim sha, int_of_string_opt (String.trim count) |> Option.value ~default:0)
      in
      match result with
      | Error e -> ctx.log (Printf.sprintf "%s: cannot commit the work: %s" (Id.to_string s.task) (Log_text.shown ~max:1000 e))
      | Ok (_, 0) ->
          ignore
            (errors ctx "note"
               (C.As_host.post ctx.poster p (Entry.Task s.task) Note
                  (Printf.sprintf "No changes to the code repository: branch %s has nothing to merge." (branch s.task))))
      | Ok (sha, n) ->
          let link = { Task.rel = Task.Commit; target = branch s.task ^ "@" ^ sha } in
          let links = List.filter (fun (l : Task.link) -> l.rel <> Task.Commit || not (String.starts_with ~prefix:(branch s.task ^ "@") l.target)) v.task.links in
          ignore (errors ctx "link the work" (C.edit_task ctx.client p s.task { Op.empty_patch with links = Some (links @ [ link ]) }));
          ignore
            (errors ctx "note"
               (C.As_host.post ctx.poster p (Entry.Task s.task) Note
                  (Printf.sprintf
                     "The work is on branch %s (%d commit%s, head %s), in the worktree %s. To review and merge, in %s:\n\n    git log -p HEAD..%s\n    git merge %s"
                     (branch s.task) n (if n = 1 then "" else "s") sha dir repo (branch s.task) (branch s.task)))))


let agents ctx ~protocol link : Agents.t =
  { protocol; reviews = false; answers = false; link_for = (fun _ -> Some link); workdir = workdir ctx; after_turn = ignore; finished = integrate ctx }
