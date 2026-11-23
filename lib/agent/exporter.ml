(* The work of the agent host's workstreams out (SPEC §10.4, Code, Pull
   requests): exported from a sandbox, checked and pushed through the
   mirror, then its pull request opened or updated, the round recorded.
   Over an explicit context: no reference back into the host. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type ctx = {
  client : C.t;
  project : string;
  server : string;  (** the coalesce server's URL, for links back to a task *)
  me : Handle.t;
  control : Sandbox.control;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  forge : (url:string -> (Coalesce_forge.Forge.t, string) result) option;
  code : unit -> Code.t option;  (** the project's mirror, if it has code *)
  labels : Id.t -> (string * string) list;  (** a workstream's sandbox's labels *)
  views : unit -> Task_view.t Id.Map.t;
  feedback : Task_view.t -> string -> unit;
      (** for the task's agent, which is resumed with it (a failed push) *)
  log : string -> unit;
}

let errors ctx what = function Ok x -> Some x | Error e -> ctx.log (Format.asprintf "%s: %a" what C.pp_error e); None

let submitted (v : Task_view.t) =
  v.task.status = Task.In_review
  && Task.String_map.find_opt Task.Host.export_round v.task.fields <> Some (string_of_int v.task.round)

(* This round pushed ([open]), or not ([failed]): then the task is
   withdrawn from review, back to its agent, which is told. *)
let set_review ctx (v : Task_view.t) value =
  if submitted v then begin
    (* Withdrawn only if, read again now (before this marks it), its
       round is still not pushed: a stale view must not undo a push
       that happened meanwhile. *)
    (* A failure that can't be checked marks nothing: the round stays
       unpushed, and the loop tries again. *)
    match
      if value <> "failed" then Ok false
      else
        Result.map
          (fun (v' : Task_view.t) -> v'.task.status = Task.In_review && v'.task.round = v.task.round && submitted v')
          (C.task ctx.client ctx.project v.task.id)
    with
    | Error _ -> ()
    | Ok unpushed ->
    ignore
      (errors ctx "export_round field"
         (C.edit_task ctx.client ctx.project v.task.id
            { Op.empty_patch with set_fields = [ (Task.Host.export_round, string_of_int v.task.round) ] }));
    if unpushed then begin
      ignore (errors ctx "withdraw from review" (C.start ctx.client ctx.project v.task.id));
      ctx.feedback v
        "Your submission for review could not be pushed: see the latest note on your task. Fix it (commit, \
         never rewrite what was submitted), then call complete again."
    end
  end

let pull_request ctx (c : Code.t) (v : Task_view.t) ~branch =
  let module F = Coalesce_forge.Forge in
  match ctx.forge with
  | None -> ()
  | Some make -> (
      let id = Id.to_string v.task.id in
      let note body = ignore (errors ctx "note" (C.post ctx.client ctx.project (Entry.Task v.task.id) Note body)) in
      let set_pr (ch : F.change) =
        if Task.String_map.find_opt Task.Host.pr v.task.fields <> Some ch.url then
          ignore
            (errors ctx "pr field"
               (C.edit_task ctx.client ctx.project v.task.id { Op.empty_patch with set_fields = [ (Task.Host.pr, ch.url) ] }))
      in
      let rec retrying n f =
        match f () with
        | Error (F.Rate_limited s) when n > 0 && s <= 120. ->
            ctx.log (Printf.sprintf "%s: pull request: rate limited, waiting %.0f s" id s);
            Eio.Time.sleep ctx.clock s;
            retrying (n - 1) f
        | r -> r
      in
      (* A round's reviewers who review on GitHub (humans with a login:
         agents give their verdicts in coalesce), asked there. *)
      let ask_reviewers (f : F.t) (ch : F.change) =
        if v.task.status = Task.In_review && not (Handle.Set.is_empty v.task.reviewers) then
          match C.principals ctx.client with
          | Error _ -> ()
          | Ok ps ->
              let logins =
                List.filter_map
                  (fun (p : Principal.t) ->
                    if Handle.Set.mem p.handle v.task.reviewers && p.kind = Principal.Human then p.github else None)
                  ps
              in
              match f.request_review ch ~logins with
              | Ok () -> if logins <> [] then ctx.log (Printf.sprintf "%s: review asked of %s on GitHub" id (String.concat ", " logins))
              | Error e -> ctx.log (Printf.sprintf "%s: asking for reviews: %s" id (F.error_to_string e))
      in
      match make ~url:c.url with
      | Error why ->
          ctx.log (Printf.sprintf "%s: no pull request: %s" id why);
          if submitted v then (
            set_review ctx v "failed";
            note (Printf.sprintf "**Not submitted for review:** no pull request can be opened (%s)." why))
      | Ok f -> (
          match retrying 2 (fun () -> f.find_change ~branch) with
          | Ok (Some ch) ->
              set_pr ch;
              set_review ctx v "open";
              ask_reviewers f ch;
              ctx.log (Printf.sprintf "%s: pull request %s updated by the push" id ch.url)
          | Ok None -> (
              let page = Printf.sprintf "%s/#/p/%s/tasks/%s" ctx.server ctx.project id in
              let body =
                Printf.sprintf "%s\n\n---\nCoalesce task [%s](%s), by %s." v.task.description id page
                  (Handle.to_string ctx.me)
              in
              match retrying 2 (fun () -> f.open_change ~branch ~base:c.branch ~title:v.task.title ~body) with
              | Ok ch ->
                  set_pr ch;
                  set_review ctx v "open";
                  ask_reviewers f ch;
                  note (Printf.sprintf "**Pull request** #%d opened on %s: %s" ch.number f.repository ch.url);
                  ctx.log (Printf.sprintf "%s: pull request %s opened" id ch.url)
              | Error e ->
                  set_review ctx v "failed";
                  note (Printf.sprintf "**Pull request failed** for branch %s: %s" branch (F.error_to_string e)))
          | Error e ->
              set_review ctx v "failed";
              note (Printf.sprintf "**Pull request failed** for branch %s: %s" branch (F.error_to_string e))))

let export_task ctx c ~root ~sandbox (v : Task_view.t) =
  let id = Id.to_string v.task.id in
  let ref_ = "coalesce/" ^ id in
  let mark value = ignore (errors ctx "export field" (C.edit_task ctx.client ctx.project v.task.id { Op.empty_patch with set_fields = [ (Task.Host.export, value) ] })) in
  let note body = ignore (errors ctx "note" (C.post ctx.client ctx.project (Entry.Task v.task.id) Note body)) in
  let file = Code.temp c in
  let finally () = try Sys.remove file with Sys_error _ -> () in
  Fun.protect ~finally @@ fun () ->
  let state = match Sandbox.git_status ctx.control sandbox with Ok (Some g) -> Some g | _ -> None in
  let base = Option.bind state (fun (g : Sandbox.git_state) -> List.assoc_opt c.branch g.upstream) in
  let message = Printf.sprintf "%s\n\nCoalesce-Task: %s" v.task.title id in
  let export commit_dirty = Sandbox.export ctx.control ~fs:ctx.fs sandbox ~ref_ ?base ~commit_dirty ~message file in
  (* Only the tracked files' changes are committed for the agent: its
     new files are its to commit, and what it leaves untracked
     (scratch files, outputs nobody ignores) is listed for the
     reviewer instead (2t0tjm76). Nothing is committed when another
     branch is checked out. *)
  let on_ref = ref true in
  let exported =
    match export `Tracked with
    | Error ("not_on_ref", _) ->
        on_ref := false;
        export `No
    | r -> r
  in
  let left_out =
    match state with
    | Some g when !on_ref && g.untracked <> [] ->
        let shown = List.filteri (fun i _ -> i < 20) g.untracked in
        let more = List.length g.untracked - List.length shown in
        Printf.sprintf
          "\n\nLeft out, not committed (files the agent created but did not commit):\n\n%s%s"
          (String.concat "\n" (List.map (fun f -> "- `" ^ f ^ "`") shown))
          (if more > 0 || g.untracked_truncated then "\n- and more" else "")
    | _ -> ""
  in
  match exported with
  | Error ("turn_in_progress", _) -> () (* after the turn running in the workstream *)
  | Error ("nothing_to_export", _) ->
      mark "none";
      set_review ctx v "failed";
      note (Printf.sprintf "No work to push: branch %s has no commits over %s.%s" ref_ c.branch left_out)
  | Error (("not_running" | "unreachable"), e) -> ctx.log (Printf.sprintf "%s: export: %s" id e)
  | Error (_, e) ->
      mark "failed";
      set_review ctx v "failed";
      note (Printf.sprintf "**Export failed** for branch %s: %s" ref_ e)
  | Ok () -> (
      match Code.receive c ~ref_ file with
      | Error e ->
          mark "failed";
          set_review ctx v "failed";
          note (Printf.sprintf "**Push failed** for branch %s: %s" ref_ e)
      | Ok (sha, n) ->
          let short = String.sub sha 0 (min 12 (String.length sha)) in
          let link = { Task.rel = Task.Commit; target = ref_ ^ "@" ^ short } in
          let links =
            List.filter
              (fun (l : Task.link) -> l.rel <> Task.Commit || not (String.starts_with ~prefix:(ref_ ^ "@") l.target))
              v.task.links
          in
          ignore
            (errors ctx "link the work"
               (C.edit_task ctx.client ctx.project v.task.id
                  {
                    Op.empty_patch with
                    links = Some (links @ [ link ]);
                    (* For a task in review, the round now pushed
                       (with or without a pull request). *)
                    set_fields =
                      [ (Task.Host.export, sha) ]
                      @
                      if v.task.status = Task.In_review then [ (Task.Host.export_round, string_of_int v.task.round) ] else [];
                  }));
          note
            (Printf.sprintf
               "The work is pushed: branch %s (%d commit%s over %s, head %s) in %s. To review it:\n\n    git fetch %s %s\n    git log -p %s..FETCH_HEAD%s"
               ref_ n (if n = 1 then "" else "s") c.branch short c.url c.url ref_ c.branch left_out);
          ctx.log (Printf.sprintf "%s: pushed %s (%s) for workstream %s" id ref_ short (Id.to_string root));
          pull_request ctx c v ~branch:ref_)


(* A workstream's work out (SPEC §10.4, Code): after each of its
   turns, and from the loop below for what a turn did not do (the
   host stopped, the sandbox was not running then). *)
(* One export at a time per workstream: after a turn, and from the loop,
   they would otherwise push the same task twice at once (and the
   second's refused pull request withdraw a submission that was in
   fact pushed). Each reads the tasks inside the lock: the second
   finds the work pushed. *)
type t = { ctx : ctx; exporting : (Id.t, Eio.Mutex.t) Hashtbl.t  (** one export at a time per workstream *) }

let create ctx = { ctx; exporting = Hashtbl.create 4 }

let export_root t root =
  let ctx = t.ctx in
  let lock =
    match Hashtbl.find_opt t.exporting root with
    | Some m -> m
    | None ->
        let m = Eio.Mutex.create () in
        Hashtbl.replace t.exporting root m;
        m
  in
  Eio.Mutex.use_ro lock @@ fun () ->
    match ctx.code () with
    | Some c -> (
        match Sandbox.list ctx.control ~labels:(ctx.labels root) with
        | Ok (r :: _) when r.state = "running" ->
            (* The workstream's done tasks not exported yet, and those
               submitted for review (again: each submission pushes
               the fixes): below the root (itself included), the
               principal's. *)
            let vs = ctx.views () in
            let rec under id =
              Id.equal id root
              || match Id.Map.find_opt id vs with Some { task = { parent = Some p; _ }; _ } -> under p | _ -> false
            in
            Id.Map.iter
              (fun id (v : Task_view.t) ->
                if
                  Handle.equal v.task.owner ctx.me
                  && ((v.effective_status = Eff.Done && not (Task.String_map.mem Task.Host.export v.task.fields))
                     || (v.leaf && submitted v))
                  && under id
                then (
                  ignore (Code.fetch c);
                  export_task ctx c ~root ~sandbox:r.id v))
              vs
        | _ -> ())
    | None -> ()

