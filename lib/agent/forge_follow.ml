(* Following the pull requests of the agent host's tasks (SPEC §10.4, Pull
   requests): what reviewers say mirrored on the task, once; feedback to
   the agent; an approved one merged at the reviewed head, or back to its
   agent; and an agent reviewer's verdict said on the pull request. Over
   the exporter's context: no reference back into the host. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

let errors (ctx : Workstream.t) what = function
  | Ok x -> Some x
  | Error e ->
      ctx.log (Format.asprintf "%s: %a" what C.pp_error e);
      None

let mirrored = Printf.sprintf "<!-- forge:%s -->"
let contains s sub = Option.is_some (Stringext.find_from s ~pattern:sub)

let quoted = Coalesce_forge.Forge.quoted
let code = Coalesce_forge.Forge.code_span

let render (e : Coalesce_forge.Forge.event) =
  let module F = Coalesce_forge.Forge in
  let lines l =
    String.concat ""
      (List.map
         (fun (c : F.line_comment) ->
           Printf.sprintf "\n- %s, its comment:\n\n%s\n" (code (c.path ^ match c.line with Some n -> ":" ^ string_of_int n | None -> "")) (quoted c.body))
         l)
  in
  match e with
  | Review r ->
      Printf.sprintf "**Review** by %s: %s%s%s" (code r.author) (F.verdict_to_string r.verdict)
        (if r.body = "" then "" else "\n\nIts words:\n\n" ^ quoted r.body)
        (if r.comments = [] then "" else "\n" ^ lines r.comments)
  | Comment c ->
      Printf.sprintf "**Comment** by %s%s:\n\n%s" (code c.author)
        (match c.at with Some l -> " on " ^ code (l.path ^ match l.line with Some n -> ":" ^ string_of_int n | None -> "") | None -> "")
        (quoted c.body)

let actionable (e : Coalesce_forge.Forge.event) =
  match e with Review { verdict = Changes_requested | Commented; _ } | Comment _ -> true | Review _ -> false

(* The host's following: its context, and the forge's own login (the
   bot's: its comments are not feedback), asked once per repository. *)
type t = { ctx : Workstream.t; bots : (string, string option) Hashtbl.t }

let create ctx = { ctx; bots = Hashtbl.create 1 }

let bot t (f : Coalesce_forge.Forge.t) =
  match Hashtbl.find_opt t.bots f.repository with
  | Some l -> l
  | None ->
      let l = match f.whoami () with Ok l -> Some l | Error _ -> None in
      if l <> None then Hashtbl.replace t.bots f.repository l;
      l

let pr_number url =
  match String.rindex_opt url '/' with
  | Some i -> int_of_string_opt (String.sub url (i + 1) (String.length url - i - 1))
  | None -> None

(* What becomes of a pull request (SPEC §10.4, Merging): a task in
   review that every reviewer approved is squash-merged, the head they
   reviewed, then completed; a merge by hand completes it too (once
   approved); a pull request closed without merging gives the task
   back, and its sponsor is asked what to do. Notes said once are
   marked by the told mark [Pr_outcome (head, kind)], at the head this
   host pushed (the follower acts only on a task at the forge), posted
   first, then marked: a stop between says it twice, never not at all
   (80f2dfbq, B4b). [moved] and [conflict] are said once per round pushed
   (Hosted.prune takes them back when a resubmission records another
   round); [merged] and [closed] once per head. *)
let outcome (ctx : Workstream.t) (f : Coalesce_forge.Forge.t) (v : Task_view.t) (ch : Coalesce_forge.Forge.change) =
  let module F = Coalesce_forge.Forge in
  let id = v.task.id and ids = Id.to_string v.task.id in
  let note body = ignore (errors ctx "note" (C.As_host.post ctx.poster ctx.project (Entry.Task id) Note body)) in
  let pushed_head = match v.task.hosted.work with At_forge { head; _ } -> Some head | _ -> None in
  let key o = Option.map (fun h -> Hosted.Told.Pr_outcome (h, o)) pushed_head in
  (* Each outcome said once at its head: not said again while marked. *)
  let said o = match key o with Some k -> Hosted.Told.mem k v.task.hosted.told | None -> true in
  let mark o = Option.iter (fun k -> ignore (errors ctx "pr_outcome mark" (C.As_host.update_hosted ctx.poster ctx.project id [ Hosted.Add_told k ]))) (key o) in
  let finish how =
    match C.complete ctx.client ctx.project id ~force:false () with
    | Ok _ ->
        ignore (f.delete_branch ch.branch);
        note (Printf.sprintf "**Merged** (%s): %s. The task is done." how ch.url);
        ctx.log (Printf.sprintf "%s: merged (%s), done" ids how)
    | Error e -> ctx.log (Format.asprintf "%s: completing after the merge: %a" ids C.pp_error e)
  in
  let approved = (Task.status v.task) = Task.In_review && Task.approved v.task in
  (* Only the task's own pull request (its branch's), at the head this
     host pushed (84jyqfmf §2.1). *)
  let own_branch = ch.branch = (Code.Task_branch.of_task id :> string) in
  (* The head this host pushed for the current round: its typed value at
     the forge for that round (80f2dfbq, B3c; S2). *)
  let reviewed_head =
    match v.task.hosted.work with
    | At_forge { head; round = Some r } when (r :> int) = v.task.round -> ch.head = Hosted.head_to_string head
    | _ -> false
  in
  (* Post, then change the task, then (only once the change is made) the
     feedback and the mark (coalesce-e8's point 2 on cf47207, and on
     81c6d33). The post first: a stop after the change and before the post
     would leave a task out of review, where the follower never comes back,
     and the post lost. The mark last, and only once the task is where the
     change puts it (ours, or a concurrent one: the condition has ended
     anyway): a change that failed (a 5xx, a conflict) is logged, not
     marked, so the next follow posts again and tries again. A failure, or
     a stop, costs a repeated post; neither leaves the task stuck. *)
  let status_now () = Option.map (fun (x : Task_view.t) -> Task.status x.task) (errors ctx "task" (C.task ctx.client ctx.project id)) in
  let withdrawn () =
    match errors ctx "withdraw from review" (C.start ctx.client ctx.project id) with
    | Some _ -> true
    | None -> ( match status_now () with Some s -> s <> Task.In_review | None -> false)
  in
  let back_to_agent o text why =
    if not (said o) then begin
      note (Printf.sprintf "**Not merged:** %s (%s). Back to its agent." why ch.url);
      if withdrawn () then begin
        ctx.feedback v text;
        mark o
      end
      else ctx.log (Printf.sprintf "%s: not withdrawn from review: said again at the next follow" ids)
    end
  in
  (* Found by its branch (B3c): never another's. *)
  if not own_branch then ctx.log (Printf.sprintf "%s: the change found is for branch %s, not its own" ids (Log_text.shown ch.branch))
  else
  match ch.state with
  (* Approved before this round's work was pushed: wait for the push. *)
  | F.Open when approved && Exporter.submitted v -> ()
  | F.Open when approved && not reviewed_head ->
      back_to_agent Moved
        (Shown.concat Shown.empty
           [
             Shown.literal "Your pull request ";
             Shown.inline ch.url;
             Shown.literal
               " was approved, but its branch's head is not the work that was pushed for review (something was \
                pushed to it since). Check what is on your branch, commit what should be there, then call complete \
                to submit it again.";
           ])
        "its branch's head is not the work that was pushed for review"
  | F.Open when approved -> (
      let title = Printf.sprintf "%s (%s)" v.task.title ids in
      let message = Printf.sprintf "Coalesce-Task: %s\nPull request: %s" ids ch.url in
      match f.merge ch ~title ~message with
      | Ok () -> finish "squashed"
      | Error (F.Conflict why) ->
          (* Not mergeable as reviewed: back to its agent, to bring the
             base branch in (new commits: never rewritten), then a new
             round of review. *)
          if not (said Conflict) then begin
            note (Printf.sprintf "**Cannot merge** %s. Back to its agent. GitHub said:\n\n%s" ch.url (quoted why));
            if not (withdrawn ()) then ctx.log (Printf.sprintf "%s: not withdrawn from review: said again at the next follow" ids)
            else begin
            (* The forge's words (its reason) are outside text: framed. *)
            ctx.feedback v
              (Shown.concat Shown.empty
                 [
                   Shown.literal "Your pull request ";
                   Shown.inline ch.url;
                   Shown.literal " was approved but cannot be merged. Merge the base branch into yours (git merge upstream/";
                   Shown.inline ch.base;
                   Shown.literal
                     ": new commits, never a rewrite), resolve any conflicts, commit, then call complete: a new round \
                      of review. The forge said:\n\n";
                   Shown.framed why;
                 ]);
            mark Conflict
            end
          end
      | Error e -> ctx.log (Printf.sprintf "%s: merging %s: %s" ids ch.url (Log_text.shown ~max:1000 (F.error_to_string e))))
  | F.Merged when approved -> finish "by hand, on GitHub"
  | F.Merged ->
      if not (said Merged) then begin
        note
          (Printf.sprintf
             "**Merged by hand** on GitHub (%s), before every reviewer approved: the task is done once they do (or \
              once a project admin changes its reviewers)."
             ch.url);
        mark Merged
      end
  | F.Closed ->
      (* The question first, then the give-back, then the mark only once
         the task is given back (ours or a concurrent one), as above: a
         failure is logged, the next follow asks again and tries again (the
         follower follows a task in progress too, so a withdraw made and a
         give-back failed is finished there). *)
      if not (said Closed) then begin
        ignore
          (errors ctx "ask"
             (C.As_host.post ctx.poster ctx.project (Entry.Task id) Question
                (Printf.sprintf
                   "**Pull request closed without merging:** %s. The task is given back to todo. What now: drop the \
                    task (cancel it), redo it differently (say how), or reopen the pull request?"
                   ch.url)));
        if (Task.status v.task) = Task.In_review then ignore (errors ctx "withdraw from review" (C.start ctx.client ctx.project id));
        let given_back =
          match errors ctx "give back" (C.release ctx.client ctx.project id) with
          | Some _ -> true
          | None -> ( match status_now () with Some s -> s = Task.Todo | None -> false)
        in
        if given_back then begin
          ctx.log (Printf.sprintf "%s: pull request closed without merging" ids);
          mark Closed
        end
        else ctx.log (Printf.sprintf "%s: pull request closed without merging, not given back: asked again at the next follow" ids)
      end
  | F.Open -> ()

let follow_reviews t =
  let ctx = t.ctx in
  match (ctx.forge, ctx.code ()) with
  | Some make, Some c -> (
      match make ~url:(Code.url c) with
      | Error _ -> ()
      | Ok f ->
          Id.Map.iter
            (fun id (v : Task_view.t) ->
              (* Its pull request: the newest change of its branch, for a
                 task at the forge (80f2dfbq, B3c: observed, host.pr not
                 read). *)
              let at_forge = match v.task.hosted.work with At_forge _ -> true | _ -> false in
              match Task.status v.task with
              | (Task.In_review | Task.In_progress) when at_forge && Handle.equal v.task.owner ctx.me && v.leaf -> (
                  let events =
                    Result.bind (f.changes ~branch:(Code.Task_branch.of_task id :> string)) (function
                      | [] -> Ok ("", [])
                      | ch :: _ ->
                          outcome ctx f v ch;
                          Result.map (fun evs -> (ch.url, evs)) (f.events ch))
                  in
                  match events with
                  | Error e -> ctx.log (Printf.sprintf "%s: pull request: %s" (Id.to_string id) (Log_text.shown ~max:1000 (Coalesce_forge.Forge.error_to_string e)))
                  | Ok (url, events) -> (
                      let seen =
                        match C.entries ctx.client ctx.project (Entry.Task id) with
                        | Ok l -> fun e -> List.exists (fun (x : Entry.t) -> contains x.body (mirrored (Coalesce_forge.Forge.event_id e))) l
                        | Error _ -> fun _ -> true
                      in
                      let me_on_forge = bot t f in
                      let fresh =
                        List.filter (fun e -> (not (seen e)) && Some (Coalesce_forge.Forge.event_author e) <> me_on_forge) events
                      in
                      List.iter
                        (fun e ->
                          ignore
                            (errors ctx "mirror review"
                               (C.As_host.post ctx.poster ctx.project (Entry.Task id) Note
                                  (render e ^ "\n\n" ^ mirrored (Coalesce_forge.Forge.event_id e)))))
                        fresh;
                      let todo = List.filter actionable fresh in
                      if todo <> [] then (
                        (* Back to its agent: withdrawn from review. *)
                        if (Task.status v.task) = Task.In_review then
                          ignore (errors ctx "withdraw from review" (C.start ctx.client ctx.project id));
                        (* Written outside coalesce altogether (the least
                           trusted text there is): each comment framed. *)
                        let text =
                          Shown.concat Shown.empty
                            [
                              Shown.literal "Feedback on your pull request ";
                              Shown.inline url;
                              Shown.literal ":\n\n";
                              Shown.concat (Shown.literal "\n\n") (List.map (fun e -> Shown.framed (render e)) todo);
                              Shown.literal
                                "\n\nAddress it: commit your fixes on your branch, then call complete to push them to \
                                 the pull request (ask, if something is unclear).";
                            ]
                        in
                        ctx.log (Printf.sprintf "%s: review feedback (%d)" (Id.to_string id) (List.length todo));
                        ctx.feedback v text)))
              | _ -> ())
            (ctx.views ()))
  | _ -> ()

(* An agent's verdict (it reviewed someone's task), on the task's pull
   request too, for whoever reads it there: a comment (GitHub refuses
   approvals from the pull request's own author, the bot account). *)
let verdict t task ~approve body =
  let ctx = t.ctx in
  (
    match (ctx.forge, ctx.code ()) with
    | Some make, Some c -> (
        match C.task ctx.client ctx.project task with
        | Ok v -> (
            match make ~url:(Code.url c) with
            | Ok f -> (
                let text =
                  Printf.sprintf "**%s** by %s (coalesce review, round %d)%s"
                    (if approve then "Approved" else "Changes requested")
                    (Handle.to_string ctx.me) v.task.round
                    (if body = "" then "" else "\n\n" ^ body)
                in
                (* Its pull request: the newest change of its branch
                   (80f2dfbq, B3c: host.pr not read). *)
                match f.changes ~branch:(Code.Task_branch.of_task task :> string) with
                | Ok (ch :: _) -> (
                    match f.comment ch text with
                    | Ok () -> ctx.log (Printf.sprintf "%s: verdict posted on %s" (Id.to_string task) ch.url)
                    | Error e -> ctx.log (Printf.sprintf "%s: posting the verdict: %s" (Id.to_string task) (Log_text.shown ~max:1000 (Coalesce_forge.Forge.error_to_string e))))
                | Ok [] -> ()
                | Error e -> ctx.log (Printf.sprintf "%s: posting the verdict: %s" (Id.to_string task) (Log_text.shown ~max:1000 (Coalesce_forge.Forge.error_to_string e))))
            | Error _ -> ())
        | Error _ -> ())
    | _ -> ())

(* Review feedback (SPEC §10.4, Pull requests): the pull requests of
   this principal's tasks in review, looked at every [follow]
   seconds. What was said is mirrored on the task, once (its log is
   the record: each entry ends with the forge's id); reviews asking
   for changes, and comments, make the task the agent's to work on
   again ([review] = [changes]: its sandbox resumes) and reach its
   session as a prompt. *)
