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
let contains s sub =
  let n = String.length sub in
  let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
  at 0

let render (e : Coalesce_forge.Forge.event) =
  let module F = Coalesce_forge.Forge in
  let lines l =
    String.concat ""
      (List.map
         (fun (c : F.line_comment) ->
           Printf.sprintf "\n- `%s%s`: %s" c.path (match c.line with Some n -> ":" ^ string_of_int n | None -> "") c.body)
         l)
  in
  match e with
  | Review r ->
      Printf.sprintf "**Review** by %s: %s%s%s" r.author (F.verdict_to_string r.verdict)
        (if r.body = "" then "" else "\n\n" ^ r.body)
        (if r.comments = [] then "" else "\n" ^ lines r.comments)
  | Comment c ->
      Printf.sprintf "**Comment** by %s%s:\n\n%s" c.author
        (match c.at with Some l -> Printf.sprintf " on `%s%s`" l.path (match l.line with Some n -> ":" ^ string_of_int n | None -> "") | None -> "")
        c.body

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
   back, and its sponsor is asked what to do. Notes that should be
   said once are marked by the field [pr_outcome]. *)
let outcome (ctx : Workstream.t) (f : Coalesce_forge.Forge.t) (v : Task_view.t) (ch : Coalesce_forge.Forge.change) =
  let module F = Coalesce_forge.Forge in
  let id = v.task.id and ids = Id.to_string v.task.id in
  let field k = Task.String_map.find_opt k v.task.fields in
  let note body = ignore (errors ctx "note" (C.As_host.post ctx.poster ctx.project (Entry.Task id) Note body)) in
  let mark value =
    ignore
      (errors ctx "pr_outcome field"
         (C.edit_task ctx.client ctx.project id { Op.empty_patch with set_fields = [ (Task.Host.pr_outcome, value) ] }))
  in
  let finish how =
    match C.complete ctx.client ctx.project id ~force:false () with
    | Ok _ ->
        ignore (f.delete_branch ch.branch);
        note (Printf.sprintf "**Merged** (%s): %s. The task is done." how ch.url);
        ctx.log (Printf.sprintf "%s: merged (%s), done" ids how)
    | Error e -> ctx.log (Format.asprintf "%s: completing after the merge: %a" ids C.pp_error e)
  in
  let approved = v.task.status = Task.In_review && Task.approved v.task in
  (* Only the task's own pull request, at the head this host pushed
     (field [export]): the [pr] field is no proof (84jyqfmf §2.1). *)
  let own_branch = ch.branch = "coalesce/" ^ ids in
  let hex s = String.length s >= 7 && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s in
  (* The head this host pushed for the current round (a full sha now;
     a 12-character prefix from before). *)
  let reviewed_head =
    (not (Exporter.submitted v))
    && match field Task.Host.export with Some h when hex h -> String.starts_with ~prefix:h ch.head | _ -> false
  in
  let back_to_agent key text why =
    if field Task.Host.pr_outcome <> Some key && Option.is_some (errors ctx "withdraw from review" (C.start ctx.client ctx.project id))
    then begin
      mark key;
      note (Printf.sprintf "**Not merged:** %s (%s). Back to its agent." why ch.url);
      ctx.feedback v text
    end
  in
  let refuse key why =
    if field Task.Host.pr_outcome <> Some key then begin
      mark key;
      note (Printf.sprintf "**Not merged:** %s (%s)." why ch.url);
      ctx.log (Printf.sprintf "%s: not merged: %s" ids why)
    end
  in
  if not own_branch then
    refuse "wrong-branch"
      (Printf.sprintf "the pull request in the field `pr` is for branch %s, not this task's coalesce/%s" ch.branch ids)
  else
  match ch.state with
  (* Approved before this round's work was pushed: wait for the push. *)
  | F.Open when approved && Exporter.submitted v -> ()
  | F.Open when approved && not reviewed_head ->
      back_to_agent ("moved-" ^ string_of_int v.task.round)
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
          if field Task.Host.pr_outcome <> Some ("conflict-" ^ string_of_int v.task.round) then begin
            mark ("conflict-" ^ string_of_int v.task.round);
            note (Printf.sprintf "**Cannot merge** %s: %s. Back to its agent." ch.url why);
            ignore (errors ctx "withdraw from review" (C.start ctx.client ctx.project id));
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
                 ])
          end
      | Error e -> ctx.log (Printf.sprintf "%s: merging %s: %s" ids ch.url (F.error_to_string e)))
  | F.Merged when approved -> finish "by hand, on GitHub"
  | F.Merged ->
      if field Task.Host.pr_outcome <> Some "merged" then begin
        mark "merged";
        note
          (Printf.sprintf
             "**Merged by hand** on GitHub (%s), before every reviewer approved: the task is done once they do (or \
              once a project admin changes its reviewers)."
             ch.url)
      end
  | F.Closed ->
      if field Task.Host.pr_outcome <> Some "closed" then begin
        mark "closed";
        if v.task.status = Task.In_review then ignore (errors ctx "withdraw from review" (C.start ctx.client ctx.project id));
        ignore (errors ctx "give back" (C.release ctx.client ctx.project id));
        ignore
          (errors ctx "ask"
             (C.As_host.post ctx.poster ctx.project (Entry.Task id) Question
                (Printf.sprintf
                   "**Pull request closed without merging:** %s. The task is back to todo. What now: drop the task \
                    (cancel it), redo it differently (say how), or reopen the pull request?"
                   ch.url)));
        ctx.log (Printf.sprintf "%s: pull request closed without merging" ids)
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
              let field k = Task.String_map.find_opt k v.task.fields in
              match (v.task.status, Option.bind (field Task.Host.pr) pr_number) with
              | (Task.In_review | Task.In_progress), Some n when Handle.equal v.task.owner ctx.me && v.leaf -> (
                  let events =
                    Result.bind (f.get_change n) (fun ch ->
                        outcome ctx f v ch;
                        (* Another branch's pull request: none of its
                           feedback is this task's (84jyqfmf §2.1). *)
                        if ch.branch <> "coalesce/" ^ Id.to_string id then Ok [] else f.events ch)
                  in
                  match events with
                  | Error e -> ctx.log (Printf.sprintf "%s: pull request: %s" (Id.to_string id) (Coalesce_forge.Forge.error_to_string e))
                  | Ok events -> (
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
                        if v.task.status = Task.In_review then
                          ignore (errors ctx "withdraw from review" (C.start ctx.client ctx.project id));
                        (* Written outside coalesce altogether (the least
                           trusted text there is): each comment framed. *)
                        let text =
                          Shown.concat Shown.empty
                            [
                              Shown.literal "Feedback on your pull request ";
                              Shown.inline (Option.value (field Task.Host.pr) ~default:"");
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
            let pr = Task.String_map.find_opt Task.Host.pr v.task.fields in
            let n =
              Option.bind pr (fun u ->
                  match String.rindex_opt u '/' with
                  | Some i -> int_of_string_opt (String.sub u (i + 1) (String.length u - i - 1))
                  | None -> None)
            in
            match (n, make ~url:(Code.url c)) with
            | Some n, Ok f -> (
                let text =
                  Printf.sprintf "**%s** by %s (coalesce review, round %d)%s"
                    (if approve then "Approved" else "Changes requested")
                    (Handle.to_string ctx.me) v.task.round
                    (if body = "" then "" else "\n\n" ^ body)
                in
                match
                  Result.bind (f.get_change n) (fun ch ->
                      if ch.branch = "coalesce/" ^ Id.to_string task then f.comment ch text else Ok ())
                with
                | Ok () -> ctx.log (Printf.sprintf "%s: verdict posted on %s" (Id.to_string task) (Option.get pr))
                | Error e -> ctx.log (Printf.sprintf "%s: posting the verdict: %s" (Id.to_string task) (Coalesce_forge.Forge.error_to_string e)))
            | _ -> ())
        | Error _ -> ())
    | _ -> ())

(* Review feedback (SPEC §10.4, Pull requests): the pull requests of
   this principal's tasks in review, looked at every [follow]
   seconds. What was said is mirrored on the task, once (its log is
   the record: each entry ends with the forge's id); reviews asking
   for changes, and comments, make the task the agent's to work on
   again ([review] = [changes]: its sandbox resumes) and reach its
   session as a prompt. *)
