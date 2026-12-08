(* The work of the agent host's workstreams out (SPEC §10.4, Code, Pull
   requests): exported from a sandbox, checked and pushed through the
   mirror, then its pull request opened or updated, the round recorded.
   Over an explicit context: no reference back into the host. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type ctx = {
  ws : Workstream.t;
  server : string;  (** the coalesce server's URL, for links back to a task *)
  control : Control_plane.control;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  sandboxes : Id.t -> (Control_plane.record list, string) result;
      (** a workstream's sandboxes this server may use (Control_plane.of_task) *)
  sponsor : Handle.t option;  (** told when a push waits too long *)
  retry : float * float * float;  (** the first wait, the longest, and the notice's delay (seconds) *)
  mutable wait : float;  (** the forge's backoff (t56b6ag3): 0 when the last push reached it *)
  mutable next : float;  (** no push before then *)
  mutable outage_said : bool;  (** the project told of this outage *)
  local : (Id.t, float * float) Hashtbl.t;
  sandbox_pending : (Id.t, Timestamp.t * bool) Hashtbl.t;
      (** an export not taken into the mirror (its Sandbox stage): since
          when, and whether said; in memory since B6a (the field
          host.export_pending no longer written), said once a run *)
  last_error : (Id.t, string) Hashtbl.t;
      (** a push's last error, for W-2's notice (in memory: after a restart,
          not known until the next try) *)
      (** a task's own wait and next try, after a failure of its own before
          the mirror kept its work (coalesce-52: one such task must not hold
          up the others) *)
  unreadable_said : (Id.t, unit) Hashtbl.t;  (** the pending values that do not read, logged *)
  pr_tried : (Id.t * string, unit) Hashtbl.t;
      (** F-2's opens asked for in this run, by (task, head): once each (a
          failure then costs one call a run, not one a pass) *)
  on_outcome : unit -> unit;  (** after the typed write: the shadow asked for a pass (7a) *)
  counted : (Id.t, int) Hashtbl.t;
      (** a task's consecutive export answers of the counted kinds (git
          failing, an answer not known: 6v1cmcg2), reset by any other but
          a turn in progress, which neither counts nor resets (no export
          ran: it says nothing of git); in memory: a host restarted in
          between tries afresh *)
}

(* A push not done yet (t56b6ag3), in memory since 80f2dfbq's B6a (the
   typed work holds what is kept). [Sandbox]: the work never reached the
   host's mirror, so exported again from the sandbox. [Mirror]: the
   mirror's branch was moved to [head] (for a task in review, its round
   [round]), so pushed from there. [told]: the sponsor was told. *)
module Pending = struct
  type stage = Sandbox of [ `Mirror | `Pushed_unknown ] | Mirror of { head : string; round : int option }
  type t = { since : Timestamp.t; stage : stage; told : bool }
end

(* ---------- An export's outcome, in both records (80f2dfbq, commit 6) ----------

   One value per outcome, mapped to today's field and to the typed work by
   two matches with no wildcard, side by side: a new outcome is added to
   both or to neither. *)
type failure =
  | Rejected of { error : string; head : string }
      (** the repository's refusal; the head the push tried (80f2dfbq, B2b-1:
          before, the mirror's tip of the branch, the forge's last head or
          none, which K-5 would have exported again at every comparison) *)
  | Refused_ours of { error : string; tip : string option }
      (** the bundle not verified, other refs, not a fast-forward; the tip it was exporting, when read *)
  | Export_failed of { error : string; tip : string option }  (** the export itself failed; the sandbox's tip, when read *)

(* What ends an export: the typed work records each (80f2dfbq, B6a: the
   field host.export no longer written). *)
type final =
  | Pushed of { sha : string; round : int option }  (** the round the push was for (At_forge's round) *)
  | Nothing_to_export of { tip : string option }  (** the branch's tip in the sandbox ([None]: no such branch) *)
  | Failed of failure

type outcome = Final of final | Waiting_push of { head : string; round : int option; since : Timestamp.t }
(** [Waiting_push]: in the mirror, the push not done; today's
    the typed value says it (Waiting; [pending] records it). *)

let failure_error = function Rejected { error; _ } | Refused_ours { error; _ } | Export_failed { error; _ } -> error

(* One line of an error, for a refusal's text. *)
let line_of e =
  let first = match String.index_opt e '\n' with Some i -> String.sub e 0 i | None -> e in
  let first = if String.length first > 200 then String.sub first 0 200 else first in
  match Hosted.line_of_string first with Ok l -> l | Error _ -> Result.get_ok (Hosted.line_of_string "(no message)")

let work_of_outcome o : (Hosted.work, string) result =
  let ( let* ) = Result.bind in
  let head = Hosted.head_of_string in
  let opt f = function None -> Ok None | Some x -> Result.map Option.some (f x) in
  let round = opt Hosted.round_of_int in
  match o with
  | Final (Pushed { sha; round = r }) ->
      let* h = head sha in
      let* r = round r in
      Ok (Hosted.At_forge { head = h; round = r })
  | Waiting_push { head = hd; round = r; since } ->
      let* h = head hd in
      let* r = round r in
      Ok (Hosted.Waiting { head = h; round = r; since })
  | Final (Failed (Rejected { error; head = h })) ->
      let* h = head h in
      Ok (Hosted.Refused { head = Some h; refusal = Repositorys (line_of error) })
  (* At the tip refused, when read (the review of e3b1af8, R1): K-1 is
     then Same until the tip moves, as today's failed means. *)
  | Final (Failed (Refused_ours { error; tip } | Export_failed { error; tip })) ->
      let* h = opt head tip in
      Ok (Hosted.Refused { head = h; refusal = Ours (line_of error) })
  | Final (Nothing_to_export { tip }) ->
      let* t = opt head tip in
      Ok (Hosted.Nothing_to_push { tip = t })

let work_name : Hosted.work -> string = function
  | Unknown -> "unknown"
  | Nothing_to_push _ -> "nothing_to_push"
  | Waiting _ -> "waiting"
  | At_forge _ -> "at_forge"
  | Refused _ -> "refused"

(* The outcome in the typed value, after today's field (always, since
   80f2dfbq's B1a): [expected] the view's work; stale, read again and
   tried once more. A refused edge that is not from a person's give-up is
   a finding (said so in the log, which the tests fail on); a give-up is
   left. Never fails today's path. *)
let typed ctx (v : Task_view.t) o =
  let id = Id.to_string v.task.id in
  let log m = ctx.ws.log (Printf.sprintf "%s: shadow: %s" id m) in
  match work_of_outcome o with
  | Error e -> log ("the outcome's work does not read: " ^ e)
  | Ok next ->
      let write expected = C.As_host.update_hosted ctx.ws.poster ctx.ws.project v.task.id [ Set_work { expected; next } ] in
      let reason details = match List.assoc_opt "reason" details with Some (`String r) -> Some r | _ -> None in
      let rec go expected tries =
        match write expected with
        | Ok _ -> ()
        | Error (C.Api { status = 409; details; _ }) when reason details = Some "stale" && tries > 0 -> (
            match C.task ctx.ws.client ctx.ws.project v.task.id with
            | Ok v' -> go v'.task.hosted.work (tries - 1)
            | Error e -> log (Format.asprintf "the work's re-read: %a" C.pp_error e))
        | Error e -> (
            match expected with
            | Refused { refusal = Given_up _; _ } -> log "given up by a person: the outcome not recorded"
            | _ -> log (Format.asprintf "FINDING: %s -> %s refused: %a" (work_name expected) (work_name next) C.pp_error e))
      in
      go v.task.hosted.work 1;
      ctx.on_outcome ()

(* A push may be tried now: one backoff for the forge, since a forge down
   fails every push (coalesce-52); grown only by a push that failed to
   reach it, reset only by one that did (pushed, or rejected). *)
let due ctx = Eio.Time.now ctx.clock >= ctx.next

let reached ctx =
  ctx.wait <- 0.;
  ctx.next <- 0.;
  ctx.outage_said <- false

(* A task's own export may be tried now (its failures before the mirror
   kept the work delay it alone). *)
let task_due ctx (v : Task_view.t) =
  match Hashtbl.find_opt ctx.local v.task.id with
  (* Its pending state gone (reopened, reassigned, given up): so is its
     wait. Pending: waiting in its typed value, or not taken into the
     mirror (this run's [sandbox_pending]); since B6a no field. *)
  | Some _ when (not (Hashtbl.mem ctx.sandbox_pending v.task.id)) && (match v.task.hosted.work with Waiting _ -> false | _ -> true) ->
      Hashtbl.remove ctx.local v.task.id;
      true
  | Some (_, next) -> Eio.Time.now ctx.clock >= next
  | None -> true

let grow (first, cap) wait = if wait <= 0. then first else Float.min cap (2. *. wait)

(* Quoted as an indented code block: no fence its text could close. *)
let indented e = String.concat "\n" (List.map (fun l -> "    " ^ l) (String.split_on_char '\n' e))

(* What a note quotes of git's error: bounded. *)
let bounded e = if String.length e <= 2000 then e else String.sub e 0 2000 ^ "\n…"

(* The counted export answers (git failing, an answer not known) refused
   at this many in a row in one run (6v1cmcg2). *)
let counted_bound = 3

let errors ctx what r = Workstream.errors ctx.ws what r

(* In review, its round not pushed yet (the typed value: 80f2dfbq, B3c). *)
let submitted (v : Task_view.t) = (Task.status v.task) = Task.In_review && not (Owed.pushed v)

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
      if value <> `Failed then Ok false
      else
        Result.map
          (fun (v' : Task_view.t) -> (Task.status v'.task) = Task.In_review && v'.task.round = v.task.round && submitted v')
          (C.task ctx.ws.client ctx.ws.project v.task.id)
    with
    | Error _ -> ()
    | Ok unpushed ->
    (* The round pushed is the typed value's (At_forge's round, B3c);
       host.export_round no longer written (B6a). *)
    if unpushed then begin
      ignore (errors ctx "withdraw from review" (C.start ctx.ws.client ctx.ws.project v.task.id));
      ctx.ws.feedback v
        (Shown.literal
           "Your submission for review could not be pushed: see the latest note on your task. Fix it (commit, \
            never rewrite what was submitted), then call complete again.")
    end
  end

(* [quiet]: a failure is logged, not noted again (one already said at that
   head). [on_failed]: called once a failure is noted (the told mark
   [Pr_failed head], after the post: 80f2dfbq, B4b). *)
let pull_request ?(quiet = false) ?(on_change = ignore) ?(on_failed = ignore) ctx (c : Code.t) (v : Task_view.t) ~branch =
  let module F = Coalesce_forge.Forge in
  match ctx.ws.forge with
  | None -> ()
  | Some make -> (
      let id = Id.to_string v.task.id in
      let note body = ignore (errors ctx "note" (C.As_host.post ctx.ws.poster ctx.ws.project (Entry.Task v.task.id) Note body)) in
      let failed body =
        if quiet then ctx.ws.log (id ^ ": " ^ body)
        else begin
          note body;
          on_failed ()
        end
      in
      (* The pull request, recorded twice: the host's field (host.pr, its
         state, dropped when the task leaves done) and a link on the task,
         which a reopen keeps, so that the work's later rounds can learn
         what became of it (76bc52rg). *)
      (* The links read afresh: [v] is from before the export, which has
         just added the commit's link; a patch of links from [v] would
         drop it (a patch replaces the whole list). *)
      let set_pr (ch : F.change) =
        match errors ctx "task" (C.task ctx.ws.client ctx.ws.project v.task.id) with
        | None ->
            (* Not read: the field alone (the link waits for the next
               push), never links from the stale [v]. *)
            if Host_fields.Pr.get v <> Some ch.url then
              ignore (errors ctx "pr field" (C.As_host.edit_task ctx.ws.poster ctx.ws.project v.task.id (Host_fields.Pr.patch ch.url)))
        | Some current ->
            let has_link = List.exists (fun (l : Task.link) -> l.rel = Task.Pr && l.target = ch.url) current.task.links in
            if Host_fields.Pr.get current <> Some ch.url || not has_link then
              let patch = Host_fields.Pr.patch ch.url in
              let patch =
                if has_link then patch
                else { patch with links = Some (current.task.links @ [ { Task.rel = Task.Pr; target = ch.url } ]) }
              in
              ignore (errors ctx "pr field" (C.As_host.edit_task ctx.ws.poster ctx.ws.project v.task.id patch))
      in
      let rec retrying n f =
        match f () with
        | Error (F.Rate_limited s) when n > 0 && s <= 120. ->
            ctx.ws.log (Printf.sprintf "%s: pull request: rate limited, waiting %.0f s" id s);
            Eio.Time.sleep ctx.clock s;
            retrying (n - 1) f
        | r -> r
      in
      (* A round's reviewers who review on GitHub (humans with a login:
         agents give their verdicts in coalesce), asked there. *)
      let ask_reviewers (f : F.t) (ch : F.change) =
        if (Task.status v.task) = Task.In_review && not (Handle.Set.is_empty v.task.reviewers) then
          match C.principals ctx.ws.client with
          | Error _ -> ()
          | Ok ps ->
              let logins =
                List.filter_map
                  (fun (p : Principal.t) ->
                    if Handle.Set.mem p.handle v.task.reviewers && p.kind = Principal.Human then p.github else None)
                  ps
              in
              match f.request_review ch ~logins with
              | Ok () -> if logins <> [] then ctx.ws.log (Printf.sprintf "%s: review asked of %s on GitHub" id (String.concat ", " logins))
              | Error e -> ctx.ws.log (Printf.sprintf "%s: asking for reviews: %s" id (Log_text.shown ~max:1000 (F.error_to_string e)))
      in
      match make ~url:(Code.url c) with
      | Error why ->
          ctx.ws.log (Printf.sprintf "%s: no pull request: %s" id why);
          if submitted v then (
            set_review ctx v `Failed;
            failed (Printf.sprintf "**Not submitted for review:** no pull request can be opened (%s)." why))
      | Ok f -> (
          match retrying 2 (fun () -> f.find_change ~branch) with
          | Ok (Some ch) ->
              set_pr ch;
              on_change ch;
              set_review ctx v `Pushed;
              ask_reviewers f ch;
              ctx.ws.log (Printf.sprintf "%s: pull request %s updated by the push" id ch.url)
          | Ok None -> (
              let page = Printf.sprintf "%s/#/p/%s/tasks/%s" ctx.server ctx.ws.project id in
              (* The earlier work its agent was told of, named (76bc52rg). *)
              let earlier = match Earlier_work.in_body ctx.ws c v with Some s -> s ^ "\n\n" | None -> "" in
              let body =
                Printf.sprintf "%s\n\n---\n%sCoalesce task [%s](%s), by %s." v.task.description earlier id page
                  (Handle.to_string ctx.ws.me)
              in
              match retrying 2 (fun () -> f.open_change ~branch ~base:(Code.branch c) ~title:v.task.title ~body) with
              | Ok ch ->
                  set_pr ch;
                  on_change ch;
                  set_review ctx v `Pushed;
                  ask_reviewers f ch;
                  note (Printf.sprintf "**Pull request** #%d opened on %s: %s" ch.number f.repository ch.url);
                  ctx.ws.log (Printf.sprintf "%s: pull request %s opened" id ch.url)
              | Error e ->
                  set_review ctx v `Failed;
                  failed (Printf.sprintf "**Pull request failed** for branch %s. GitHub said:\n\n%s" branch (F.quoted (Log_text.shown ~max:1000 (F.error_to_string e)))))
          | Error e ->
              set_review ctx v `Failed;
              failed (Printf.sprintf "**Pull request failed** for branch %s. GitHub said:\n\n%s" branch (F.quoted (Log_text.shown ~max:1000 (F.error_to_string e))))))

(* One task's work out: exported, checked, pushed, recorded (its typed work),
   said. Idempotent, which the loop below relies on to export again
   whenever in doubt (22he4gt9): a branch whose tip is already pushed
   moves nothing (Code.receive: a fast-forward of itself), the push is up
   to date, and the same head is recorded again; a tip that rewrote the
   pushed work is refused (Failed, then not tried again). Its only cost
   when nothing changed is a second "The work is pushed" note. *)
(* The work pushed: linked, recorded as exactly what was pushed (its head,
   and for a task in review the round it was exported for: [round],
   coalesce-52's point 1), the pending state cleared, said; then its pull
   request. *)
let record ctx c (v : Task_view.t) ~root ~sha ~n ~round ~left_out =
  Hashtbl.remove ctx.local v.task.id;
  let id = Id.to_string v.task.id in
  let ref_ = (Code.Task_branch.of_task v.task.id :> string) in
  let note body = ignore (errors ctx "note" (C.As_host.post ctx.ws.poster ctx.ws.project (Entry.Task v.task.id) Note body)) in
  let short = String.sub sha 0 (min 12 (String.length sha)) in
  let link = { Task.rel = Task.Commit; target = ref_ ^ "@" ^ short } in
  let o = Pushed { sha; round } in
  let links =
    List.filter
      (fun (l : Task.link) -> l.rel <> Task.Commit || not (String.starts_with ~prefix:(ref_ ^ "@") l.target))
      v.task.links
  in
  ignore
    (errors ctx "link the work"
       (C.As_host.edit_task ctx.ws.poster ctx.ws.project v.task.id
          {
            Op.empty_patch with
            links = Some (links @ [ link ]);
          }));
  Hashtbl.remove ctx.sandbox_pending v.task.id;
  typed ctx v (Final o);
  ignore n;
  (* "The work is pushed" is F-1's, said once per head by the task rows
     (80f2dfbq, B4a): what was left out, known only here, said here. *)
  if left_out <> "" then note (Printf.sprintf "Pushed branch %s at %s.%s" ref_ short left_out);
  ctx.ws.log (Printf.sprintf "%s: pushed %s (%s) for workstream %s" id ref_ short (Id.to_string root));
  (* Its pull request is the task rows' (F-2, 80f2dfbq B3b), at the next
     pass. A forge configured whose client can't be made: none can be
     opened, said, and a submitted round withdrawn, as before. *)
  match ctx.ws.forge with
  | Some make -> (
      match make ~url:(Code.url c) with
      | Error why ->
          ctx.ws.log (Printf.sprintf "%s: no pull request: %s" id why);
          if submitted v then begin
            set_review ctx v `Failed;
            note (Printf.sprintf "**Not submitted for review:** no pull request can be opened (%s)." why)
          end
      | Ok _ -> ())
  | None -> ()

(* Refused (ours or the forge's): failed, the pending state cleared, said;
   the review failed only for the round this push was for. *)
let refused ctx (v : Task_view.t) ~round (f : failure) =
  Hashtbl.remove ctx.local v.task.id;
  let ref_ = (Code.Task_branch.of_task v.task.id :> string) in
  let e = failure_error f in
  Hashtbl.remove ctx.sandbox_pending v.task.id;
  typed ctx v (Final (Failed f));
  if round = None || round = Some v.task.round then set_review ctx v `Failed;
  ignore
    (errors ctx "note"
       (C.As_host.post ctx.ws.poster ctx.ws.project (Entry.Task v.task.id) Note
          (Printf.sprintf "**Push failed** for branch %s: %s%s" ref_ (bounded e)
             (match f with
             (* The commit, not its ref, which later work moves; and whose
                mirror, as the task may be another's by then (fkdqv3ck). *)
             | Rejected { head; _ } ->
                 Printf.sprintf "\n\nThe mirror of `%s`'s agent host keeps commit `%s` until it is pushed, or the task is cancelled."
                   (Handle.to_string ctx.ws.me) head
             | Refused_ours _ | Export_failed _ -> ""))))

(* A failure that may pass (t56b6ag3): nothing recorded final, the
   pending state says since when and what a retry does, the mirror's
   backoff grows; past the notice's delay, said once on the task (the
   field's told mark, across restarts) and once to the sponsor for the
   outage. *)
let overdue ctx (p : Pending.t) =
  let _, _, notice = ctx.retry in
  (* Timestamps in canonical form: their order is the text's. *)
  String.compare (Timestamp.to_string p.since) (Timestamp.to_string (Timestamp.of_unix_seconds (Eio.Time.now ctx.clock -. notice))) <= 0

(* Said once a pending push is overdue: the note on the task first, then
   the told mark (a crash between the two says it twice, rather than
   never: coalesce-52), and one message for the outage to the sponsor. *)
let tell ctx c (v : Task_view.t) (p : Pending.t) ~error =
  let _, cap, notice = ctx.retry in
  let id = Id.to_string v.task.id in
  let ref_ = (Code.Task_branch.of_task v.task.id :> string) in
  let minutes = int_of_float (notice /. 60.) in
  let repository = "the repository, the network, or the credential in the host's git environment (ssh agent, credential helper)" in
  let posted =
    errors ctx "note"
      (C.As_host.post ctx.ws.poster ctx.ws.project (Entry.Task v.task.id) Note
         (Printf.sprintf
            "**Push not done yet** for branch %s, since %s (over %d minutes): %s The host goes on trying (every %.0f minutes at most). The last error:\n\n%s\n\nTo fix: %s. To try at once: restart the agent host. To give the work up: `coalesce task give-up %s --reason …` (a person's)."
            ref_ (Timestamp.to_string p.since) minutes
            (match p.stage with
            | Pending.Mirror _ -> "the host's mirror keeps the work, and the repository could not be reached or did not take it."
            | Sandbox `Mirror -> "the work exported from the sandbox could not be taken into the host's mirror (git there failed), so it is exported again."
            | Sandbox `Pushed_unknown ->
                "the work is still in the sandbox only. It does not follow from the branch as the host last fetched it, and the repository cannot be fetched to see what is there now, so it is exported again.")
            (cap /. 60.) (indented (bounded error))
            (match p.stage with
            | Pending.Mirror _ -> repository
            | Sandbox `Mirror -> "the host's mirror (its disk, its git), in the host's state directory"
            | Sandbox `Pushed_unknown -> repository)
            id))
  in
  if posted <> None then begin
    Hashtbl.replace ctx.sandbox_pending v.task.id (p.since, true);
    match p.stage with
    | Pending.Mirror _ when not ctx.outage_said ->
        ctx.outage_said <- true;
        ignore
          (errors ctx "message"
             (C.As_host.post ctx.ws.poster ctx.ws.project Entry.Project Message
                (Printf.sprintf "%s**Pushes not done yet**, since %s: the host cannot push to %s (task %s first; each such task says so in a note). It goes on trying."
                   (match ctx.sponsor with Some h -> "@" ^ Handle.to_string h ^ " " | None -> "")
                   (Timestamp.to_string p.since) (Code.url c) id)))
    | _ -> ()
  end

(* A failure that may pass (t56b6ag3): nothing recorded final, the
   pending state says since when and what a retry does. [cause]: a push
   that failed to reach the forge grows the forge's backoff; a failure of
   the task's own before the mirror kept its work, the task's own wait;
   a push not tried (the forge waited for), neither. Past the notice's
   delay, said once ([tell]). *)
let pending ctx c (v : Task_view.t) ~stage ~error ~cause =
  let first, cap, _ = ctx.retry in
  let now = Eio.Time.now ctx.clock in
  let id = Id.to_string v.task.id in
  let ref_ = (Code.Task_branch.of_task v.task.id :> string) in
  (match cause with
  | `Forge ->
      ctx.wait <- grow (first, cap) ctx.wait;
      ctx.next <- now +. ctx.wait;
      ctx.ws.log (Printf.sprintf "%s: push of %s not done, the repository tried again in %.0f s: %s" id ref_ ctx.wait (Log_text.shown ~max:1000 error))
  | `Task ->
      let wait = grow (first, cap) (match Hashtbl.find_opt ctx.local v.task.id with Some (w, _) -> w | None -> 0.) in
      Hashtbl.replace ctx.local v.task.id (wait, now +. wait);
      ctx.ws.log (Printf.sprintf "%s: export of %s not taken into the mirror, tried again in %.0f s: %s" id ref_ wait (Log_text.shown ~max:1000 error))
  | `Not_tried -> ctx.ws.log (Printf.sprintf "%s: %s kept in the mirror, pushed once the repository answers" id ref_));
  (* Since when, and whether said (B6a: no field): waiting in the mirror,
     the typed value's since at that head (W-2 says it, from the typed
     value); not taken into the mirror, this run's. *)
  let since, told =
    match stage with
    | Pending.Mirror { head; _ } -> (
        match v.task.hosted.work with
        | Waiting w when Hosted.head_to_string w.head = head -> (w.since, true)
        | _ -> (Timestamp.of_unix_seconds now, true))
    | Pending.Sandbox _ -> (
        match Hashtbl.find_opt ctx.sandbox_pending v.task.id with
        | Some st -> st
        | None ->
            let st = (Timestamp.of_unix_seconds now, false) in
            Hashtbl.replace ctx.sandbox_pending v.task.id st;
            st)
  in
  let p = { Pending.since; stage; told } in
  Hashtbl.replace ctx.last_error v.task.id error;
  match stage with
  | Pending.Mirror { head; round } -> typed ctx v (Waiting_push { head; round; since })
  (* The mirror's own failure, before it kept the work: no typed saying
     for it (the work is not waiting), said here as before, on the
     field's told mark. A push waiting in the mirror is W-2's, said by
     the task rows ([say]). *)
  | Pending.Sandbox _ -> if (not told) && overdue ctx p then tell ctx c v p ~error

let round_of (v : Task_view.t) = if Task.status v.task = Task.In_review then Some v.task.round else None

(* One task's work out: exported, checked, pushed, recorded (its typed work),
   said. Idempotent, which the loop below relies on to export again
   whenever in doubt (22he4gt9): a branch whose tip is already pushed
   moves nothing (Code.receive: a fast-forward of itself), the push is up
   to date, and the same head is recorded again; a tip that rewrote the
   pushed work is refused (Failed, then not tried again). Its only cost
   when nothing changed is a second "The work is pushed" note. *)
(* [fence] (80f2dfbq, B2b-1): the export the typed comparison decided, of
   head [h] read at the root mark's turn [n]. Busy is read false and the
   branch's tip is still [h] just before the export, or nothing is done.
   The bundle goes into the mirror unpushed; then, before any push, the
   sandbox's tip read just after the export must be the bundle's head, that
   head [h] or one commit whose only parent is [h] (abscind's commitDirty,
   the agent's tracked changes committed for it), and the root's mark still
   at turn [n], neither collecting nor resetting. Every way to prompt the
   agent writes Turn first, and commits happen only in a turn (A4), so with
   the turn still [n] that one commit can only be the export's own: the
   host never pushes a head the comparison did not decide (S2). Otherwise
   the pending ref is put back as it was (read before the receive: the
   work a waiting push names kept, coalesce-e8's F1 on 4de3607), nothing
   recorded, and the next comparison decides. A root with no mark (a
   volume from before the typed value) has one at turn 0 by the time it
   is exported: the comparison's Occupants make it, and its exports run
   only once those are taken; a root not among the views is never
   compared. So only a root's read failing refuses for want of a mark,
   until the next comparison (Q1 of the same review). *)
let export_task ?fence ctx c ~root ~sandbox (v : Task_view.t) =
  let ref_ = (Code.Task_branch.of_task v.task.id :> string) in
  let branch = Code.Task_branch.of_task v.task.id in
  let id = Id.to_string v.task.id in
  (* Its final outcome recorded in the typed work alone (80f2dfbq, B6a:
     host.export and host.export_pending no longer written). *)
  let mark (o : final) =
    Hashtbl.remove ctx.sandbox_pending v.task.id;
    typed ctx v (Final o)
  in
  let note body = ignore (errors ctx "note" (C.As_host.post ctx.ws.poster ctx.ws.project (Entry.Task v.task.id) Note body)) in
  let file = Code.temp c in
  let finally () = try Sys.remove file with Sys_error _ -> () in
  Fun.protect ~finally @@ fun () ->
  let fence_log m = ctx.ws.log (Printf.sprintf "%s: the export not pushed (the fence): %s" id m) in
  let busy_free () = match Control_plane.busy ctx.control sandbox with `Busy (Some false) -> true | _ -> false in
  let state = match Control_plane.git_status ctx.control sandbox with Ok (Some g) -> Some g | _ -> None in
  (* The branch's tip in the sandbox, as the export started from it. *)
  let sandbox_tip = Option.bind state (fun (g : Control_plane.git_state) -> List.assoc_opt ref_ g.branches) in
  match fence with
  | Some (h, _) when not (busy_free ()) -> fence_log (Printf.sprintf "busy before the export (of %s)" (Hosted.head_to_string h))
  | Some (h, _) when sandbox_tip <> Some (Hosted.head_to_string h) ->
      fence_log (Printf.sprintf "the tip moved since the comparison (%s, now %s): the next comparison decides" (Hosted.head_to_string h) (Option.value sandbox_tip ~default:"none"))
  | _ -> (
  let base = Option.bind state (fun (g : Control_plane.git_state) -> List.assoc_opt (Code.branch c) g.upstream) in
  let message = Printf.sprintf "%s\n\nCoalesce-Task: %s" v.task.title id in
  let export commit_dirty = Control_plane.export ctx.control ~fs:ctx.fs sandbox ~ref_ ?base ~commit_dirty ~message file in
  (* Only the tracked files' changes are committed for the agent: its
     new files are its to commit, and what it leaves untracked
     (scratch files, outputs nobody ignores) is listed for the
     reviewer instead (2t0tjm76). Nothing is committed when another
     branch is checked out. *)
  let on_ref = ref true in
  let exported =
    match export `Tracked with
    | Error Control_plane.Export_answer.Not_on_ref ->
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
  (* The control plane's answer, closed (6v1cmcg2): no wildcard, so that
     no answer is given up by a default. Three kinds: passing (tried again
     at the next turn's end or pass, never failed, which only a person
     undoes), final (said, the work refused), and counted (git failing,
     an answer not known: tried again, and refused and said at the third
     in a row in this run, so that a lasting one is said once instead of
     retried for ever unseen; a restart tries afresh, nothing being lost
     meanwhile). A stale index.lock is a counted one: git never removes
     it, so retrying cannot clear it, and its refusal names it. *)
  let module A = Control_plane.Export_answer in
  let final e =
    Hashtbl.remove ctx.counted v.task.id;
    mark (Failed (Export_failed { error = e; tip = sandbox_tip }));
    set_review ctx v `Failed;
    note (Printf.sprintf "**Export failed** for branch %s: %s" ref_ (bounded e))
  in
  let passing a =
    Hashtbl.remove ctx.counted v.task.id;
    ctx.ws.log (Printf.sprintf "%s: export: %s (tried again later)" id (A.describe a))
  in
  let counted a =
    let n = 1 + Option.value (Hashtbl.find_opt ctx.counted v.task.id) ~default:0 in
    if n >= counted_bound then final (Printf.sprintf "%s (%d times in a row)" (A.describe a) n)
    else begin
      Hashtbl.replace ctx.counted v.task.id n;
      ctx.ws.log (Printf.sprintf "%s: export: %s (tried again later, %d of %d)" id (A.describe a) n counted_bound)
    end
  in
  match exported with
  (* After the turn running in the workstream; it neither counts nor
     resets the count: no export ran. *)
  | Error A.Turn_in_progress -> ()
  | Error A.Nothing_to_export ->
      Hashtbl.remove ctx.counted v.task.id;
      mark (Nothing_to_export { tip = sandbox_tip });
      set_review ctx v `Failed;
      note (Printf.sprintf "No work to push: branch %s has no commits over %s.%s" ref_ (Code.branch c) left_out)
  (* Passing (abscind's README at experiments c881683): the sandbox not
     running, another transfer on it, its commands or a gateway past their
     deadline, agentd's turn status not read, a 404 (also what a sandbox
     recreated mid-transfer answers), no answer at all. [Not_on_ref] is
     answered to the export with commitDirty only, retried above without
     it: here, a second one. *)
  | Error ((A.Not_running | A.Transfer_in_progress | A.Sandbox_timeout | A.Gateway_timeout _ | A.Status_unread | A.Gone | A.Unreachable _ | A.Not_on_ref) as a) -> passing a
  (* Final: the same sandbox answers them again. *)
  | Error ((A.Too_large _ | A.Bad_request _) as a) -> final (A.describe a)
  | Error ((A.Git_failed _ | A.Unknown _) as a) -> counted a
  | Ok () -> (
      Hashtbl.remove ctx.counted v.task.id;
      let round = round_of v in
      (* Into the mirror whatever the forge's backoff; pushed only once it
         allows (coalesce-52: an outage keeps no sandbox running). *)
      (* Fenced: into the mirror unpushed, checked, then pushed. The
         pending ref read first, put back as it was on a refusal (F1). *)
      let pushed = Earlier_work.pushed_head v in
      let through_fence () =
        match fence with
        | None -> `Received (Code.receive ~push:(due ctx) ?pushed c ~ref_:branch file)
        | Some (h, n) -> (
            match Code.pending_head c branch with
            | Error e ->
                fence_log ("its pending ref not read: " ^ e);
                `Fenced
            | Ok was -> (
            let waiting = match v.task.hosted.work with Waiting { head; _ } -> Some (Hosted.head_to_string head) | _ -> None in
            match Code.receive ~push:false ?waiting ?pushed c ~ref_:branch file with
            | Error (In_mirror { head = h'; _ } | There { head = h'; _ }) as received -> (
                let after =
                  match Control_plane.git_status ctx.control sandbox with
                  | Ok (Some g) -> List.assoc_opt ref_ g.branches
                  | _ -> None
                in
                let hs = Hosted.head_to_string h in
                let shape = h' = hs || Code.parents c h' = Ok [ hs ] in
                let turn_still =
                  match C.task ctx.ws.client ctx.ws.project root with
                  | Ok rv -> (
                      match rv.task.hosted.slot with
                      | Some sl -> sl.turn = n && not (Hosted.collecting sl || Hosted.resetting sl)
                      | None -> false)
                  | Error _ -> false
                in
                (* For a head that is there already, nothing was moved, and this
                   moves nothing. *)
                let refuse why =
                  Code.restore_pending c branch ~was ~head:h';
                  why ();
                  `Fenced
                in
                if after <> Some h' then
                  refuse (fun () -> fence_log (Printf.sprintf "the sandbox's tip %s is not the bundle's head %s" (Option.value after ~default:"none") h'))
                else if not shape then
                  refuse (fun () -> ctx.ws.log (Printf.sprintf "%s: FINDING: the bundle's head %s is neither %s nor one commit on it" id h' hs))
                else if not turn_still then
                  refuse (fun () -> fence_log (Printf.sprintf "the root's mark moved past turn %d (a turn since the comparison)" n))
                else
                  match received with
                  | Error (In_mirror _) when due ctx -> `Received (Code.push c ~ref_:branch ~head:h')
                  | _ -> `Received received)
            | r -> `Received r))
      in
      match through_fence () with
      | `Fenced -> ()
      | `Received r ->
      match r with
      | Error (Refused e) -> refused ctx v ~round (Refused_ours { error = e; tip = sandbox_tip })
      (* At the head tried: K-1 then settles it until the branch moves. *)
      | Error (Rejected { head; error }) ->
          reached ctx;
          refused ctx v ~round (Rejected { error; head })
      | Error (Not_in_mirror { error; cause }) -> pending ctx c v ~stage:(Pending.Sandbox cause) ~error ~cause:`Task
      | Error (In_mirror { head; error; tried }) ->
          pending ctx c v ~stage:(Pending.Mirror { head; round }) ~error ~cause:(if tried then `Forge else `Not_tried)
      (* F2 (coalesce-e8 on b9f6750): the branch rewritten under the head
         waiting in the mirror. Nothing written: the typed value stays
         Waiting at that head and its pending field with it, so the push
         from the mirror still pushes it. The typed work holds one case,
         so "h1 refused" is only logged; its own backoff keeps the
         comparison's decision, made again while the mark is dirty, from
         exporting at every pass. Said once on the task (B4c-1): a note,
         then the told mark [Rewritten_under p], pruned with that head and
         taken back by the comparison once the branch is back at it
         (Shadow). *)
      | Error (Not_over_pending { pending = p; error }) ->
          let first, cap, _ = ctx.retry in
          let wait = grow (first, cap) (match Hashtbl.find_opt ctx.local v.task.id with Some (w, _) -> w | None -> 0.) in
          Hashtbl.replace ctx.local v.task.id (wait, Eio.Time.now ctx.clock +. wait);
          ctx.ws.log
            (Printf.sprintf "%s: not exported over the head waiting in the mirror (%s), tried again in %.0f s: %s" id p wait error);
          (match Hosted.head_of_string p with
          | Ok h when not (Hosted.Told.mem (Rewritten_under h) v.task.hosted.told) ->
              let ref_ = (Code.Task_branch.of_task v.task.id :> string) in
              let short h = let h = Hosted.head_to_string h in String.sub h 0 (min 12 (String.length h)) in
              if
                Option.is_some
                  (errors ctx "note"
                     (C.As_host.post ctx.ws.poster ctx.ws.project (Entry.Task v.task.id) Note
                        (Printf.sprintf
                           "**Branch rewritten** under the work waiting for its push: %s no longer contains %s, which waits in the host's mirror to be pushed. That work is pushed as it is; new work is taken only on top of it (commits after %s, never a rewrite of it)."
                           ref_ (short h) (short h))))
              then ignore (errors ctx "rewritten_under mark" (C.As_host.update_hosted ctx.ws.poster ctx.ws.project v.task.id [ Hosted.Add_told (Rewritten_under h) ]))
          | Ok _ | Error _ -> ())
      | Ok (sha, n) ->
          reached ctx;
          record ctx c v ~root ~sha ~n ~round ~left_out
      (* Nothing pushed: whether the repository takes a push isn't known. *)
      | Error (There { head = sha; commits = n }) -> record ctx c v ~root ~sha ~n ~round ~left_out))

(* A workstream's work out (SPEC §10.4, Code): after each of its
   turns, and from the loop below for what a turn did not do (the
   host stopped, the sandbox was not running then). *)
(* One export at a time per workstream: after a turn, and from the loop,
   they would otherwise push the same task twice at once (and the
   second's refused pull request withdraw a submission that was in
   fact pushed). Each reads the tasks inside the lock: the second
   finds the work pushed. *)
type t = { ctx : ctx; exporting : (Id.t, Eio.Mutex.t) Hashtbl.t  (** one export at a time per workstream *) }

let create ?sponsor ?(push_retry = (60., 1800., 1200.)) ?(on_outcome = ignore) ws ~server ~control ~fs ~clock ~sandboxes =
  {
    ctx =
      {
        ws; server; control; fs; clock; sandboxes; sponsor; retry = push_retry; wait = 0.; next = 0.; outage_said = false;
        local = Hashtbl.create 4; sandbox_pending = Hashtbl.create 4; last_error = Hashtbl.create 4; unreadable_said = Hashtbl.create 4; pr_tried = Hashtbl.create 4; on_outcome; counted = Hashtbl.create 4;
      };
    exporting = Hashtbl.create 4;
  }

let lock t root =
  match Hashtbl.find_opt t.exporting root with
  | Some m -> m
  | None ->
      let m = Eio.Mutex.create () in
      Hashtbl.replace t.exporting root m;
      m

(* The exports the typed comparison decided (80f2dfbq, B2b-1): each
   [(task, h, n)], its head [h] read at the root mark's turn [n], exported
   through the fence ([export_task ~fence]) from the root's running
   sandbox, one at a time per workstream. Each task read again inside the
   lock: its typed work changed since the comparison (another export of the
   same decision recorded it, a person), the decision is stale, and the
   next comparison decides. A task within its own backoff is left to it.
   One whose push waits from the mirror is exported all the same: the
   comparison decided its tip moved past the waiting head (K-5, model
   1.3: the export overwrites the pending ref). *)
let export_tasks t ~root items =
  let ctx = t.ctx in
  Eio.Mutex.use_ro (lock t root) @@ fun () ->
  match ctx.ws.code () with
  | None -> ()
  | Some c -> (
      match Result.map (List.filter (fun r -> not (Control_plane.is_visit r))) (ctx.sandboxes root) with
      | Ok (r :: _) when Control_plane.State.is_running r.state ->
          List.iter
            (fun ((decided : Task_view.t), h, n) ->
              match C.task ctx.ws.client ctx.ws.project decided.task.id with
              | Error _ -> ()
              | Ok v when v.task.hosted.work <> decided.task.hosted.work ->
                  ctx.ws.log
                    (Printf.sprintf "%s: not exported: its typed work changed since the comparison (the next one decides)" (Id.to_string v.task.id))
              | Ok v ->
                  if Handle.equal v.task.owner ctx.ws.me && task_due ctx v then begin
                    ctx.ws.log
                      (Printf.sprintf "%s: the typed rules export it at %s (the mark at turn %d)" (Id.to_string v.task.id) (Hosted.head_to_string h) n);
                    ignore (Code.fetch c);
                    export_task ~fence:(h, n) ctx c ~root ~sandbox:r.id v
                  end)
            items
      | _ -> ())

(* W-1 (80f2dfbq, B2b-2a): a task waiting at [head] in the mirror, the
   repository answering (the task rows decide it, the typed value the
   authority): that head pushed, if the mirror still keeps it (Code.push:
   its pending ref there, or ahead of it; otherwise Not_in_mirror, and W-3
   exports it again from its volume), under its root's lock; recorded as
   that head and the round its value names. No sandbox needed. The task is
   read again inside the lock, as [export_tasks] does: a pass decides its
   rows before its exports and acts on them after, and an export since may
   have recorded a later head, which keeps this one in the mirror
   (coalesce-04 on a5ee655). *)
let push_pending t (decided : Task_view.t) head =
  let ctx = t.ctx in
  match ctx.ws.code () with
  | None -> ()
  | Some c when due ctx -> (
      let idx = Workstreams.index ~me:ctx.ws.me (ctx.ws.views ()) in
      let root = Sandbox_rules.root_of idx decided.task.id in
      let head = Hosted.head_to_string head in
      let round = match decided.task.hosted.work with Waiting { round; _ } -> Option.map (fun (r : Hosted.round) -> (r :> int)) round | _ -> None in
      Eio.Mutex.use_ro (lock t root) @@ fun () ->
      match C.task ctx.ws.client ctx.ws.project decided.task.id with
      | Error _ -> ()
      | Ok v when v.task.hosted.work <> decided.task.hosted.work ->
          ctx.ws.log (Printf.sprintf "%s: not pushed at %s: its typed work changed since that was decided (the next pass decides)" (Id.to_string v.task.id) head)
      | Ok v -> (
          match Code.push c ~ref_:(Code.Task_branch.of_task v.task.id) ~head with
          | Ok (sha, n) ->
              reached ctx;
              record ctx c v ~root ~sha ~n ~round ~left_out:""
          | Error (Refused e) -> refused ctx v ~round (Refused_ours { error = e; tip = Some head })
          | Error (Rejected { head; error }) ->
              reached ctx;
              refused ctx v ~round (Rejected { error; head })
          | Error (Not_in_mirror { error; cause }) -> pending ctx c v ~stage:(Pending.Sandbox cause) ~error ~cause:`Task
          | Error (In_mirror { head; error; tried }) ->
              pending ctx c v ~stage:(Pending.Mirror { head; round }) ~error ~cause:(if tried then `Forge else `Not_tried)
          (* Only a receive answers them, never a push. *)
          | Error (Not_over_pending _ | There _) -> ()))
  | Some _ -> ()

(* The repository's backoff, for the task rows (W-4: a push waiting is
   not tried while it lasts). *)
let forge t = if due t.ctx then `Answering else `Waited_for

(* W-2's delay, as configured (push_retry's third: 20 minutes). *)
let notice_after t = let _, _, n = t.ctx.retry in n

(* xg1zbkm4: the refs the mirror holds work under, deleted by the invariant
   in exporter.mli: only once its head is in another ref of the mirror, or its
   task is cancelled or gone (a push that lands deletes its own, Code.push).
   Never a ref that may be the last copy of a live task's commits, whoever
   owns it now and whatever its work says (coalesce-e8 on f5545b9b; S1's
   rule), a refused push's included (fkdqv3ck). *)
let sweep_pending t =
  let ctx = t.ctx in
  match ctx.ws.code () with
  | None -> ()
  | Some c -> (
      match Code.held_refs c with
      | Error e -> ctx.ws.log ("pending refs not listed: " ^ Log_text.shown ~max:1000 e)
      | Ok refs ->
          let views = ctx.ws.views () in
          let idx = Workstreams.index ~me:ctx.ws.me views in
          (* A shortcut only, from the views, and for the pending ref only: our
             own task waiting, which W-1 pushes. A kept ref is judged by the
             invariant alone, whatever the value says: it may wait at one
             (Code.keeps). *)
          let waiting_ours id =
            match Id.Map.find_opt id views with
            | Some v -> Handle.equal v.task.owner ctx.ws.me && Task.status v.task <> Task.Cancelled && (match v.task.hosted.work with Waiting _ -> true | _ -> false)
            | None -> false
          in
          let refs = List.filter (fun (id, held, _) -> not (held = Code.Pending && waiting_ours id)) refs in
          let by_task = List.fold_left (fun m (id, held, head) -> Id.Map.update id (fun l -> Some ((held, head) :: Option.value l ~default:[])) m) Id.Map.empty refs in
          Id.Map.iter
            (fun id held ->
              Eio.Mutex.use_ro (lock t (Sandbox_rules.root_of idx id)) @@ fun () ->
              (* Read fresh under the root's lock, once for all its refs, and
                 only if one needs it. *)
              let ended =
                lazy
                  (match C.task ctx.ws.client ctx.ws.project id with
                  | Ok v when Task.status v.task = Task.Cancelled -> Some "its task is cancelled"
                  | Ok _ -> None
                  | Error (C.Api { status = 404; _ }) -> Some "its task is gone"
                  | Error _ -> None)
              in
              List.iter
                (fun (held, head) ->
                  let name = match held with Code.Pending -> "pending" | Kept -> "kept" in
                  let why =
                    match Code.held_elsewhere c id held ~head with
                    | Ok true -> Some "its head is in another ref of the mirror"
                    | Ok false | Error _ -> Lazy.force ended
                  in
                  match why with
                  | None -> ()
                  | Some why -> (
                      match Code.drop_held c id held ~head with
                      | Ok () -> ctx.ws.log (Printf.sprintf "%s: its %s ref at %s dropped: %s" (Id.to_string id) name head why)
                      | Error e -> ctx.ws.log (Printf.sprintf "%s: its %s ref at %s not dropped: %s" (Id.to_string id) name head (Log_text.shown ~max:1000 e))))
                held)
            by_task)

(* The export's own sayings (80f2dfbq, B2b-2a; cd446e07 §4), posted by the
   task rows before their told mark: [true] once posted.
   - W-2, a push waiting past the notice's delay: today's note, and once
     an outage the project-log message to the sponsor (in memory: a host
     restart may say it once more, coalesce-e8's point 4 on 7d680576).
   - R-2, the work lost (L1): in neither the mirror nor the forge, its
     volume gone. *)
let say t (v : Task_view.t) ~(pr : Host_needs.Pr_obs.t Host_needs.seen) (s : Host_needs.saying) =
  let ctx = t.ctx in
  let post body = errors ctx "note" (C.As_host.post ctx.ws.poster ctx.ws.project (Entry.Task v.task.id) Note body) <> None in
  let ref_ = (Code.Task_branch.of_task v.task.id :> string) in
  let short h = let h = Hosted.head_to_string h in String.sub h 0 (min 12 (String.length h)) in
  match (s, v.task.hosted.work) with
  (* Not kept by the mirror (made again, say): exported again from its
     sandbox (W-3), unless that is gone too and a merge can't tell whether
     it has the work, which nothing but a person ends (vysgc915). *)
  | Push_waiting h, Waiting { since; _ }
    when (match ctx.ws.code () with Some c -> Code.keeps c (Code.Task_branch.of_task v.task.id) ~head:(Hosted.head_to_string h) = Ok false | None -> false) ->
      let _, _, notice = ctx.retry in
      post
        (Printf.sprintf
           "**Push not done yet** for branch %s at %s, since %s (over %d minutes): the host's mirror no longer keeps the work. It is exported again from its sandbox, if that still has it.%s If neither the repository nor the sandbox has it, it has to be done again."
           ref_ (short h) (Timestamp.to_string since) (int_of_float (notice /. 60.))
           (match pr with
           | Seen (Merged { head = Some m; _ }) ->
               Printf.sprintf " Its pull request was merged at %s: whether that has the work at %s is not known here, so look for it there." (short m) (short h)
           | _ -> ""))
  | Push_waiting h, Waiting { since; _ } ->
      let _, cap, notice = ctx.retry in
      let error = Option.value (Hashtbl.find_opt ctx.last_error v.task.id) ~default:"(not known since the host's start: it is tried again)" in
      let posted =
        post
          (Printf.sprintf
             "**Push not done yet** for branch %s at %s, since %s (over %d minutes): the host's mirror keeps the work, and the repository could not be reached or did not take it. The host goes on trying (every %.0f minutes at most). The last error:\n\n%s\n\nTo fix: the repository, the network, or the credential in the host's git environment (ssh agent, credential helper). To try at once: restart the agent host."
             ref_ (short h) (Timestamp.to_string since) (int_of_float (notice /. 60.)) (cap /. 60.) (indented (bounded error)))
      in
      (match ctx.ws.code () with
      | Some c when posted && not ctx.outage_said ->
          ctx.outage_said <- true;
          ignore
            (errors ctx "message"
               (C.As_host.post ctx.ws.poster ctx.ws.project Entry.Project Message
                  (Printf.sprintf "%s**Pushes not done yet**, since %s: the host cannot push to %s (task %s first; each such task says so in a note). It goes on trying."
                     (match ctx.sponsor with Some h -> "@" ^ Handle.to_string h ^ " " | None -> "")
                     (Timestamp.to_string since) (Code.url c) (Id.to_string v.task.id))))
      | _ -> ());
      posted
  (* F-1: once per head (B4a), at the pass after its push. *)
  | Pushed h, At_forge _ -> (
      match ctx.ws.code () with
      | Some c ->
          let hs = Hosted.head_to_string h in
          let n = Code.ahead c ~head:hs in
          post
            (Printf.sprintf
               "The work is pushed: branch %s (%d commit%s over %s, head %s) in %s. To review it:\n\n    git fetch %s %s\n    git log -p %s..FETCH_HEAD"
               ref_ n (if n = 1 then "" else "s") (Code.branch c) (short h) (Code.url c) (Code.url c) ref_ (Code.branch c))
      | None -> false)
  (* F-3: the forge's branch moved by another. *)
  | Branch_moved h, At_forge a ->
      post
        (Printf.sprintf
           "**Branch moved** at the forge, not by a push this host recorded: %s is now at %s, not at %s, the head this host pushed. The work pushed is not what is there; nothing is merged from it until that is sorted out."
           ref_ (short h) (short a.head))
  (* F-4: gone, worded from the observed pull request. It is said on one
     read after the branch was seen gone, closed, none or merged without
     the work (a merge that has it ends the watch, never said here), or
     with no forge configured (03c21c6, coalesce-e8's point 1). *)
  | Branch_gone h, At_forge _ -> (
      let cannot_tell m =
        match ctx.ws.code () with
        | Some c -> Result.is_error (Code.within c ~head:(Hosted.head_to_string h) ~tip:(Hosted.head_to_string m))
        | None -> true
      in
      match pr with
      (* Merged at a commit the mirror lacks (vysgc915): no claim. Its
         volume is kept (SH-4), till a person ends it. *)
      | Seen (Merged { head = Some m; _ }) when cannot_tell m ->
          let root = Sandbox_rules.root_of (Workstreams.index ~me:ctx.ws.me (ctx.ws.views ())) v.task.id in
          post
            (Printf.sprintf
               "**Branch gone** at the forge: %s, pushed at %s, is no longer there. Its pull request was merged at %s, a commit this host does not have, so whether that has the work at %s is not known here. If its sandbox still has a volume, it is kept; once you have looked, `coalesce agent reset %s` lets it go."
               ref_ (short h) (short m) (short h) (Id.to_string root))
      (* Not known: never said so by F-4 (Host_needs waits); worded
         with no claim, should it be (coalesce-e8's nit 1 on 76a6188). *)
      | Not_asked | Not_known _ ->
          post
            (Printf.sprintf
               "**Branch gone** at the forge: %s, pushed at %s, is no longer there; whether it was merged is not known here."
               ref_ (short h))
      | Seen _ ->
          post
            (Printf.sprintf
               "**Branch deleted** at the forge: %s, pushed at %s, is gone; its work at %s was not merged. If that was not meant, ask for the work to be exported again."
               ref_ (short h) (short h)))
  (* SH-3, on the root: a dirty slot's volume gone outside the host. *)
  | Lost _, _ ->
      post
        "**Sandbox volume lost:** this workstream's volume was removed outside the agent host, with work not compared since its last turn. What was in it and not pushed is lost."
  | Unsettled_member _, _ ->
      post
        "**Work not settled here:** this task's branch, in a sandbox another principal's host runs, is not at what its value records. Its owner's host settles it at its next comparison."
  (* S2, on the root: a stray in its volume ([v] is the root). *)
  | Stray t, _ ->
      let root = Id.to_string v.task.id and br = (Code.Task_branch.of_task t :> string) in
      post
        (Printf.sprintf
           "**Stray branch:** this workstream's sandbox holds %s, a branch of task %s with commits not in its own sandbox (its pin) nor pushed: an agent or a person committed on it here. Task %s is judged and exported from its pin only, so those commits are not part of its work; they stay in this sandbox's volume, which is kept (not collected) while the branch is here. To end it: delete the branch inside this sandbox (`coalesce agent attach %s`, then `git branch -D %s`), after taking what you want of it; or reset this sandbox (`coalesce agent reset %s`), which discards its volume and everything in it."
           br (Id.to_string t) (Id.to_string t) root br root)
  | Strays_more, _ ->
      let root = Id.to_string v.task.id in
      post
        (Printf.sprintf
           "**Stray branches, and more:** this workstream's sandbox holds more stray branches (other tasks' branches with commits of their own) than are told one by one. Its volume is kept while they are here. `coalesce agent attach %s` shows them (`git branch`); delete them there, or reset this sandbox (`coalesce agent reset %s`)."
           root root)
  | Markless { slot; _ }, _ ->
      post
        (Printf.sprintf
           "**Start held:** a volume from before the agent host's records (%s's) may hold this task's work; it is judged once that volume is read or removed."
           (Id.to_string slot))
  | Work_lost h, _ ->
      post
        (Printf.sprintf
           "**Work lost** on branch %s at %s: it was waiting for its push, and is now in neither the host's mirror nor the repository, and its sandbox's volume is gone. Nothing of it is left to push. If you have it elsewhere, push it to %s yourself; to have the task's work taken from its branch again, lift the refusal."
           ref_ (short h) ref_)
  | _ -> false

(* F-2 (80f2dfbq, B3b; the task rows decide it): the task's pull request
   found or opened, at the head its typed value names, the change given to
   [on_change] (Pr_watch.record: the next pass reads it open). Once per
   (task, head) a run, under the root's lock; a failure already said at
   that head (its told mark [Pr_failed head], 80f2dfbq B4b) is logged, not
   said again (57hw6q1g's bounds). *)
let open_pr t (v : Task_view.t) ~head ~on_change =
  let ctx = t.ctx in
  match ctx.ws.code () with
  | None -> ()
  | Some c ->
      let key = (v.task.id, Hosted.head_to_string head) in
      if not (Hashtbl.mem ctx.pr_tried key) then begin
        Hashtbl.replace ctx.pr_tried key ();
        let ref_ = (Code.Task_branch.of_task v.task.id :> string) in
        let idx = Workstreams.index ~me:ctx.ws.me (ctx.ws.views ()) in
        Eio.Mutex.use_ro (lock t (Sandbox_rules.root_of idx v.task.id)) @@ fun () ->
        let said = Hosted.Told.mem (Pr_failed head) v.task.hosted.told in
        let on_failed () = ignore (errors ctx "pr_failed mark" (C.As_host.update_hosted ctx.ws.poster ctx.ws.project v.task.id [ Hosted.Add_told (Pr_failed head) ])) in
        pull_request ~quiet:said ~on_change ~on_failed ctx c v ~branch:ref_
      end
