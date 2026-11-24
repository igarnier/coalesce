(* The end of a visit (SPEC §10.4, Reviews; Questions on others' tasks),
   over the bounds it owns (Visits): a turn that ended with what it owes
   still owed gets one more prompt, then the host ends it and says so,
   within the posts it allows itself. Reviews and answers start only while
   these bounds allow it. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type t = { base : Host_ctx.t; visits : Visits.t }

let create base = { base; visits = Visits.create () }
let may_start t o = Visits.may_start t.visits o
let started t o = Visits.started t.visits o
let given_up t o = Visits.given_up t.visits o

(* The host says a visit ended without what it owed: an answer turned back
   to its asker by a message (one of those asked replying passes the turn:
   the asker is told, and it no longer waits on this agent); a review, a
   note. Whether the post succeeded: only then is it given up for good. *)
let say_given_up ?(local = false) t (o : Visits.owed) =
  let me = Handle.to_string t.base.me in
  (* Bounded by the host itself (Visits.max_said): said enough, it is
     handled (logged), whatever the turn does after. *)
  if not (Visits.may_say t.visits o) then begin
    t.base.log (Printf.sprintf "%s: already said %d times, not again" (Id.to_string (Visits.task_of o)) Visits.max_said);
    Visits.gave_up t.visits o;
    true
  end
  else
  let posted =
    match o with
    | Reply { task; asker; others_asked; _ } ->
        let why =
          (* [local]: a host without sandboxes, which does not answer in
             someone's checkout. *)
          if local then "answers questions on others' tasks only in a sandbox, which this host does not run"
          else "could not answer this question"
        in
        if others_asked then
          (* Others are asked too (Ilias on 7rda5b1p): a note, which leaves
             the question waiting on them (a message from one asked would
             pass the turn back to the asker, taking it from them). *)
          Host_ctx.errors t.base "note"
            (C.As_host.post t.base.poster t.base.project (Entry.Task task) Note
               (Printf.sprintf "%s %s; the question stays with the others it was asked of." me why))
        else
          Host_ctx.errors t.base "turn the question back"
            (C.As_host.post t.base.poster t.base.project (Entry.Task task) Message
               (Printf.sprintf "%s %s: the question is back with you, @%s." me why
                  (Handle.to_string asker)))
    | Verdict { task; _ } ->
        let why =
          if local then "it reviews only in a sandbox, which its host does not run"
          else "its review session ended without one"
        in
        Host_ctx.errors t.base "note"
          (C.As_host.post t.base.poster t.base.project (Entry.Task task) Note
             (Printf.sprintf "**No verdict** from %s this round: %s. It is asked again next round." me why))
  in
  match posted with
  | Some _ ->
      Visits.said t.visits o;
      Visits.gave_up t.visits o;
      t.base.log (Printf.sprintf "%s: the visit ended without what it owed, said" (Id.to_string (Visits.task_of o)));
      true
  | None -> false

(* A visit's turn ended with [o] still owed: one more prompt, or the end
   (said; if saying it failed, not given up: looked at again later).
   [true] to end the session. *)
let unfinished t (v : Task_view.t) (o : Visits.owed) =
  match Visits.turn_ended t.visits o with
  | `Again ->
      `Prompt
        (Shown.literal
        @@ match o with
        | Verdict _ ->
            "Your verdict on " ^ Id.to_string v.task.id
            ^ " is still owed: give it with the review tool (approve, or request changes saying what and why), then end your turn."
        | Reply _ ->
            "The question on " ^ Id.to_string v.task.id
            ^ " still waits on you: answer it with the post tool (a message on the task), then end your turn.")
  | `Give_up ->
      (* A verdict given up: a question asked of it there has no review to
         cover it any more: turned back too. *)
      if say_given_up t o then (
        match (o, Visits.reply_owed ~me:t.base.me v) with
        | Verdict _, Some r when not (Visits.given_up t.visits (Reply r)) -> ignore (say_given_up t (Reply r))
        | _ -> ());
      `End

(* A review waiting for its round's push (e576j2md): said once a round,
   by whichever reviewer's host first sees it due; found said in the
   task's log (a message marked as a host's, naming the round: no agent
   can write one), so neither another reviewer nor a restart says it
   again. To the owner's
   sponsor: the owner is an agent whose host should push; if that host is
   down, or pushes nothing, its sponsor is who can act. *)
let push_awaited_marker round = Printf.sprintf "**Waiting for the push** (round %d)" round

let say_push_awaited t (v : Task_view.t) =
  let task = v.task.id and round = v.task.round in
  let marker = push_awaited_marker round in
  match Host_ctx.errors t.base "log" (C.entries t.base.client t.base.project (Entry.Task task)) with
  | None -> false
  | Some entries ->
      if
        List.exists
          (fun (e : Entry.t) -> e.via_host && String.starts_with ~prefix:marker e.body)
          entries
      then true
      else
        let owner = v.task.owner in
        let sponsor =
          match Host_ctx.errors t.base "principals" (C.principals t.base.client) with
          | Some ps -> Option.bind (List.find_opt (fun (p : Principal.t) -> Handle.equal p.handle owner) ps) (fun p -> p.sponsor)
          | None -> None
        in
        let who = Handle.to_string (Option.value sponsor ~default:owner) in
        let id = Id.to_string task in
        Option.is_some
          (Host_ctx.errors t.base "note"
             (C.As_host.post t.base.poster t.base.project (Entry.Task task) Message
                (Printf.sprintf
                   "%s: its reviewers review this task once this round's work is pushed (branch \
                    coalesce/%s), and it has not been. The push is %s's agent host's to make. If that host is down, or runs no \
                    sandboxes, nothing will push it: restart the host, or withdraw the task and submit it \
                    again. @%s: the review starts as soon as the push arrives."
                   marker id (Handle.to_string owner) who)))
