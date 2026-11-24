(* Visits: sessions on others' tasks, a review or an answer (SPEC §10.4).
   What each owes, and its bounds: a turn that ends with it still owed
   gets one more prompt, then the host ends the visit (and says so); a
   question gets at most a few answer visits. The counts are in memory: a
   restart of the host gives a fresh allowance. *)

open Coalesce_core
open Coalesce_api
open V1

type verdict = { task : Id.t; round : int }
type reply = {
  task : Id.t;
  question : Entry.Key.t;  (** the question's entry in the task's log: its identity *)
  asker : Handle.t;
  others_asked : bool;  (** others are asked too: the question is not only this principal's to answer *)
}
type owed = Verdict of verdict | Reply of reply

let verdict_owed ~me (v : Task_view.t) =
  if Owed.awaiting_verdict ~me v then Some { task = v.task.id; round = v.task.round } else None

let reply_owed ~me (v : Task_view.t) : reply option =
  match v.task.waiting with
  | Some w when Owed.asked ~me v ->
      let others_asked = Handle.Set.exists (fun h -> not (Handle.equal h me)) (Task.waiting_for w) in
      Some { task = v.task.id; question = w.entry; asker = w.by; others_asked }
  | _ -> None

let owed ~me (kind : Sessions.kind) v =
  match kind with
  | Own -> None
  | Review -> Option.map (fun r -> Verdict r) (verdict_owed ~me v)
  | Answer -> Option.map (fun r -> Reply r) (reply_owed ~me v)

let task_of = function Verdict { task; _ } -> task | Reply { task; _ } -> task
let max_turns = 2
let max_starts = 3

(* What is owed, as a key: a question by its task and its entry (its asker
   is not part of what it is). *)
type key = K_verdict of Id.t * int | K_reply of Id.t * Entry.Key.t

type t = {
  turns : (key, int) Hashtbl.t;
  starts : (key, int) Hashtbl.t;
  given_up : (key, unit) Hashtbl.t;
  said : (key, int) Hashtbl.t;
}

let create () = { turns = Hashtbl.create 4; starts = Hashtbl.create 4; given_up = Hashtbl.create 4; said = Hashtbl.create 4 }
let max_said = 3

let key = function
  | Verdict { task; round } -> K_verdict (task, round)
  | Reply { task; question; _ } -> K_reply (task, question)

let count tbl k = Option.value (Hashtbl.find_opt tbl k) ~default:0
let given_up t o = Hashtbl.mem t.given_up (key o)

(* Sessions started for one thing owed, at most: an answer's per
   question, a verdict's per round. A session whose prompt fails ends
   uncounted as a turn (Runner's outcomes), so these starts are what
   bounds an agent whose prompts always fail (hyvyfy85). *)
let may_start t o = (not (given_up t o)) && count t.starts (key o) < max_starts

let started t o =
  let k = key o in
  Hashtbl.replace t.starts k (count t.starts k + 1)

let turn_ended t o =
  let k = key o in
  let n = count t.turns k + 1 in
  Hashtbl.replace t.turns k n;
  if n < max_turns then `Again else `Give_up

let gave_up t o = Hashtbl.replace t.given_up (key o) ()
let may_say t o = count t.said (key o) < max_said

let said t o =
  let k = key o in
  Hashtbl.replace t.said k (count t.said k + 1)
