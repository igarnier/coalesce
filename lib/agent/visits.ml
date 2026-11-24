(* Visits: sessions on others' tasks, a review or an answer (SPEC §10.4).
   What each owes, and its bounds: a turn that ends with it still owed
   gets one more prompt, then the host ends the visit (and says so); a
   question gets at most a few answer visits. The counts are in memory: a
   restart of the host gives a fresh allowance. *)

open Coalesce_core
open Coalesce_api
open V1

type owed =
  | Verdict of { task : Id.t; round : int }
  | Reply of { task : Id.t; since : Timestamp.t; asker : Handle.t }

let owed ~me (kind : Sessions.kind) (v : Task_view.t) =
  match kind with
  | Own -> None
  | Review -> if Owed.awaiting_verdict ~me v then Some (Verdict { task = v.task.id; round = v.task.round }) else None
  | Answer -> (
      match v.task.waiting with
      | Some w when Owed.asked ~me v -> Some (Reply { task = v.task.id; since = w.since; asker = w.by })
      | _ -> None)

let task_of = function Verdict { task; _ } | Reply { task; _ } -> task
let max_turns = 2
let max_starts = 3

type t = { turns : (string, int) Hashtbl.t; starts : (string, int) Hashtbl.t; given_up : (string, unit) Hashtbl.t }

let create () = { turns = Hashtbl.create 4; starts = Hashtbl.create 4; given_up = Hashtbl.create 4 }

let key = function
  | Verdict { task; round } -> Printf.sprintf "verdict:%s:%d" (Id.to_string task) round
  | Reply { task; since; _ } -> Printf.sprintf "reply:%s:%s" (Id.to_string task) (Timestamp.to_string since)

let count tbl k = Option.value (Hashtbl.find_opt tbl k) ~default:0
let given_up t o = Hashtbl.mem t.given_up (key o)

let may_start t o =
  (not (given_up t o)) && match o with Verdict _ -> true | Reply _ -> count t.starts (key o) < max_starts

let started t o =
  let k = key o in
  Hashtbl.replace t.starts k (count t.starts k + 1)

let turn_ended t o =
  let k = key o in
  let n = count t.turns k + 1 in
  Hashtbl.replace t.turns k n;
  if n < max_turns then `Again else `Give_up

let gave_up t o = Hashtbl.replace t.given_up (key o) ()
