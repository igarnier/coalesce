(* Waiting: what waits for a task's session (SPEC §10.4): feedback for its agent
   (review feedback, a failed push, a merge conflict, a moved head), and
   the sessions of an earlier run waiting for their agent to be reachable.
   Kept here, read and taken through these functions only. *)

open Coalesce_core
open Coalesce_api
open V1

type t = { waiting : (Id.t, Shown.t) Hashtbl.t; pending : (Id.t, Task_view.t) Hashtbl.t }

let create () = { waiting = Hashtbl.create 4; pending = Hashtbl.create 4 }

let add t task text =
  Hashtbl.replace t.waiting task
    (match Hashtbl.find_opt t.waiting task with Some earlier -> Shown.concat (Shown.literal "\n\n") [ earlier; text ] | None -> text)

let take t task =
  let text = Hashtbl.find_opt t.waiting task in
  Hashtbl.remove t.waiting task;
  text

let waiting t = Hashtbl.fold (fun task _ acc -> task :: acc) t.waiting []
let want_resume t (v : Task_view.t) = Hashtbl.replace t.pending v.task.id v

let take_resumes t =
  let l = Hashtbl.fold (fun task v acc -> (task, v) :: acc) t.pending [] in
  Hashtbl.reset t.pending;
  l
