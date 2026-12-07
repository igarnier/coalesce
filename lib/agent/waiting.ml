(* Waiting: what waits for a task's session (SPEC §10.4): feedback for its agent
   (review feedback, a failed push, a merge conflict, a moved head), and
   the sessions of an earlier run waiting for their agent to be reachable.
   Kept here, read and taken through these functions only. *)

open Coalesce_core

(* [pending]: ids, never a view kept with them, which the board may have
   left behind by the time the session is resumed (17sz80q9). *)
type t = { waiting : (Id.t, Shown.t) Hashtbl.t; pending : (Id.t, unit) Hashtbl.t; unreachable : (Id.t, unit) Hashtbl.t }

let create () = { waiting = Hashtbl.create 4; pending = Hashtbl.create 4; unreachable = Hashtbl.create 4 }

let add t task text =
  Hashtbl.replace t.waiting task
    (match Hashtbl.find_opt t.waiting task with Some earlier -> Shown.concat (Shown.literal "\n\n") [ earlier; text ] | None -> text)

let take t task =
  let text = Hashtbl.find_opt t.waiting task in
  Hashtbl.remove t.waiting task;
  text

let put_back t task text =
  let since = take t task in
  add t task text;
  Option.iter (add t task) since

let waiting t = Hashtbl.fold (fun task _ acc -> task :: acc) t.waiting []
let want_resume t task = Hashtbl.replace t.pending task ()

let resume_wanted t task = Hashtbl.mem t.pending task

let take_resumes t =
  let l = Hashtbl.fold (fun task () acc -> task :: acc) t.pending [] in
  Hashtbl.reset t.pending;
  l

let unreachable t task =
  let first = not (Hashtbl.mem t.unreachable task) in
  Hashtbl.replace t.unreachable task ();
  first

let reached t task = Hashtbl.remove t.unreachable task
