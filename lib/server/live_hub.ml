(* Live updates (SPEC §6.3): the events published to the SSE streams of
   GET /api/v1/events. A bounded ring of recent events with sequence numbers,
   plus a condition broadcast on every publish. Streams keep their own
   cursor and filter the events for their caller; the hub knows nothing
   about them, so a stream that goes away leaves nothing behind. A stream
   that falls more than [capacity] events behind is told so ([`Lost]) and
   ends; its client reconnects and starts over. *)

open Coalesce_core
open Coalesce_api

type event =
  | Revision of V1.Live.revision
  | Notification of Handle.t * V1.Notification.t  (** recipient, notification *)

type t = {
  ring : event option array;
  mutable next : int;  (** sequence number of the next event *)
  changed : Eio.Condition.t;
  mutable streams : int;  (** open streams, for monitoring and tests *)
}

let capacity = 1024
let v () = { ring = Array.make capacity None; next = 0; changed = Eio.Condition.create (); streams = 0 }

(** The sequence number a new stream starts reading from. *)
let cursor t = t.next

let publish t e =
  t.ring.(t.next mod capacity) <- Some e;
  t.next <- t.next + 1;
  Eio.Condition.broadcast t.changed

(** Events from sequence number [from] on, and the next cursor. *)
let read t ~from =
  if from < t.next - capacity then `Lost
  else
    let rec collect i acc =
      if i < from then acc else collect (i - 1) (Option.get t.ring.(i mod capacity) :: acc)
    in
    `Events (collect (t.next - 1) [], t.next)

(** Wait until an event after [from] exists. The server runs in one domain,
    so nothing can be published between the check and the wait. *)
let await t ~from = while t.next <= from do Eio.Condition.await_no_mutex t.changed done

(** The revision event of a store revision. *)
let revision_event ~project (r : Coalesce_store.Store.revision) =
  let tasks, project_changed =
    List.fold_left
      (fun (tasks, proj) path ->
        match Coalesce_format.Layout.classify path with
        | Task_file id | Entry (Task id, _) | Artifact (Task id, _) -> (Id.Set.add id tasks, proj)
        | Project_file | Entry (Project, _) | Artifact (Project, _) -> (tasks, true)
        | Unknown -> (tasks, proj))
      (Id.Set.empty, false) r.paths
  in
  Revision { project; revision = (r.commit :> string); actor = r.actor; op = r.op; tasks = Id.Set.elements tasks; project_changed }

(* Open streams, for monitoring and tests. *)
let stream_opened t = t.streams <- t.streams + 1
let stream_closed t = t.streams <- t.streams - 1
let streams t = t.streams
