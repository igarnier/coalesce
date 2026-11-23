(* Revisions turned into what follows from them (SPEC §9.3): notifications
   for the project's members, events for the live streams, and the
   project's cursor, in that order (notifications first, cursor second).
   Every write path calls it; on startup, catch_up delivers what was made
   while the server was down. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1
open Server_state

(* Retire the task_ready notifications that the current state of the
   project contradicts (§6.3), from its members' inboxes. *)
let retire_stale t (project : Registry.project) =
  match Hashtbl.find_opt t.stores project.id with
  | None -> ()
  | Some store ->
      let st = (Store.snapshot store).state in
      let ready id = State.mem st id && State.readiness st id = Some State.Readiness.Ready in
      let removed =
        Handle.Map.fold
          (fun h _ n ->
            if Registry.is_member t.registry project h then n + Notifier.retire_stale t.notifier ~project:project.id ~ready h
            else n)
          t.registry.principals 0
      in
      if removed > 0 then Eio.Condition.broadcast (Notifier.changed t.notifier)

(* Each revision of [project], in order: its notifications to the
   members it concerns, its events to the live streams, then the cursor
   (§9.3: notifications first, cursor second). *)
let process t (project : Registry.project) (revs : Store.revision list) =
  List.iter
    (fun (r : Store.revision) ->
      let at = Store.now () in
      let pairs =
        List.concat
          (List.mapi
             (fun index (e : Event.t) ->
               let n = Notification.of_event ~project:project.id ~revision:r.commit ~at ~index e in
               Handle.Set.elements e.recipients
               |> List.filter (Registry.is_member t.registry project)
               |> List.map (fun h -> (h, n)))
             r.events)
      in
      Notifier.deliver t.notifier pairs;
      Live_hub.publish t.live (Live_hub.revision_event ~project:project.id r);
      List.iter (fun (h, n) -> Live_hub.publish t.live (Live_hub.Notification (h, n))) pairs;
      Datadir.atomic_write (Datadir.cursor_file t.dd project.id) (r.commit ^ "\n"))
    revs;
  if revs <> [] then retire_stale t project

(** On startup: open the store and deliver the notifications of revisions
    made while the server was down. *)
let catch_up t (project : Registry.project) =
  let store = t.open_store ~principals:(Registry.store_principals t.registry project.id) ~git_dir:(Datadir.store_dir t.dd project.id) ~branch:project.branch in
  Hashtbl.replace t.stores project.id store;
  let head = (Store.snapshot store).commit in
  match Datadir.read_file (Datadir.cursor_file t.dd project.id) with
  | Some c when String.trim c <> head -> process t project (Store.events_since store ~from:(String.trim c))
  | Some _ -> retire_stale t project
  | None -> Datadir.atomic_write (Datadir.cursor_file t.dd project.id) (head ^ "\n")

let sync_project t (project : Registry.project) =
  match Hashtbl.find_opt t.stores project.id with
  | Some store -> process t project (Store.sync store)
  | None -> ()

let sync_all t = List.iter (sync_project t) t.registry.projects

