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
  match Stores.find t.stores project.id with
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
               let n = Notification.of_event ~project:project.id ~revision:(r.commit :> string) ~at ~index e in
               Handle.Set.elements e.recipients
               |> List.filter (Registry.is_member t.registry project)
               |> List.map (fun h -> (h, n)))
             r.events)
      in
      Notifier.deliver t.notifier pairs;
      Live_hub.publish t.live (Live_hub.revision_event ~project:project.id r);
      List.iter (fun (h, n) -> Live_hub.publish t.live (Live_hub.Notification (h, n))) pairs;
      Datadir.atomic_write (Datadir.cursor_file t.dd project.id) ((r.commit :> string) ^ "\n"))
    revs;
  if revs <> [] then retire_stale t project

type broken = Not_opened of (string * string) list | Not_caught_up of { project : string; cursor : string; problem : string }

exception Broken of broken

let open_stores t =
  let broken =
    List.filter_map
      (fun (project : Registry.project) ->
        match
          t.open_store ~principals:(Registry.store_principals t.registry project.id) ~git_dir:(Datadir.store_dir t.dd project.id) ~branch:project.branch
        with
        | store ->
            Stores.add t.stores project.id store;
            None
        | exception e -> (
            match Store.problem_of_exn e with
            | Some problem -> Some (project.id, problem)
            | None -> raise e))
      t.registry.projects
  in
  if broken <> [] then raise (Broken (Not_opened broken))

let catch_up_store t (project : Registry.project) store =
  let head = (Store.snapshot store).commit in
  let restart why =
    prerr_endline
      (Printf.sprintf
         "coalesce: %s: %s: restarted from the head; notifications for revisions since the last published one may have \
          been skipped"
         project.id why);
    Datadir.atomic_write (Datadir.cursor_file t.dd project.id) ((head :> string) ^ "\n")
  in
  match Option.map String.trim (Datadir.read_file (Datadir.cursor_file t.dd project.id)) with
  | Some c when c = (head :> string) -> retire_stale t project
  | Some c -> (
      (* The file's content checked as an oid before git sees it
         (rgt4g15b): one that is not is a damaged cursor, said, and
         started again from the head. *)
      match Coalesce_store.Git.oid c with
      | Some from -> (
          (* Nor does one that the store cannot start from stop the server:
             broken while it ran, the store has its cursor at the broken
             revision, and is repaired by a later one (4sh91ayx). *)
          match Store.events_since store ~from with
          | Ok revs -> process t project revs
          | Error e -> restart (Printf.sprintf "the publication cursor cannot be started from (%S)" e))
      | None -> restart "the publication cursor is not an object id")
  | None -> Datadir.atomic_write (Datadir.cursor_file t.dd project.id) ((head :> string) ^ "\n")

let catch_up t (project : Registry.project) =
  match Stores.find t.stores project.id with
  | None -> ()
  | Some store -> (
      try catch_up_store t project store
      with e -> (
        match Store.problem_of_exn e with
        | Some problem -> raise (Broken (Not_caught_up { project = project.id; cursor = Datadir.cursor_file t.dd project.id; problem }))
        | None -> raise e))

let sync_project t (project : Registry.project) =
  match Stores.find t.stores project.id with
  | Some store -> process t project (Store.sync store)
  | None -> ()

let sync_all t = List.iter (sync_project t) t.registry.projects

