(* Per-principal inboxes (SPEC §6.3, §9.3): unread notifications, kept until
   acknowledged, persisted in inbox/<handle>.json. Adding is idempotent by
   notification id, so reprocessing a revision after a crash is harmless. *)

open Coalesce_core
open Coalesce_api
open V1

type t = {
  dd : Datadir.t;
  mutable inboxes : Notification.t list Handle.Map.t;  (** oldest first *)
  changed : Eio.Condition.t;
}

let v dd = { dd; inboxes = Handle.Map.empty; changed = Eio.Condition.create () }
let changed t = t.changed

let load t h =
  match Handle.Map.find_opt h t.inboxes with
  | Some l -> l
  | None ->
      let l =
        match Datadir.read_file (Datadir.inbox_file t.dd h) with
        | None -> []
        | Some s -> (
            match J.decode (J.get_list Notification.of_json) s with
            | Ok l -> l
            | Error e -> failwith (Printf.sprintf "%s: %s" (Datadir.inbox_file t.dd h) e))
      in
      t.inboxes <- Handle.Map.add h l t.inboxes;
      l

let save t h l =
  t.inboxes <- Handle.Map.add h l t.inboxes;
  Datadir.atomic_write (Datadir.inbox_file t.dd h)
    (J.to_pretty_string (J.list Notification.to_json l) ^ "\n")

(** Deliver notifications: [(recipient, notification)] pairs. *)
let deliver t pairs =
  let by_recipient =
    List.fold_left
      (fun m (h, n) ->
        Handle.Map.update h (fun l -> Some (n :: Option.value l ~default:[])) m)
      Handle.Map.empty pairs
  in
  Handle.Map.iter
    (fun h ns ->
      let current = load t h in
      let fresh =
        List.filter
          (fun (n : Notification.t) -> not (List.exists (fun (m : Notification.t) -> m.id = n.id) current))
          (List.rev ns)
      in
      if fresh <> [] then save t h (current @ fresh))
    by_recipient;
  if pairs <> [] then Eio.Condition.broadcast t.changed

(** Drop the [task_ready] notifications of [project] in [h]'s inbox whose
    task is no longer ready ([ready] says which are), e.g. done, cancelled,
    started or blocked again since (SPEC §6.3). Returns how many. *)
let retire_stale t ~project ~ready h =
  let l = load t h in
  let stale (n : Notification.t) =
    n.project = project && n.kind = Known Task_ready
    && match Option.bind (List.assoc_opt "task" n.fields) (fun s -> Result.to_option (Id.of_string s)) with
       | Some id -> not (ready id)
       | None -> false
  in
  let keep = List.filter (fun n -> not (stale n)) l in
  let removed = List.length l - List.length keep in
  if removed > 0 then save t h keep;
  removed

(** Drop [h]'s notifications of [project]: it left it (SPEC §1.3). *)
let forget_project t ~project h =
  let l = load t h in
  let keep = List.filter (fun (n : Notification.t) -> n.project <> project) l in
  if List.length keep <> List.length l then save t h keep

let list ?project t h =
  let l = load t h in
  match project with None -> l | Some p -> List.filter (fun (n : Notification.t) -> n.project = p) l

(** Acknowledge (and delete) notifications. Returns how many were removed. *)
let ack t h which =
  let l = load t h in
  let keep =
    match which with
    | `All -> []
    | `Ids ids -> List.filter (fun (n : Notification.t) -> not (List.mem n.id ids)) l
  in
  let removed = List.length l - List.length keep in
  if removed > 0 then save t h keep;
  removed
