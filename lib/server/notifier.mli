(** Per-principal inboxes (SPEC §6.3, §9.3): unread notifications, kept
    until acknowledged, persisted in [inbox/<handle>.json]. Adding is
    idempotent by notification id, so reprocessing a revision after a
    crash is harmless. *)

open Coalesce_core
open Coalesce_api
open V1

type t

val v : Datadir.t -> t

(** Broadcast whenever an inbox gains or loses notifications: what a long
    poll waits on. *)
val changed : t -> Eio.Condition.t

(** Deliver notifications: [(recipient, notification)] pairs. *)
val deliver : t -> (Handle.t * Notification.t) list -> unit

(** [h]'s notifications, oldest first; of [project] only, if given. *)
val list : ?project:string -> t -> Handle.t -> Notification.t list

(** Acknowledge (and delete) notifications. Returns how many were removed. *)
val ack : t -> Handle.t -> [ `All | `Ids of string list ] -> int

(** Drop the [task_ready] notifications of [project] in [h]'s inbox whose
    task is no longer ready ([ready] says which are), e.g. done, cancelled,
    started or blocked again since (SPEC §6.3). Returns how many. *)
val retire_stale : t -> project:string -> ready:(Id.t -> bool) -> Handle.t -> int

(** Drop [h]'s notifications of [project]: it left it (SPEC §1.3). *)
val forget_project : t -> project:string -> Handle.t -> unit
