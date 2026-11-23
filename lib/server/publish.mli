(** Revisions turned into what follows from them (SPEC §9.3):
    notifications for the project's members, events for the live streams,
    and the project's cursor, in that order (notifications first, cursor
    second). Every write path calls {!process}; on startup, {!catch_up}
    delivers what was made while the server was down. *)

open Coalesce_store

(** The revisions of a project, in order; then the [task_ready]
    notifications its state now contradicts retired (§6.3). *)
val process : Server_state.t -> Registry.project -> Store.revision list -> unit

(** On startup: the project's store opened, and the revisions after its
    cursor processed. *)
val catch_up : Server_state.t -> Registry.project -> unit

(** What other writers committed to a project's store (or every
    project's), processed. *)
val sync_project : Server_state.t -> Registry.project -> unit

val sync_all : Server_state.t -> unit
