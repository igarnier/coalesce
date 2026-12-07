(** Revisions turned into what follows from them (SPEC §9.3):
    notifications for the project's members, events for the live streams,
    and the project's cursor, in that order (notifications first, cursor
    second). Every write path calls {!process}; on startup, {!catch_up}
    delivers what was made while the server was down. *)

open Coalesce_store

(** The revisions of a project, in order; then the [task_ready]
    notifications its state now contradicts retired (§6.3). *)
val process : Server_state.t -> Registry.project -> Store.revision list -> unit

(** Projects that stop the server's start, each with what is wrong with it
    ({!Coalesce_store.Store.problem_of_exn}); 4sh91ayx, Ilias's choice. *)
exception Broken of (string * string) list

(** On startup, first: every project's store opened, so that nothing is
    published by a start that stops. {!Broken} with all those that cannot
    be. *)
val open_stores : Server_state.t -> unit

(** On startup, then: the revisions after the project's cursor processed. A
    cursor the store cannot start from is restarted from the head, said on
    stderr. {!Broken} if git fails otherwise: the cursor stays, and the next
    start goes on from it. *)
val catch_up : Server_state.t -> Registry.project -> unit

(** What other writers committed to a project's store (or every
    project's), processed. *)
val sync_project : Server_state.t -> Registry.project -> unit

val sync_all : Server_state.t -> unit
