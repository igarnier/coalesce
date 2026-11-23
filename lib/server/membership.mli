(** Membership changes that reach into a project's store (SPEC §1.3): a
    principal leaving a project (removed, made a viewer, disabled), its
    open tasks reassigned or kept; and the admin a project keeps. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1

(** The open tasks [h] owns in a store's current state. *)
val open_owned : Store.t -> Handle.t -> Id.t list

(** [h] leaves project [p] (SPEC §1.3: removed, made a viewer, disabled):
    its open tasks to [reassign_to] (else refused with Holds_tasks, unless
    [keep_tasks]), no longer a watcher or reviewer, its questions back to
    their askers, in one revision; that project's notifications dropped
    from its inbox. Checked first (a read-only project, a [reassign_to]
    that is not another member), so that disabling never stops half-way. *)
val leaving :
  Server_state.t -> Principal.t -> Registry.project -> Store.t -> ?reassign_to:Handle.t -> ?keep_tasks:bool -> Handle.t -> unit

val keeps_an_admin : Server_state.t -> Registry.project -> Handle.t -> bool
