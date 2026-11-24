(** Whether a task's round is to be pushed by a host (e576j2md, SPEC §10.4,
    Reviews): its project has a repository and its owner is an agent
    principal (only an agent's host exports). A person's task, or one in a
    project without code, is never pushed: an agent reviews it without
    waiting for a branch.

    Kept from the server and refreshed by the reconciler's passes; until
    the first refresh succeeds, and for an owner it does not know, a push
    is expected (the conservative answer: no review without the branch). *)

open Coalesce_api
open V1

type t

val create : Coalesce_client.Client.t -> project:string -> t

(** Read the project's repository and the principals again; on an error,
    what was known is kept. *)
val refresh : t -> unit

val expects : t -> Task_view.t -> bool

(** For tests: from the two facts. *)
val of_facts : repository:bool -> people:Coalesce_core.Handle.t list -> t
