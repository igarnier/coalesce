(** The tasks of a project in API v1 (SPEC §9.2): their views (a task, the
    list, its context, its timeline), their changes (create, edit, delete,
    dependencies, actions), and the log of entries and artifacts on a task
    or the project. *)

open Coalesce_core
open Coalesce_api
open V1

(** [tasks/…] of project [pid]: reads need its viewer role, changes its
    member role (reviewers: its admins). *)
val handle : Server_state.t -> Api_http.request -> Caller.t -> string -> string list -> Api_http.response

(** A write's result as the request's fault (7qc1qcd7): it breaks I1's
    field rules ([Invariants.Malformed]) on [task], and only on fields the
    request [supplied]: a [400] naming the field. [None] otherwise (a
    field the request did not touch keeps the answer it had). *)
val request_fault :
  task:Id.t -> supplied:(string -> bool) -> ('a, Coalesce_store.Store.error) result -> Api_error.t option

(** A log route ([log/…], or [tasks/<id>/log/…]): the target's prefix and
    the rest. *)
val split_log_route : string list -> (string list * string list) option

(** The entries and artifacts of a task or of the project. *)
val handle_log :
  Server_state.t -> Api_http.request -> Caller.t -> string -> string list -> string list -> Api_http.response
