(** The tasks of a project in API v1 (SPEC §9.2): their views (a task, the
    list, its context, its timeline), their changes (create, edit, delete,
    dependencies, actions), and the log of entries and artifacts on a task
    or the project. *)

open Coalesce_core
open Coalesce_api
open V1

(** [tasks/…] of project [pid]: reads need its viewer role, changes its
    member role (reviewers: its admins). *)
val handle : Server_state.t -> Api_http.request -> Principal.t -> string -> string list -> Api_http.response

(** A log route ([log/…], or [tasks/<id>/log/…]): the target's prefix and
    the rest. *)
val split_log_route : string list -> (string list * string list) option

(** The entries and artifacts of a task or of the project. *)
val handle_log :
  Server_state.t -> Api_http.request -> Principal.t -> string -> string list -> string list -> Api_http.response
