(** A project in API v1 (SPEC §9.2): its information and settings, its
    members; its tasks and log are {!Tasks_api}'s, dispatched from here. *)

open Coalesce_api
open V1

(** [projects/<pid>/…]. *)
val handle : Server_state.t -> Api_http.request -> Principal.t -> string -> string list -> Api_http.response

(** [projects]: GET those the caller is in, POST a new one (server
    admins). *)
val handle_collection : Server_state.t -> Api_http.request -> Principal.t -> Api_http.response
