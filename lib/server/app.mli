(** API v1's entry (SPEC §9.2): a request authenticated once, then handed
    to the module of its resource; writes to a project made idempotent by
    their key; whatever a handler raises turned into an answer. *)

open Coalesce_core
open Coalesce_format
open Coalesce_store

type t = Server_state.t

val server_version : string

(** The state, the projects' stores all opened, then caught up
    ({!Publish.open_stores}, {!Publish.catch_up}; {!Publish.Broken} stops
    it). *)
val create :
  ?session_ttl:float ->
  ?secure_cookies:bool ->
  ?write_limits:Write_limits.t ->
  sizes:Sizes.t ->
  dd:Datadir.t ->
  registry:Registry.t ->
  init_store:(principals:Store.principals -> git_dir:string -> Project_file.t -> actor:Handle.t -> Store.t) ->
  open_store:(principals:Store.principals -> git_dir:string -> branch:string -> Store.t) ->
  timeout:(float -> (unit -> unit) -> unit) ->
  unit ->
  t

(** One request, its answer: a pure function over the state (plus git and
    file IO). *)
val handle : t -> Api_http.request -> Api_http.response

(** What other writers committed to every project's store, processed
    ({!Publish.sync_all}). *)
val sync_all : t -> unit
