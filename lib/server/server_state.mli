(** The server's state (SPEC §9): the data directory and registry, the
    projects' stores, the notifier and live streams, web sessions, and
    what writes keep (idempotency, leases). Built by {!create}; the
    projects' stores are opened by {!Publish.catch_up}.

    The record is public for now: as the resource modules move out of
    App, it narrows (the stores behind one lookup, each sub-state reached
    through its own module). *)

open Coalesce_core
open Coalesce_format
open Coalesce_store
open Coalesce_api
open V1

type t = {
  dd : Datadir.t;
  registry : Registry.t;
  notifier : Notifier.t;
  live : Live_hub.t;  (** events for the SSE streams (Live_endpoint) *)
  sessions : Sessions.t;  (** web sessions (§1.2) *)
  login_limiter : Sessions.Limiter.t;
  secure_cookies : bool;  (** always mark the session cookie [Secure] *)
  stores : Stores.t;  (** the projects' open stores *)
  init_store : principals:Store.principals -> git_dir:string -> Project_file.t -> actor:Handle.t -> Store.t;
  open_store : principals:Store.principals -> git_dir:string -> branch:string -> Store.t;
  timeout : float -> (unit -> unit) -> unit;
      (** [timeout secs f] runs [f], cancelling it after [secs] seconds *)
  idempotency : Api_http.response Idempotency.t;  (** responses to writes by key (§9.2) *)
  leases : Lease.t;  (** agent hosts' leases on their principals (§9.2) *)
}

val create :
  ?session_ttl:float ->
  ?secure_cookies:bool ->
  dd:Datadir.t ->
  registry:Registry.t ->
  init_store:(principals:Store.principals -> git_dir:string -> Project_file.t -> actor:Handle.t -> Store.t) ->
  open_store:(principals:Store.principals -> git_dir:string -> branch:string -> Store.t) ->
  timeout:(float -> (unit -> unit) -> unit) ->
  unit ->
  t

(** The context of an operation by [caller] on [project] (Op.ctx): one
    place for its clock and its membership test. *)
val op_ctx : t -> Principal.t -> Registry.project -> Op.ctx
