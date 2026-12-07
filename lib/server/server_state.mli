(** The server's state (SPEC §9): the data directory and registry, the
    projects' stores, the notifier and live streams, web sessions, and
    what writes keep (idempotency, leases). Built by {!create}; the
    projects' stores are opened by {!Publish.open_stores}.

    Each field is a module's own state, reached through that module's
    functions (Stores, Lease, Sessions, Live_hub, Notifier, Idempotency
    are abstract); the record holds them because several modules share
    them, as follows (7msznjhn):

    | Field | Used by |
    |---|---|
    | dd | Project_api (a new project's directory), Publish (cursors) |
    | registry | almost every route: who is who, roles, projects |
    | notifier | Publish (delivers), Inbox_api, Live_endpoint, Membership |
    | live | Publish (publishes), Live_endpoint (streams) |
    | sessions | Auth, Web_session, Principals_api (ended when a principal leaves) |
    | stores | Auth, Project_api, Publish, Principals_api, Live_endpoint |
    | leases | Principals_api (take, release, presence), Inbox_api (a long poll renews) |
    | login_limiter, secure_cookies | Web_session only |
    | init_store / open_store | Project_api / Publish only (how stores are made: the server's, or a test's) |
    | timeout | Inbox_api only (the long poll) |
    | idempotency | App only (before routing) |
    | write_limits | Auth (a write to a project, by an agent), Tasks_api (tasks created, artifact bytes) |
    | sizes | Http_server (the request's bound), App (GET /api); the stores have their own copy |

    The fields of one user only stay here because they are made with the
    rest at the server's start (from its options) and handed to that user
    with the state. *)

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
  write_limits : Write_limits.t;  (** what an agent principal may write, server-wide (drpj9vnv) *)
  sizes : Sizes.t;  (** what one write may hold (vebfwbj9) *)
}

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

(** The context of an operation by [caller] on [project] (Op.ctx): one
    place for its clock and its membership test. *)
(** [kind]: who acts ({!Caller.actor_kind}). *)
val op_ctx : t -> kind:Op.actor_kind -> Handle.t -> Registry.project -> Op.ctx
