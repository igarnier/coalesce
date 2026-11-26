(* The server's state (SPEC §9): the data directory and registry, the
   projects' stores, the notifier and live streams, web sessions, and what
   writes keep (idempotency, leases). Built here; the projects' stores are
   opened by Publish.catch_up. *)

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

let create ?session_ttl ?(secure_cookies = false) ?(write_limits = Write_limits.create Write_limits.default) ?(sizes = Sizes.default) ~dd ~registry ~init_store ~open_store ~timeout () =
  let t =
    {
      dd;
      registry;
      notifier = Notifier.v dd;
      live = Live_hub.v ();
      sessions = Sessions.load ?ttl:session_ttl dd;
      login_limiter = Sessions.Limiter.v ();
      secure_cookies;
      stores = Stores.create ();
      init_store;
      open_store;
      timeout;
      idempotency = Idempotency.v ();
      leases = Lease.v ();
      write_limits;
      sizes;
    }
  in
  t

(* The context of an operation by [caller] on [project] (Op.ctx): one
   place for its clock and its membership test. *)
let op_ctx t ~kind (actor : Handle.t) (project : Registry.project) =
  { Op.actor; now = Store.now (); is_member = Registry.is_member t.registry project; kind }
