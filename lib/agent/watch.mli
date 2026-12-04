(** The agent dispatcher (SPEC §10.3), behind [coalesce watch --exec]. It
    works one principal's share of a project's task tree in dependency
    order: it claims each ready leaf (O5b), runs a command for it, and
    wakes up for more work on the inbox (long-poll, §6.3) and on a timer.
    A transient error (unreachable, a 5xx) is retried with an exponential
    backoff up to a minute: forever in the long-running mode, six times
    with [once]. *)

open Coalesce_api
open V1

(** A stop request (Ctrl-C, SIGTERM): requested once, seen by every
    waiter. *)
module Stop : sig
  type t

  val create : unit -> t

  (** Safe to call from a signal handler. *)
  val request : t -> unit

  val requested : t -> bool

  (** Returns once a stop is requested. *)
  val await : t -> unit
end

type selection =
  | Mine  (** ready leaves owned by the caller *)
  | Any_owner  (** ready [todo] leaves whatever their owner *)

(** Built by {!val-config}, which keeps its bounds. *)
type config = private {
  project : string;
  select : selection;
  jobs : int;  (** commands running at the same time, ≥ 1 *)
  once : bool;  (** work until nothing is ready or running, then return *)
  resume : bool;  (** also run, once, ready leaves the caller already has in progress *)
  interval : float;  (** seconds between rescans without notifications, ≥ 1 *)
}

(** Defaults: [Mine], one job, not [once], no [resume], every 60 s; [jobs]
    and [interval] raised to 1 if below. *)
val config : ?select:selection -> ?jobs:int -> ?once:bool -> ?resume:bool -> ?interval:float -> string -> config

(** Runs the work for one claimed task and waits for it. [env] holds the
    variables to add to the inherited environment (the project, the
    server, the dispatcher's token: {!Coalesce_client.Client.token_for_child});
    when [stop] is requested, the runner should make the work end soon. *)
type runner = Task_view.t -> env:(string * string) list -> stop:Stop.t -> Eio.Process.exit_status

(** Run [command] with [/bin/sh -c], inheriting the standard streams and
    the working directory. On a stop request the command gets SIGTERM, then
    SIGKILL after [grace] seconds (default 10). *)
val shell :
  process_mgr:[> [> `Generic ] Eio.Process.mgr_ty ] Eio.Resource.t ->
  clock:[> float Eio.Time.clock_ty ] Eio.Resource.t ->
  ?grace:float ->
  string ->
  runner

(** Why it ended: one reason (acan3ace). *)
type ending =
  | Finished  (** with [once], nothing left ready or running *)
  | Stopped  (** a stop was requested *)
  | Host_online
      (** its principal's agent host is online (it holds the principal's
          lease): refused at the start, or stopped as by a signal when it
          came online (SPEC §10.3, one runner per principal) *)

type summary = {
  ran : int;  (** commands started *)
  failed : int;  (** of which did not exit with status 0 *)
  ended : ending;
}

(** Work the tree (SPEC §10.3) until [config.once] finds nothing left, a
    stop is requested, or an error that retrying cannot fix (bad token,
    unknown project, or with [once] a server that stays unreachable).
    [retry_delay] is the first delay of the backoff (default 1 s). *)
val run :
  clock:[> float Eio.Time.clock_ty ] Eio.Resource.t ->
  client:Coalesce_client.Client.t ->
  ?log:(string -> unit) ->
  ?stop:Stop.t ->
  ?retry_delay:float ->
  config ->
  runner ->
  (summary, Coalesce_client.Client.error) result
