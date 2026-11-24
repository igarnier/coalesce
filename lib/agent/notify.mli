(** What the agent host does with one notification (SPEC §10.4): the
    facts it is decided on, gathered here (the table's lookups among them:
    a session on the task or above, an earlier run's session owning it, an
    answer owed), {!Dispatch.decide}'s action, and that action carried out
    through {!Starts} and {!Runner}.

    Invariants: every notification with a task reaches exactly one of
    Dispatch's actions, and each action ends in the notification
    acknowledged, held, or handed to a session (which acknowledges or
    holds it once, Runner); one without a task is acknowledged. Held by
    the match's exhaustiveness and each branch's last call; not checked at
    run time. *)

open Coalesce_core
open Coalesce_api
open V1

type ctx = {
  base : Host_ctx.t;
  runner : Runner.t;
  starts : Starts.t;
  sessions : Sessions.t;  (** the registry, read (Runner registers) *)
  delivery : Delivery.t;  (** the notifications' bookkeeping (answers noted here) *)
}

type t

val create : ctx -> t

(** One notification, carried out. *)
val handle : t -> Notification.t -> unit

(** The same, guarded: an exception is logged and the notification held,
    to be handled again; after three failures it is acknowledged (and said
    so). [fatal]: the exceptions that stop the host instead. *)
val guarded : t -> fatal:(exn -> bool) -> Notification.t -> unit
