(** The agent host's notification bookkeeping (SPEC §10.4): which
    notifications are being delivered, which are held to be handled again,
    which a turn of an earlier run delivered, and the answers that are not
    delivered twice. Owns the rule that a notification is acknowledged,
    held, or retried; not what handling one does. *)

open Coalesce_core
open Coalesce_api
open V1

type t

(** [ack]: acknowledge on the server (errors are its own to log). *)
val create : ack:(string list -> unit) -> log:(string -> unit) -> t

(** {1 Delivering} *)

(** A notification from the inbox, to handle: false when it is being
    delivered already, or a turn of an earlier run delivered it. *)
val start : t -> Notification.t -> bool

(** Every one of them is being delivered (nothing new to handle). *)
val all_tracked : t -> Notification.t list -> bool

(** Acknowledged on the server, and forgotten. *)
val ack : t -> string list -> unit

(** Held, to be handled again ({!take_held}). *)
val hold : t -> string -> unit

(** The held notifications, oldest first: retried in the order they came
    (84jyqfmf §2.6); none held any more. *)
val take_held : t -> Notification.t list

(** Handle [n] with [handle]; an exception (other than cancellation and
    [fatal] ones) is logged and [n] held; after three failures it is
    acknowledged, said so, rather than failing for ever (84jyqfmf §2.7). *)
val guarded : t -> fatal:(exn -> bool) -> (Notification.t -> unit) -> Notification.t -> unit

(** {1 The retry loop} *)

(** Handle the held notifications now (an agent became reachable): not
    lost if the loop is busy. *)
val wake_retry : t -> unit

(** Wait for {!wake_retry}, or [every] seconds. *)
val await_retry : t -> clock:float Eio.Time.clock_ty Eio.Resource.t -> every:float -> unit

(** {1 A turn an earlier run left running} *)

(** [id] was delivered to [task] by that turn: not handled again while it
    may still end. *)
val note_delivered : t -> string -> Id.t -> unit

(** What the turn an earlier run left running on [task] delivered, not
    settled yet: the notifications' ids. *)
val delivered_on : t -> Id.t -> string list

(** That turn is over: what it delivered is acknowledged ([ended]: its
    response came), or handled again (it was lost). *)
val settle_delivered : t -> Id.t -> ended:bool -> unit

(** {1 Answers, not delivered twice} *)

(** A [replied] or [closed] notification on [task]: the entry's own
    [message_posted] or [mentioned], same revision, is the same answer. *)
val note_answer : t -> Notification.t -> Id.t -> unit

val is_answer : t -> Notification.t -> Id.t -> bool

(** [author] answered a permission question on [task]: its message is not
    delivered to the session. *)
val note_answered : t -> Id.t -> string -> unit

(** Whether it was, forgetting it. *)
val take_answered : t -> Id.t -> string -> bool

(** How many answers and answered permissions are remembered: each at
    most {!recent_limit}, the oldest forgotten first. *)
val remembered : t -> int * int

(** The lengths of their queues (members' places, some stale): at most
    twice {!recent_limit} each. *)
val queued : t -> int * int

val recent_limit : int

(** Whether {!take_answered} would say so, without forgetting it. *)
val answered : t -> Id.t -> string -> bool
