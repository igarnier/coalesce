(** What one session may write through the coalesce tools (hyvyfy85, SPEC
    §10.4 Bounds): writes a minute, tasks created an hour, bytes of
    artifacts an hour, each a token bucket (full at first, refilled at a
    steady rate). Stateful: one per session, never shared. *)

type t

val max_writes_per_minute : int
val max_subtasks_per_hour : int
val max_artifact_bytes_per_hour : int

(** [now]: the time in seconds (a test's clock, or the host's). *)
val create : now:(unit -> float) -> unit -> t

(** Take [writes] writes, [subtasks] tasks created and [bytes] bytes of
    artifacts, all or none: [Error] says which limit, and when to retry. *)
val charge : t -> writes:int -> subtasks:int -> bytes:int -> (unit, string) result
