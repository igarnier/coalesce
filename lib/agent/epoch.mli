(** An attach's epoch (SPEC §10.4, Attach): higher than any earlier
    attach's to the same agent, so that the relay takes it over and
    numbers our frames from 1 again, while a lower one is refused. Only a
    generator makes one, each higher than the one before of the same
    generator: no caller can pass an earlier epoch of it again. A host's
    run has one generator, for all its attaches (another generator, as
    tests make, may give a lower epoch). *)

type t

(** The epochs of a host's run. *)
type generator

(** A run's generator, started at [now ()] (seconds): its first epoch is
    the time in milliseconds then, or later. *)
val generator : now:(unit -> float) -> generator

(** The next epoch: [max now_ms (last + 1)]. It runs ahead of the clock
    only by the epochs taken within one millisecond, so that a host
    started later takes a higher one (in practice: if not, or if the
    clock stepped back, the relay refuses its attach as stale, reported
    as such, until the clock passes the earlier run's last epoch). *)
val next : generator -> t

(** Where the run's epochs start: its start time, in milliseconds. *)
val start : generator -> int

val to_int : t -> int
val to_string : t -> string
