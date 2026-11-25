(** What an agent principal may write, server-wide (drpj9vnv; SPEC §10.4
    Bounds): writes a minute, tasks created an hour, bytes of artifacts an
    hour, each a token bucket per principal (all its projects together),
    in memory: a restart resets them, and no API lets an agent restart the
    server. People are not limited. *)

open Coalesce_core

type config = { writes_per_minute : int; tasks_per_hour : int; artifact_bytes_per_hour : int }

(** 120 writes a minute, 200 tasks an hour, 32 MiB of artifacts an hour. *)
val default : config

type t

(** [now]: the time in seconds (a test's clock; [Unix.gettimeofday]). *)
val create : ?now:(unit -> float) -> config -> t

val config : t -> config

(** Take, for [h], [writes] writes, [tasks] tasks created and [bytes]
    bytes of artifacts (default 0 each), all or none. *)
val charge : t -> Handle.t -> ?writes:int -> ?tasks:int -> ?bytes:int -> unit -> (unit, Rate.refusal) result
