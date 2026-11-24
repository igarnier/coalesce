(** Idempotency keys (SPEC §9.2): a write repeated with its key acts once
    and gets the first response. A key is scoped by its [scope] (the
    project and the principal); kept [ttl] seconds, [max] of them at most,
    in memory. *)

type 'r t

val v : ?ttl:float -> ?max:int -> unit -> 'r t

(** 1 to 255 visible ASCII characters. *)
val valid : string -> bool

(** Run [f] under [key] in [scope]: [`Fresh] the first time (its response
    kept when [keep] says so: not server errors), [`Replayed] for a repeat
    of the same request ([fingerprint]) once the first finished (a repeat
    meanwhile waits for it), [`Reused] for the key with another request. *)
val run :
  'r t ->
  scope:string ->
  key:string ->
  fingerprint:string ->
  keep:('r -> bool) ->
  (unit -> 'r) ->
  [ `Fresh of 'r | `Replayed of 'r | `Reused ]
