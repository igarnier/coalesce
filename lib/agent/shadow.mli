(** Step 3.0's shadow (g028244k's model §6; 80f2dfbq, commit 3): each
    pass, the host's comparison (Host_needs) over every slot in its scope,
    written to the typed value beside today's fields, which stay the truth
    and decide everything. Its writes, in the world's order: [Occupants]
    first, then the updates, then [Compared] once every update was taken;
    the says are logged, not posted. Where the typed rules and today's
    disagree, a log line, said once.

    Not yet usable live: the host takes it only as a test's argument until
    step 3.0's commit 7 (no [Turn] is written before then, so a mark would
    be clean at turn 0 while turns run). *)

open Coalesce_core

type t

(** [file]: where the sandboxes whose turns are not known are kept (A9's
    second case: after a start whose state file was missing or
    unreadable, each sandbox then running, until it is seen stopped once).
    [state_read]: {!Host_state.read} at this start. *)
val create : file:string option -> state_read:bool -> log:(string -> unit) -> t

(** The sandboxes not compared for now, their turns not known (by key). *)
val unknown_turns : t -> string list

(** One pass. [busy root]: a turn this run, or an earlier one, still
    awaits in [root]'s sandbox (the host's [may_be_in_turn]). [code]: the
    mirror, fetched by the caller this pass ([None]: none, nothing
    compared). Never raises; what fails is logged. *)
val pass :
  t ->
  client:Coalesce_client.Client.t ->
  control:Control_plane.control ->
  project:string ->
  me:Handle.t ->
  code:Code.t option ->
  busy:(Id.t -> bool) ->
  unit
