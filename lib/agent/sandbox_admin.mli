(** What a person who runs an agent host does to its sandboxes by hand
    (SPEC §10.4, Sandboxes; xjqryv5a): list their volumes, with what the
    collector decides for each and why ([coalesce agent volumes]), and
    reset a workstream's sandbox ([coalesce agent reset]). *)

open Coalesce_core
open Coalesce_api
open V1

(** Whose a volume is, and so what may happen to it. *)
type status =
  | Ours of Sandbox.verdict  (** this server's: the collector's own verdict *)
  | Made_before_label of Id.t
      (** unlabelled, under one of our own tasks' keys (that task): never
          collected; [coalesce agent reset] removes it *)
  | Another_server of string  (** labelled by another server (its id): never touched *)
  | Unknown
      (** unlabelled, of no task of ours (its task gone, or another
          server's from before the label): neither the collector nor a reset
          touches it; only the control plane's own call removes it *)

type line = { volume : Control_plane.volume; status : status }

(** The principal's volumes in [project] on the control plane, with each
    one's status. Read-only: it takes no lease and changes nothing, the
    collector's memory included. *)
val volumes : client:Coalesce_client.Client.t -> control:Control_plane.control -> project:string -> (line list, string) result

val status_to_string : status -> string

(** {1 The switch's counts} (g028244k's model, §6 step 4; [coalesce agent
    switch-check]): read-only, this principal's own. Counts 1 and 2 are the
    conditions of the switch (3.0's deploy); 3 to 5 are previews of a later
    move's condition, counted again then. Never "ready" from one run: the
    switch concerns every agent principal's host. *)

(** A task branch found in a running sandbox of another root than today's
    rule gives it (count 3). *)
type foreign = { task : Id.t; volume : string; rule_root : Id.t; another_owner : bool }

type check = {
  principal : Handle.t;
  agents : Handle.t list;  (** the project's agent principals, this one included *)
  sweep : string list;  (** 1: our kept volumes with no sandbox: made once to be read *)
  resumed : string list;  (** 1: our sandboxes paused: resumed once to be read *)
  recreated : string list;  (** 1: our sandboxes exited: recreated once to be read *)
  other : (string * string) list;  (** 1: our sandboxes in another state (being made, deleted, gone, not known), with it *)
  visits : string list;  (** left out of 1: a visit's volumes (A6: no work, never swept) *)
  unlabelled : line list;  (** 2: made before the label, or of no task of ours *)
  foreign : foreign list;  (** 3, preview: running sandboxes only; branches, some maybe empty *)
  unreadable : (string * string) list;  (** 3: not readable now, with why (kept volumes, a failed status) *)
  no_pr : Id.t list option;  (** 5, preview: our tasks with export work pushed, no pull request; [None]: no forge *)
  valued : Id.t list;
      (** a condition (7b1b): the project's tasks, every owner's, whose typed
          value holds what the hosts derive ({!Coalesce_core.Hosted.wiped}
          would change it); none at the switch, else [coalesce agent
          wipe-hosted] first, every agent host stopped *)
  given_up : Id.t list;  (** said beside it: the tasks given up by a person, which the wipe keeps *)
}

(** [forge]: the host opens pull requests (it runs with a forge token);
    without one, count 5 does not apply. *)
val switch_check : client:Coalesce_client.Client.t -> control:Control_plane.control -> project:string -> forge:bool -> (check, string) result

(** Its report, line by line: the conditions, the previews (count 4 said
    as not measured now: it needs the mirror's fetch, at 3.2), and whom to
    run it as besides (or that this run is the whole project's). *)
val check_lines : check -> string list

(** What a reset would lose, as the sandbox's git endpoint shows it. *)
type at_risk = {
  dirty : bool option;  (** uncommitted changes, tracked or untracked; [None]: could not tell *)
  modified : int option;
  untracked : string list;
  untracked_truncated : bool;
  unpushed : (string * string) list;
      (** local branches whose tip is neither a head pushed for one of the
          workstream's tasks ([host.export]) nor an upstream tip *)
  cannot_tell : string option;  (** why it could not be inspected (not running, the endpoint failed) *)
}

(** Nothing that the check sees is at risk (the agent's session is always
    lost). *)
val nothing_at_risk : at_risk -> bool

val at_risk_to_string : at_risk -> string

(** Reset the sandbox of [task]'s workstream (its root's, for a task of the
    principal's own): its sandbox and volumes deleted
    ({!Control_plane.destroy}, [Reset_by]), the workstream's recorded
    sessions forgotten, a note on the root marked as the host's. Done
    while holding the principal's lease: refused while an agent host holds
    it ("stop the agent host first"; no [force] for that). Refused, unless
    [force], when something is {!at_risk} or cannot be told. Refused for
    another server's sandbox, or an unlabelled one under a key not ours.
    The agent's session in it is always lost. [Ok] gives what was at
    risk (lost, when forced), and what could not be recorded on the board
    afterwards (the note, a session field: the reset happened all the
    same). *)
val reset :
  ?before_mark:(unit -> unit) ->
  client:Coalesce_client.Client.t ->
  control:Control_plane.control ->
  project:string ->
  force:bool ->
  log:(string -> unit) ->
  Id.t ->
  (at_risk * string list, string) result
