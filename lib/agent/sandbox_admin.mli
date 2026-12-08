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

(** [agent sandboxes] writing (80f2dfbq, 7b2): the principal's lease for
    as long as [sw] runs, renewed every third of its 60 s; [Error] while an
    agent host holds it ("stop it first, or use --dry-run"). Lost later
    (another holder took it): {!Lease_lost} is raised in [sw]. Released
    when [sw] ends. *)
exception Lease_lost of string

val hold_lease :
  sw:Eio.Switch.t -> clock:[> float Eio.Time.clock_ty ] Eio.Resource.t -> client:Coalesce_client.Client.t -> host:string -> (unit, string) result

(** [agent attach] (80f2dfbq, 7b2b; model.md's A10, A11): before a prompt
    is relayed into sandbox [sandbox] (its id or key), its root's [Turn]
    through the host-marked client, as the sandbox's agent principal. A
    visit's sandbox writes none (A6). [Error], and nothing is to be
    relayed: no such sandbox, not this project's, its volume being
    collected or reset, its volume with no mark (A11 broken: left for the
    host's comparison and the markless guard), or the mark refused (a
    person's token: an attach runs with the agent principal's
    configuration). *)
val mark_attach :
  client:Coalesce_client.Client.t -> control:Control_plane.control -> project:string -> sandbox:string -> (unit, string) result

(** What a reset would lose, as the sandbox's git endpoint shows it. *)
type at_risk = {
  dirty : bool option;  (** uncommitted changes, tracked or untracked; [None]: could not tell *)
  modified : int option;
  untracked : string list;
  untracked_truncated : bool;
  unpushed : (string * string) list;
      (** local branches whose tip is neither a head pushed for one of the
          workstream's tasks (its typed work at the forge, [At_forge.head]) nor
          an upstream tip *)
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
    while holding the principal's lease, renewed each [renew_every] seconds: refused while an agent host holds
    it ("stop the agent host first"; no [force] for that). Refused, unless
    [force], when something is {!at_risk} or cannot be told. Refused for
    another server's sandbox, or an unlabelled one under a key not ours.
    The agent's session in it is always lost. One left unfinished (a stop,
    or a destroy whose outcome is not known: n2epk78x) is finished by the
    next, with no [force] and no look at what is at risk, and is never
    given up: some of its volumes may be gone. [Ok] gives what was at
    risk (lost, when forced), and what could not be recorded on the board
    afterwards (the note, a session field: the reset happened all the
    same). *)
val reset :
  ?before_mark:(unit -> unit) ->
  ?renew_every:float ->
  client:Coalesce_client.Client.t ->
  control:Control_plane.control ->
  project:string ->
  force:bool ->
  log:(string -> unit) ->
  Id.t ->
  (at_risk * string list, string) result
