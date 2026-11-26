(** The rules of workstreams and their sandboxes (SPEC §10.4): which
    sandbox each task wants, and the plan that makes the actual sandboxes
    match it. Pure: no client, no clock, no state, over task views and
    the control plane's records; the reconciler ({!Sandbox}) carries the
    plan out. *)

open Coalesce_core
open Coalesce_api
open V1
open Control_plane

(** The desired state of a sandbox. *)
type desired = Running | Suspended | Absent

(** {1 Which sandbox each task wants} *)

(** Which sandbox each task is in, over one pass's views:
    {!Workstreams} (the pins first, then the tree; SPEC §10.4). Every rule
    below takes it, never the views alone, so that none climbs the parent
    chain for this on its own. *)
val root_of : Workstreams.t -> Id.t -> Id.t

(** The open workstreams: each root with its members ({!Workstreams.list}). *)
val workstreams : Workstreams.t -> (Id.t * Task_view.t list) list

(** The desired state of a workstream's sandbox:
    - running while some member is workable (a ready leaf, in progress
      included, and not in review with its round pushed);
    - suspended while some member's question waits on someone other than
      [me], unless a turn runs ([busy]: the agent may wait for a permission);
    - absent when nothing in it is workable, unless a session is still open
      on it ([attached]: its last turn, e.g. a handoff); but while some
      member is in review with its round pushed and no turn runs,
      suspended, kept for the agent to come back to with the reviewers'
      feedback. *)
val desired_ws : ?busy:bool -> ?attached:bool -> me:Handle.t -> Task_view.t list -> desired

(** Whether some done task of [me]'s whose root is [root] has no
    [export]: work to export from [root]'s sandbox, kept for it (0s9a39pm).
    One predicate for the reconciler, which keeps the sandbox, the host,
    which exports from it, and the collector ({!Workstreams.holds}). *)
val holds : Workstreams.t -> Id.t -> bool

(** The reviews [me] does now ({!Owed.reviews}): a verdict owed this round
    on a leaf whose round's work is pushed, or which no host will push. *)
val reviewing : expects_push:(Task_view.t -> bool) -> me:Handle.t -> Task_view.t Id.Map.t -> Id.t list

(** The questions [me] owes on others' tasks ({!Owed.owes_answer}). *)
val answering : review_runs:(Task_view.t -> bool) -> me:Handle.t -> Task_view.t Id.Map.t -> Id.t list

(** {1 The plan} *)

(** What stops or destroys a sandbox takes it as this server's
    ({!Owned}): another server's, or one made before the label, is never
    touched. *)
(** Which sandbox (twfe5hap, row 11): a task may have several of this
    host's at once, one per purpose, each under its own key: its
    workstream's ([Work]), a review's, an answer's. Every rule keys by
    slot, never by task alone. *)
type purpose = Work | Review | Answer

type slot = { purpose : purpose; task : Id.t }

(** A workstream's slot. *)
val work : Id.t -> slot

(** A record's slot, from its own labels (a visit's by its label,
    otherwise a workstream's); [None] for a record of no task. *)
val slot_of : record -> slot option

val pp_slot : Format.formatter -> slot -> unit

(** Why a sandbox is recreated (on its volumes): it stopped by itself (a
    crash) while it should run, or it carries a problem only a recreate
    fixes (w22czbnj). *)
type why =
  | Stopped
  | Problem of Problem_kind.recreatable
  | Egress_not_accepted
      (** its record's egress is not one the host accepts (not an
          allow-list, without open egress accepted: d1pma4vc), as a
          sandbox made before can be *)

(** Why a sandbox whose egress is not accepted is not recreated:
    [Again], within the period after its recreate for it (the host then
    creates nothing more until restarted, as for a sandbox created so);
    [Nothing_created], nothing can be created now (another refusal, a
    refused image: no recreate while it holds, as it could not be made
    again; made again, from the current settings, once it lifts). *)
type refused = Again | Nothing_created

type action =
  | Create of slot
  | Recreate of slot * Owned.t * why
  | Persists of slot * Owned.t * Problem_kind.recreatable
      (** recreated for that problem within the period, and it is there
          again: the sponsor is told (once a period), not recreated *)
  | Refuse_egress of slot * Owned.t * refused
      (** its egress not accepted, and not recreated: deleted (volumes
          kept), never used *)
  | Suspend of slot * Owned.t
  | Resume of slot * record  (** suspended on purpose, wanted again (ours or adoptable) *)
  | Remove of Owned.t  (** not wanted, or of no task we know *)

val pp_action : Format.formatter -> action -> unit

(** What the plan does with a sandbox by its state (rgt4g15b): live
    (creating, running: kept), stopped by itself (exited: a crash,
    recreated), being deleted (left), or left alone (paused without being
    suspended: paused outside control or a resume in progress, never
    broken; or a state not known): present for its task (no second one),
    never recreated nor suspended, removed only when its task is absent. *)
val condition : Control_plane.record -> [ `Live | `Stopped | `Deleting | `Left_alone ]

(** The actions that make [records] (the actual sandboxes, classified by
    {!Owned.classify}) match [tasks] (the desired state by task; missing
    tasks are [Absent]). Nothing is created unless [can_create]. A sandbox
    being deleted is left alone; one not ours is never acted on; an
    adoptable one is brought back when wanted, never stopped or removed. *)
(** How the plan acts on a live sandbox's problems ({!Problem_kind.handling}:
    [Recreate]), from the reconciler:
    - [allowed o k]: not recreated for [k] within the period (else
      {!Persists});
    - [idle s]: no session open on the slot's sandbox and no turn running
      on it: a recreate kills the agent's process, so a kind not urgent
      ([Log_unbounded]) is recreated only then;
    - [max_per_pass]: at most that many recreates for problems in one
      pass (a kind may be raised on every sandbox at once), the rest at
      the next pass.
    The first recreatable problem of a record, urgent ones first, decides.
    Without it, problems are not acted on. Only a live sandbox, not
    suspended and wanted running, is recreated for one: a suspended one
    is resumed first, one no longer wanted removed.
    Before its problems, a sandbox wanted running whose egress is not
    accepted ([egress_ok], d1pma4vc), of any slot (a visit's too), live or
    suspended (never resumed then: a resume would attach and start a turn
    there; one adoptable by its key alone is resumed as before): it is
    recreated at once, whatever runs on it (the agent's process is
    killed, a turn in progress lost), outside [max_per_pass]; within the
    period after such a recreate ([egress_allowed] false), or when
    nothing can be created, it is {!Refuse_egress}d instead: no recreate,
    of any kind, while nothing can be created. *)
type problems = {
  allowed : Owned.t -> Problem_kind.recreatable -> bool;
  idle : slot -> bool;
  max_per_pass : int;
  egress_ok : record -> bool;  (** its egress accepted (an allow-list, or open egress accepted) *)
  egress_allowed : Owned.t -> bool;  (** not recreated for its egress within the period *)
}

val plan :
  ?problems:problems ->
  can_create:bool ->
  tasks:(slot * desired) list ->
  [< `Adoptable of Owned.Adoptable.t | `Not_ours of record | `Ours of Owned.t ] list ->
  action list

