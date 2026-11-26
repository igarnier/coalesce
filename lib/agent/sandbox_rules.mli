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

type action =
  | Create of slot
  | Recreate of slot * Owned.t  (** it stopped while it should run *)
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
val plan :
  can_create:bool ->
  tasks:(slot * desired) list ->
  [< `Adoptable of Owned.Adoptable.t | `Not_ours of record | `Ours of Owned.t ] list ->
  action list

