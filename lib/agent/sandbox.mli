(** The sandboxes of a principal's work (SPEC §10.4, Sandboxes): the
    control plane's calls and records ({!Control_plane}, included), the
    rules that say which sandbox each task wants (pure, over task views),
    and the reconciler, which makes the control plane match them.

    The reconciler's state is its own (w32dh5ga): one is made by {!run},
    which keeps it for as long as it runs. What it keeps: the settings it
    runs with (followed when they change: [current]), why it creates
    nothing any more (a sandbox came with open egress that the control
    plane had not announced), the visits it serves now, and the kept
    volumes it found collectable (since when). It stops or destroys only
    this server's sandboxes ({!Owned}). *)

open Coalesce_core
open Coalesce_api
open V1

include module type of struct
  include Control_plane
end

(** {1 Which sandbox each task wants} *)

(** A workstream (SPEC §10.4): a task assigned to the principal and the
    part of its subtree that stays the principal's. One sandbox serves it,
    and one agent session works in it. Its root: the topmost task, among a
    task and its ancestors, owned by [me] and open, reached through tasks
    owned by [me] and open. A task of [me]'s own is in its workstream's;
    another's (a visit: a review, an answer) is its own sandbox's,
    wherever it sits. *)
val root_of : me:Handle.t -> Task_view.t Id.Map.t -> Id.t -> Id.t

(** The open workstreams: each root with its members (the root first). *)
val workstreams : me:Handle.t -> Task_view.t Id.Map.t -> (Id.t * Task_view.t list) list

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

(** Whether some done task of [me]'s at or below [root] (by the parent
    chain) has no [export]: work to export from [root]'s sandbox, kept for
    it (0s9a39pm). One predicate for the reconciler, which keeps the
    sandbox, and the host, which exports from it. *)
val unexported_under : me:Handle.t -> Task_view.t Id.Map.t -> Id.t -> bool

(** The reviews [me] does now ({!Owed.reviews}): a verdict owed this round
    on a leaf whose round's work is pushed, or which no host will push. *)
val reviewing : expects_push:(Task_view.t -> bool) -> me:Handle.t -> Task_view.t Id.Map.t -> Id.t list

(** The questions [me] owes on others' tasks ({!Owed.owes_answer}). *)
val answering : review_runs:(Task_view.t -> bool) -> me:Handle.t -> Task_view.t Id.Map.t -> Id.t list

(** {1 The plan} *)

(** What stops or destroys a sandbox takes it as this server's
    ({!Owned}): another server's, or one made before the label, is never
    touched. *)
type action =
  | Create of Id.t
  | Recreate of Id.t * Owned.t  (** it stopped while it should run *)
  | Suspend of Id.t * Owned.t
  | Resume of Id.t * record  (** suspended on purpose, wanted again (ours or adoptable) *)
  | Remove of Owned.t  (** not wanted, or of no task we know *)

val pp_action : Format.formatter -> action -> unit

(** The actions that make [records] (the actual sandboxes, classified by
    {!Owned.classify}) match [tasks] (the desired state by task; missing
    tasks are [Absent]). Nothing is created unless [can_create]. A sandbox
    being deleted is left alone; one not ours is never acted on; an
    adoptable one is brought back when wanted, never stopped or removed. *)
val plan :
  can_create:bool ->
  tasks:(Id.t * desired) list ->
  [< `Adoptable of record | `Not_ours of record | `Ours of Owned.t ] list ->
  action list

(** {1 The reconciler} *)

type config = {
  project : string;
  agent : string;  (** the control plane's agent kind: "claude", "mock" *)
  image : string option;  (** the control plane's default if absent *)
  credentials : string list;  (** variables the control plane supplies as secrets *)
  allow_open_egress : bool;  (** keep sandboxes whose egress is not limited to an allow-list *)
  egress_allow : string list;  (** hosts the sandboxes may reach besides the model API (abscind's egress.allow) *)
  model : string option;  (** the model sessions start on (the spec's [model]); none or "default": the agent's own *)
  interval : float;  (** seconds between passes without events *)
  relay : bool;  (** relay mode: the host attaches to the agent (SPEC §10.4) *)
  collect_volumes : bool;
      (** the agent host destroys the kept volumes it finds collectable;
          without it, it only reports them (xjqryv5a) *)
}

(** The task field showing the state of its sandbox (its owner's tasks
    only). *)
val field : string

(** Kept volumes: not looked at, reported (what would be destroyed, and
    why), or collected. *)
type collect_mode = [ `Off | `Report | `On ]

(** The memory of the kept volumes found collectable: each one's reason,
    and since when it has held. A volume is destroyed only once its reason
    has held [collect_hold] seconds (default 600), over two passes at
    least, and at most 3 a pass. *)
type collecting

val collecting : unit -> collecting

(** Reconcile until [sw] ends (or once, with [once]; [dry_run]: only say
    what a pass would do). [wake] (capacity 1) lets the caller ask for a
    pass; [busy] and [attached] say which tasks have a session in a turn,
    or open (see {!desired_ws}); [code]: the project has code the host
    pushes (a done task's sandbox stays until its work is exported);
    [ended]: a visit on that task given up by the host (no sandbox for it
    until something new is owed there); [push]: whose rounds a host will
    push (the host's own, shared with its sessions; else one read from
    [client]), refreshed each pass; [current]: the settings now, followed
    when they change. [collecting]: for a caller that runs single passes
    and wants the memory kept across them (tests); a run otherwise keeps
    its own. *)
val run :
  ?collect:collect_mode ->
  ?collect_hold:float ->
  ?collecting:collecting ->
  ?log:(string -> unit) ->
  ?once:bool ->
  ?dry_run:bool ->
  ?busy:(Id.t -> bool) ->
  ?attached:(Id.t -> bool) ->
  ?code:(unit -> bool) ->
  ?ended:(Task_view.t -> bool) ->
  ?push:Push_expected.t ->
  ?wake:unit Eio.Stream.t ->
  ?current:(unit -> config) ->
  sw:Eio.Switch.t ->
  clock:[> float Eio.Time.clock_ty ] Eio.Resource.t ->
  client:Coalesce_client.Client.t ->
  control:control ->
  config ->
  unit
