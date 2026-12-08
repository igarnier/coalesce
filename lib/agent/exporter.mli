(** The work of the agent host's workstreams out (SPEC §10.4, Code, Pull
    requests): exported from a sandbox, checked and pushed through the
    mirror, then its pull request opened or updated and the round recorded.
    Over an explicit context: no reference back into the host. *)

open Coalesce_core
open Coalesce_api
open V1

(** The host's exporter: its context, and the lock of each workstream. *)
type t

(** Over the workstreams' context, with what exports need besides: the
    coalesce server's URL (links back to a task), the control plane, the
    filesystem and clock, a workstream's sandboxes this server may use.
    [sponsor]: told when pushes wait too long. [push_retry] (t56b6ag3):
    the mirror's backoff after a push that may pass, its first wait and
    its longest, and the delay before it is said (default 60 s, 30 min,
    20 min). Each outcome is also written in the typed value. *)
val create :
  ?sponsor:Handle.t ->
  ?push_retry:float * float * float ->
  ?on_outcome:(unit -> unit) ->
  Workstream.t ->
  server:string ->
  control:Control_plane.control ->
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  sandboxes:(Id.t -> (Control_plane.record list, string) result) ->
  t

(** In review, its round not pushed yet (not {!Owed.pushed}: the typed
    work at the forge for another round, or not at the forge). *)
val submitted : Task_view.t -> bool


(** The exports the typed comparison decided (80f2dfbq, B2b-1): each
    [(task, h, n)], its head [h] read at the root mark's turn [n], from the
    root's running sandbox, one at a time per workstream. Each task is read
    again inside the lock, and not exported if its typed work changed since
    the comparison (a stale decision: the next comparison decides). The
    fence: busy
    false and the branch's tip still [h] just before the export; the bundle
    into the mirror unpushed; then, before the push, the sandbox's tip read
    after it equal to the bundle's head, that head [h] or one commit whose
    only parent is [h] (abscind's commitDirty, the agent's tracked changes
    committed for it), and the root's mark still at turn [n], neither
    collecting nor resetting. Every way to prompt the agent writes Turn
    first and commits happen only in a turn (A4), so the host never pushes
    a head the comparison did not decide (S2). Otherwise nothing is pushed
    nor recorded, the pending ref put back as it was before the export (a
    waiting push keeps the work it names). The outcome records the head
    actually pushed ([h], or the export's commit on it). *)
val export_tasks : t -> root:Id.t -> (Task_view.t * Hosted.head * int) list -> unit

(** The refs the mirror holds work under ({!Code.held}) swept (xg1zbkm4). The
    invariant: **such a ref is deleted only when its push lands, its head is in
    another ref of the mirror (the task's branch as fetched from the forge, the
    base, or the pending ref for a kept one), or its task is cancelled or
    gone.** A refusal deletes nothing (fkdqv3ck). So a ref that may be the last
    copy of a live task's commits is kept, even when the task is another's now
    or its work is no longer waiting: freed once the task is cancelled or its
    work lands.
    Each candidate is read fresh under its root's lock (no export of it
    meanwhile), and deleted only if still at the head listed. *)
val sweep_pending : t -> unit

(** W-1 (80f2dfbq, B2b-2a; the task rows decide it): a task waiting at
    [head] in the mirror, that head pushed if the mirror still keeps it,
    when the repository's backoff allows, under its root's lock; recorded
    as that head and the round its typed value names. Nothing if its work,
    read again, is no longer as the view given has it. *)
val push_pending : t -> Task_view.t -> Hosted.head -> unit

(** The repository's backoff, for the task rows (W-4). *)
val forge : t -> [ `Answering | `Waited_for ]

(** W-2's delay, as configured ([push_retry]'s third: 20 minutes by
    default). *)
val notice_after : t -> float

(** Every saying the typed rules decide, posted for the pass before its
    told mark: [true] once posted (80f2dfbq, B4a). W-2 (a push waiting past
    the notice's delay, and once an outage the sponsor's message: in
    memory, a restart may repeat it once), R-2 (the work lost), F-1 (the
    work pushed), F-3 and F-4 (the forge's branch moved or gone, worded
    from [pr], the observed pull request), SH-3 (a volume lost), and the
    comparison's: another's work unsettled, held, a markless
    guard. *)
val say : t -> Task_view.t -> pr:Coalesce_api.Host_needs.Pr_obs.t Coalesce_api.Host_needs.seen -> Coalesce_api.Host_needs.saying -> bool

(** F-2 (80f2dfbq, B3b; the task rows decide it): the task's pull request
    found or opened at [head], the one its typed value names; the change
    given to [on_change] (the observation records it). Once per (task,
    head) a run, under the root's lock; a failure already said for that
    branch is logged, not said again. *)
val open_pr : t -> Task_view.t -> head:Hosted.head -> on_change:(Coalesce_forge.Forge.change -> unit) -> unit
