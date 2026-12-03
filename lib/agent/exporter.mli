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
    20 min). [typed] (default [true], as for every host since 80f2dfbq's
    B1a): each outcome also written in the typed value; [false] only in
    tests, for the lag a stop between the two writes leaves. *)
val create :
  ?sponsor:Handle.t ->
  ?push_retry:float * float * float ->
  ?typed:bool ->
  ?on_outcome:(unit -> unit) ->
  Workstream.t ->
  server:string ->
  control:Control_plane.control ->
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  sandboxes:(Id.t -> (Control_plane.record list, string) result) ->
  t

(** In review, its round not pushed yet ([host.export_round]). *)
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

(** W-1 (80f2dfbq, B2b-2a; the task rows decide it): a task waiting at
    [head] in the mirror, its pending ref pushed if the mirror still keeps
    it at that head, when the repository's backoff allows, under its root's
    lock; recorded as that head and the round its typed value names. *)
val push_pending : t -> Task_view.t -> Hosted.head -> unit

(** The repository's backoff, for the task rows (W-4). *)
val forge : t -> [ `Answering | `Waited_for ]

(** W-2's delay, as configured ([push_retry]'s third: 20 minutes by
    default). *)
val notice_after : t -> float

(** The export's own sayings, W-2 (a push waiting past the notice's delay,
    and once an outage the sponsor's message: in memory, a restart may
    repeat it once) and R-2 (the work lost), posted for the task rows
    before their told mark: [true] once posted; any other saying [false]. *)
val say : t -> Task_view.t -> Coalesce_api.Host_needs.saying -> bool

(** The pull requests missing after their push (57hw6q1g: the host stopped
    between the two, or the opening failed), with a forge: for each task of
    the principal's whose branch is at the repository at its recorded
    [host.export] head, with commits over the base, without [host.pr] or
    [host.pr_outcome], done or in review with its round pushed: found or
    opened, once per host run, under the root's export lock, not while the
    repository is waited for. A failure already said for that branch is
    logged, not said again; it withdraws nothing from review. *)
val open_missing_prs : t -> unit
