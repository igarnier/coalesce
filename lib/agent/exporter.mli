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

(** Whether a done task's recorded [head] ([host.export]) is behind its
    branch's [tip] in the sandbox, so its work is exported again
    (22he4gt9): new commits, or a rewrite (then refused). [false] when
    either is unknown: the field stays as it is. *)
val moved_past : head:string option -> tip:string option -> bool

(** Export, push, and open or update the pull requests of the workstream
    of [root]: its principal's tasks below it that are done and not
    exported, or whose recorded head is not their branch's tip in the
    sandbox ({!moved_past}), or submitted; when its sandbox runs. Safe to
    repeat: an export of a tip already pushed pushes nothing. One at a time per
    workstream (after a turn, and from the loop: never the same work twice
    at once). *)
val export_root : t -> Id.t -> unit

(** The pushes waiting from the mirror ([host.export_pending] at stage
    [mirror], t56b6ag3): each pushed again, when the mirror's backoff
    allows, from the mirror alone, and recorded as exactly what was
    pushed (beside no [host.export], or a previous round's head); a
    pending state beside [host.export] = [failed] or [none], the work
    given up, removed. *)
val retry_pending : t -> unit

(** The pull requests missing after their push (57hw6q1g: the host stopped
    between the two, or the opening failed), with a forge: for each task of
    the principal's whose branch is at the repository at its recorded
    [host.export] head, with commits over the base, without [host.pr] or
    [host.pr_outcome], done or in review with its round pushed: found or
    opened, once per host run, under the root's export lock, not while the
    repository is waited for. A failure already said for that branch is
    logged, not said again; it withdraws nothing from review. *)
val open_missing_prs : t -> unit
