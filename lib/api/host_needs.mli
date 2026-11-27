(** What a task, and its sandbox, need now (g028244k's model, 1.3 and
    1.4): pure functions of one observation, so that every consumer acts
    on the same answer and none decides from a copy. Each function is the
    model's table, one clause a row, the row named; a match on [work] or
    on {!Sandbox_obs.t} has no wildcard, so a new case is a build error
    until a row takes it.

    Nothing consumes these yet (the model's step 3). *)

open Coalesce_core

type head = Hosted.head

(** {1 The observation (model 1.3)} *)

(** An input read this pass: not asked, asked and not known (with why), or
    known. A row says what it does on [Not_known]; a hold stands on it. *)
type 'a seen = Not_asked | Not_known of string | Seen of 'a

(** The control plane's view of a slot's sandbox, as the needs read it: its
    record's state and problems are the host's own reading (the agent
    library's [Control_plane.record]), reduced here to what a row reads. *)
module Sandbox_obs : sig
  type record = { problems : string list  (** the record's problems, by kind *) }

  type t =
    | Absent of { volume : bool }  (** no sandbox; a kept volume for the slot, or none *)
    | Live of record  (** creating or running, not suspended *)
    | Suspended of record
    | Ended of record  (** exited by itself *)
end

(** The forge's pull request for a task's branch, as the needs read it. *)
module Pr_obs : sig
  type change = { url : string; head : head option  (** the head it is at, when the forge says *) }
  type t = None_open | Open of change | Merged of change | Closed of change
end

(** A member's branch in the sandbox: its tip ([None]: no such branch) and
    its commits over the base. *)
type tip = { head : head option; ahead : int }

(** One status read of a running sandbox. [turn_running]: the control
    plane's [turn_in_progress], or a turn this host, or an earlier run of
    it, still awaits; a comparison is made only when it is false. *)
type status = { tips : tip Id.Map.t; turn_running : bool }

(** A slot: a root's work sandbox (whichever principal's host runs it), and
    every task under the root or pinned to it, whoever owns them. *)
type slot_observed = {
  root : V1.Task_view.t;  (** holds the slot's mark *)
  members : V1.Task_view.t Id.Map.t;  (** the root included when it is a task of the slot *)
  sandbox : Sandbox_obs.t seen;
  status : status seen;
  forges : member_forge Id.Map.t;  (** each member's branch at the forge (SH-4, collectable) *)
}

and member_forge = {
  branch : head option seen;
  merged : head option;  (** its pull request merged, at that head (the forge's word for it); [None]: not merged, or at a head not said *)
}

(** One task's observation, in its slot. *)
type observed = {
  task : V1.Task_view.t;
  slot : slot_observed;
  forge_branch : head option seen;  (** refs/heads/coalesce/<task> in the mirror just fetched; [None]: absent *)
  pending_ref : head option seen;  (** refs/coalesce-pending/coalesce/<task> *)
  pr : Pr_obs.t seen;
  forge : [ `Answering | `Waited_for ];  (** the repository's wait *)
  has_forge : bool;  (** a forge to open pull requests on *)
  now : Timestamp.t;
}

(** Whether a task has export work: done, or in review with its round
    submitted (the tasks [needs] covers, and [comparison] judges). *)
val has_export_work : V1.Task_view.t -> bool

(** {1 What is needed (model 1.4)} *)

(** What is said once; its mark ({!told_key}) is added after the post. *)
type saying =
  | Pushed of head
  | Push_waiting of head
  | Forge_outcome of head
      (** the forge's branch moved by another (F-3: the other's head) or
          gone (F-4: the work's own head); a branch moved then deleted is
          said twice, by design *)
  | Lost of head option  (** a dirty slot's volume gone outside the host *)
  | Unsettled_member of head option  (** another owner's member, unsettled in this sandbox *)

val told_key : saying -> Hosted.Told.key

type need =
  | Keep_volume  (** the one hold: kept when an input is not known *)
  | Work_in_sandbox
  | Session of [ `Start | `Resume of string ]
  | Compare  (** per slot *)
  | Make_sandbox
  | Export
  | Push of head
  | Pull_request
  | Record of Hosted.update
  | Say of saying

(** [Keep_volume] only. *)
val is_hold : need -> bool

(** The overdue time of a push waiting before it is said (W-2): 20 minutes. *)
val push_notice_after : float

(** A task's needs (model 1.4): a match on its work alone, rows U-1 to
    R-1. [[]] for a task without export work (its holds are its slot's).
    While its slot is being collected, nothing that needs the sandbox (no
    [Make_sandbox], [Compare], [Export], [Work_in_sandbox] or [Session]):
    the collection is finished or given up first (model 2.3). *)
val needs : observed -> need list

(** Whether the slot is dirty: its mark says a turn ran since the last
    comparison; no mark is dirty wherever there is a sandbox or a kept
    volume (model 1.2), clean only with neither. *)
val dirty : slot_observed -> bool

(** The turn at which the slot's volume is being collected, if it is
    (model 2.3): its mark clean, no turn may start. *)
val collecting_at : slot_observed -> int option

(** Whether a member is settled at the forge (SH-4): nothing to push, or
    at the forge with the forge's branch seen at its head, or merged at
    that very head. *)
val settled : Hosted.work -> member_forge -> bool

(** A slot's needs (model 1.4, SH-0 to SH-6), from its mark, its sandbox
    and every member's work, whoever owns it. A member without export
    work (open, reopened, cancelled) always holds the volume (SH-4).

    On a collecting mark (never dirty, so SH-1 to SH-3 do not fire): with
    neither volume nor sandbox, [Record Collected] (SH-0b: the destroy
    done, its record not); else the re-read (SH-0a): a member unsettled,
    a hold and [Record Not_collected]; an input not known, the hold alone
    (nothing known to have changed: the need stays); otherwise nothing,
    collectable. *)
val slot_needs : slot_observed -> need list

(** {1 One comparison (model 1.4, K rows)} *)

(** What one comparison makes of a member with export work: its case
    before, its branch's tip in the sandbox, the forge's branch, and the
    round it would be recorded for (the task's, in review; [None]
    otherwise, which keeps the round recorded). Pure. *)
val compare :
  Hosted.work -> tip:tip -> forge_branch:head option -> round:Hosted.round option ->
  [ `Same | `Update of Hosted.work | `Export ]

(** A comparison of a slot as a whole: what this host writes ([updates], on
    its own members only), exports ([exports]), says of another owner's
    member it cannot settle ([unsettled]), and whether the slot's mark may
    be written clean ([mark]): [`Compared turn] only when every member
    with export work, whoever owns it, came out [`Same] or was updated
    here; else [`Stays_dirty]. Nothing at all while a turn runs. *)
type comparison = {
  updates : (Id.t * Hosted.update) list;
  exports : Id.t list;
  unsettled : (Id.t * saying) list;
  mark : [ `Compared of int | `Stays_dirty ];
}

(** The slot's comparison by host [me] (model 1.4), from the status read
    ([slot.status]) and each member's forge branch ([slot.forges]). Judges
    every member with export work, whoever owns it; writes only [me]'s.
    A member without export work (open, reopened, cancelled) whose value
    names a head (nothing to push, waiting, at the forge, refused by the
    host or the repository at a head) is held to it: its branch left it,
    [me]'s is written [Unknown], another's is unsettled (said once, the
    slot dirty). A turn running, the status not read, a judged member's
    tip missing from it, or its forge branch not seen: nothing, and the
    slot stays dirty. The
    mark's turn is the one read before the status (the slot's mark as
    given). *)
val comparison : me:Handle.t -> slot_observed -> comparison

(** Whether the slot's volume may be collected (model 2.3): no hold among
    its needs (not dirty, every member settled at the forge, nothing not
    known). On a clean mark: may [Collecting] be written; on a collecting
    one, the re-read after it: may the volume be destroyed (SH-4 and SH-5
    only, the same holds). *)
val collectable : slot_observed -> bool
