(** What a task, and its sandbox, need now (g028244k's model, 1.3 and
    1.4): pure functions of one observation, so that every consumer acts
    on the same answer and none decides from a copy. Each function is the
    model's table, one clause a row, the row named; a match on [work] or
    on {!Sandbox_obs.t} has no wildcard, so a new case is a build error
    until a row takes it.

    The agent host's pass acts on them ([Shadow] in the agent library):
    its exports, its pushes, and which volumes may be deleted. *)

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

(** A member's branch in the sandbox: its tip ([None]: no such branch),
    its commits over the base, and [copy]: the tip is reachable from the
    ref of the task's typed work that the mirror keeps ({!val:copy_ref}), in a
    volume other than its pin's (kx0m7ttm, S1). A copy is no occupant
    ({!occupants_of}): a checkout of another task's pushed branch holds
    nothing. Its commits are all reachable from that ref, so collecting a
    volume whose only branches of a task are copies loses nothing of it.
    The ref, not the typed head: a head can outlive its ref (the forge's
    branch deleted after a merge or a close, the fetch pruning it), its
    objects left unreachable until git prunes them. Not known (the ref
    absent or unreadable, the tip never seen): not a copy, an occupant,
    the safe side. *)
type tip = { head : head option; ahead : int; copy : bool }

(** One status read of a running sandbox: [tips], every [coalesce/<task>]
    branch in its volume, a member's or not (a task absent has no branch
    there). [turn_running]: the control plane's [turn_in_progress], or a
    turn this host, or an earlier run of it, still awaits; a comparison is
    made only when it is false. *)
type status = { tips : tip Id.Map.t; turn_running : bool }

(** A slot: a root's work sandbox (whichever principal's host runs it), and
    its members: the tasks whose root it is by today's rule (Workstreams,
    per owner), the occupants recorded on its mark, and the branches with
    commits ahead that its status read found. Private: built with
    {!slot_of} alone, so that no slot misses an occupant ({!Testing} for
    the tests' rows and wrong variants). *)
type slot_observed = private {
  root : V1.Task_view.t;  (** holds the slot's mark *)
  members : V1.Task_view.t Id.Map.t;  (** the root included when it is a task of the slot *)
  sandbox : Sandbox_obs.t seen;
  status : status seen;
  forges : member_forge Lazy.t Id.Map.t;
      (** each member's branch at the forge (SH-4, collectable, the
          comparison), read lazily (80f2dfbq, B2b-2c): forced only by the
          rule that reads it (the comparison's members with export work,
          SH-4's and SH-5's holds on a slot whose volume or sandbox is
          seen: one not known is held without them, 3czxy4ty).
          Each member's reads the pass's one fetch, at most one a pass and
          shared: a failed fetch, memoised for the pass, gives every reader
          the same [Not_known]. Forcing it changes no decision but through
          its value. *)
  strays : Id.Set.t;
      (** the branches in this volume that are none of its members
          (kx0m7ttm, S2): recorded on its mark or found by its status read,
          with commits over the base and no copy, of a task pinned to
          another root, or unpinned and recorded in another volume too,
          this not its root by the rule. Not members: judged by no rule
          here. A stray keeps the volume (SH-4), not the sandbox running
          (but an unpinned task's: [strays_unpinned]); it is said on the
          root ([Stray]), and ended by a person, inside the volume or by a
          reset. *)
  strays_unpinned : Id.Set.t;
      (** of [strays], an unpinned task's: found by a read, it keeps the
          slot dirty ({!val:comparison}), so that its becoming a member by the
          mark alone (its other volume collected) is judged by a
          comparison, never by a clean slot's collection *)
  markless : markless;
      (** the other slots in the host's scope with no mark beside a
          volume, maybe or seen ({!val:markless}) *)
}

(** The markless slots of a host's scope ({!val:markless}): [maybe], a volume
    maybe (a sandbox read not known included); [seen], a volume seen.
    [seen] is within [maybe]: private, so that only {!val:markless},
    {!no_markless} and [Testing.markless] make one. *)
and markless = private { maybe : Id.Set.t; seen : Id.Set.t }

(** A member's forge observation. The contract (L5 of 2b9ae80's review):
    every field the world model fills, the host fills too, through one
    function ([Shadow.member_forge]); [Not_asked] only where the host
    cannot read it. The world must never test a comparison with more
    information than the host gives it. *)
and member_forge = {
  branch : head option seen;
  merged : head option;  (** its pull request merged, at that head (the forge's word for it); [None]: not merged, or at a head not said *)
  copies : copies seen;
      (** where the head its work names is, waiting (L1: found in neither,
          with no branch in the volume read, it is lost) or at the forge
          (merged, the watch ends and its volume is let go); [Not_asked]
          for any other, or where it is not read *)
}

(** Where the head a task's work names is, each "at that tip, or in its
    history" (wjpjt1p1): [mirror], the mirror's pending ref of the task
    (ahead of the value when a stop fell between an export's move of it
    and its record), read for a waiting one only, else [false]; [forge],
    the repository. *)
and copies = { mirror : bool; forge : at_forge }

(** Whether the repository has a head. [Merged]: in the base, or in the
    head its pull request was merged at (in the task's branch too, or not);
    [In_branch]: in the task's branch only. [Merge_not_known]: in neither
    branch, and the merge can't tell (the pull request not read, its merged
    head not said, or a commit the mirror lacks: a squash merge, its branch
    deleted). Then never lost, and pushed or exported all the same: a task
    reopened after such a merge has new work. *)
and at_forge = Merged | In_branch | Not_there | Merge_not_known

(** No branch: no head, nothing ahead. *)
val no_branch : tip

(** A task's branch in a status read: {!no_branch} when it has none (the
    head an export the comparison decides is made at). *)
val tip_of : status -> Id.t -> tip

(** The tasks with commits ahead in a status read, copies left out: its
    occupants. *)
val occupants_of : status -> Id.Set.t

(** The mirror's ref a copy is read against (kx0m7ttm, S1): [Pending],
    the pending ref of the task's branch ([Waiting]: the head exported, the
    push not done); [Pushed], the task's branch as the mirror fetched it
    from the forge ([At_forge], any round). A ref moved past the typed
    head still holds it: still a copy. *)
type copy_ref = Pending | Pushed

(** The ref a branch of [v]'s task in [root]'s volume is read against for
    a copy, by its typed work, for a task pinned to another root only. In
    its pin's volume, with no work pushed or waiting, or unpinned, [None]:
    no copy, nothing read. An unpinned task's volumes are where occupancy
    places it (P3): a copy there would take it off a mark and move it (the
    pass pins it by the marks). *)
val copy_ref : root:Id.t -> V1.Task_view.t -> copy_ref option

(** A slot's observation, its members made here (model 1.3): [by_rule], the
    tasks whose root it is by today's rule; to them, the occupants on the
    root's mark and those of the status read, taken from [views] (an
    occupant not in the views, a task deleted, is dropped: nothing to
    export it to); [forge] gives each member's forge branch.

    Occupancy wins over the tree (P3): a task with no pin, recorded as an
    occupant on one other root's mark, is that slot's member, not this
    one's by the rule. Pinned elsewhere with commits here, or without a
    pin in this volume and recorded in another, and this not its root by
    the rule: a stray ({!strays}), not a member (S2). Without a pin and
    recorded on two other marks: this slot's member only by the rule.
    [markless]: the host's markless slots ({!val:markless}), this one left
    out; required, so that no caller drops the guard by forgetting it. *)
val slot_of :
  markless:markless ->
  root:V1.Task_view.t ->
  by_rule:V1.Task_view.t Id.Map.t ->
  views:V1.Task_view.t Id.Map.t ->
  sandbox:Sandbox_obs.t seen ->
  status:status seen ->
  forge:(Id.t -> member_forge) ->
  unit ->
  slot_observed

(** No markless slot. *)
val no_markless : markless

(** A new work volume's first mark (A11; 80f2dfbq, 7b2a, coalesce-e8's
    finding on dd29b9c): written in one batch on a root with no mark,
    before its sandbox's create makes the volume. Clean at turn 1 with no
    occupants: true whatever the create does, since no turn has run (A4),
    and every way in writes its own [Turn] before a prompt. A create that
    fails leaves a clean mark with no volume, which needs nothing (never a
    loss said of a volume never made); one that succeeds, a clean mark
    beside an empty volume, which its open members hold (SH-4). The only
    [Occupants] not from a status read. *)
val first_mark : Hosted.update list

(** {1 Markless volumes, and the pin (model 1.4, 1.5, A-row)} *)

(** The slots, among those a host may compare, with no mark beside a
    volume. The model assumes there are none (its A-row: every volume of a
    host's label has a mark from its first [Turn]; a [Turn] is written
    before the sandbox is made, [Collected] only after the destroy, and a
    reset keeps the mark), so this is the dynamic check of that
    assumption: a volume left from before the typed value, or made
    outside coalesce. While one may stand in its scope, a comparison
    judges no unpinned [Unknown] member of its host's with no branch
    "nothing to push" (R2), nor any member lost (L1): its work may be in
    that volume. The first comparison of the markless slot itself records
    its occupants, which makes the mark.

    [maybe]: no mark, and a volume seen or the sandbox read not known (a
    failed listing on a slot never worked counts: conservative, a pass
    later). [seen]: no mark and a volume seen, the assumption broken; only
    this one is said ({!to_say}). A fresh slot's mark from its first
    [Turn], with no occupants yet, is a mark: not markless. *)
val markless : slot_observed list -> markless

(** The kind the markless guard is said with, "markless" (as
    [Start_held]): one kind, so it is said once on a member however many
    markless slots there are; the saying names a slot. *)
val markless_kind : Hosted.kind

(** A first prompt of a task with no pin. Occupancy first, as (b): one
    mark in [views] records it, [`Pin r] (its pin there, then the turn
    there); none, or two or more, [`Go], its pin to its root by the rule
    (a): in two volumes, the task starts from its root, and its branches
    in those volumes that are not its root's are strays (S2). Pinned
    already: [`Pinned], nothing to write. *)
val first_prompt : views:V1.Task_view.t Id.Map.t -> V1.Task_view.t -> [ `Pinned | `Go | `Pin of Id.t ]

(** (b): [me]'s tasks with no pin, each recorded as an occupant on exactly
    one root's mark: [Set_pin] to it, the durable form of their
    membership. Two marks: none (its first prompt pins it by the rule). *)
val pins : me:Handle.t -> V1.Task_view.t Id.Map.t -> (Id.t * Hosted.update) list

(** One task's observation, in its slot. *)
type observed = {
  task : V1.Task_view.t;
  slot : slot_observed;
  forge_branch : head option seen;  (** refs/heads/coalesce/<task> in the mirror just fetched; [None]: absent *)
  copies_at : copies seen;  (** where the head its work names is; [Not_asked] unless it waits or is at the forge *)
  pr : Pr_obs.t seen;
  forge : [ `Answering | `Waited_for ];  (** the repository's wait *)
  has_forge : bool;  (** a forge to open pull requests on *)
  now : Timestamp.t;
  notice_after : float;
      (** W-2's delay, in seconds: a push waiting this long is said
          ({!push_notice_after}; the host's configured one, a test's
          shorter: 80f2dfbq, B2b-2a) *)
}

(** Whether a task has export work: done, or in review with its round
    submitted (the tasks [needs] covers, and [comparison] judges). *)
val has_export_work : V1.Task_view.t -> bool

(** {1 What is needed (model 1.4)} *)

(** What is said once; its mark ({!told_key}) is added after the post. *)
type saying =
  | Pushed of head
  | Push_waiting of head
  | Branch_moved of head
      (** the forge's branch moved by another (F-3), to that head; a branch
          moved then deleted is said twice, by design *)
  | Branch_gone of head  (** the forge's branch gone (F-4), the work at that head *)
  | Lost of head option  (** a dirty slot's volume gone outside the host *)
  | Unsettled_member of head option  (** another owner's member, unsettled in this sandbox *)
  | Stray of Id.t
      (** on the root: its volume holds a stray of that task ({!strays}),
          said once by the slot's host, whoever owns the task *)
  | Strays_more  (** on the root: more strays than [Hosted.Told.strays_max], said once *)
  | Markless of { slot : Id.t; seen : bool }
      (** a member's judgement held while that slot may be markless
          ({!val:markless}): said as [Start_held markless], and only when
          [seen] *)
  | Work_lost of head  (** the task's work at that head found nowhere (L1): refused, lost; a lift takes it back *)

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

(** The forge watch over a task at the forge ended (B4a): [merged] (the
    caller's word for it: {!type:at_forge}'s, which the host reads from its
    mirror with no fetch), or F-4 said. Its forge is then not read for its
    rows; merged, its review's round is still recorded (F-5, vysgc915). *)
val watch_ended : V1.Task_view.t -> merged:bool -> bool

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

(** The turn at which a person's reset of the slot's volume is under way,
    if it is (model 2.3): held, only a reset ends it. *)
val resetting_at : slot_observed -> int option

(** Whether a member is settled at the forge (SH-4): nothing to push, or
    at the forge with its head seen in the forge's branch, or merged,
    others' commits on top or not (vysgc915). *)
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
    otherwise, which keeps the round recorded). [lost] (default false):
    its waiting head is in neither the mirror nor the forge (L1); with no
    branch for it in the volume read, the work is then lost ([Refused]
    [Lost]); a recorded waiting head with no branch is never "nothing to
    push" (K-3 needs a branch). Pure. *)
val compare :
  ?lost:bool -> Hosted.work -> tip:tip -> forge_branch:head option -> round:Hosted.round option ->
  [ `Same | `Update of Hosted.work | `Export ]

(** A comparison of a slot as a whole: what this host writes ([updates], on
    its own members only), exports ([exports]), the members that hold the
    slot unsettled, each with its saying, told or not ([unsettled]: what
    is left to say of them is {!to_say}'s), and whether the slot's mark may
    be written clean ([mark]): [`Compared turn] only when every member
    with export work, whoever owns it, came out [`Same] or was updated
    here; else [`Stays_dirty]. Nothing at all while a turn runs. *)
type comparison = {
  updates : (Id.t * Hosted.update) list;
  exports : Id.t list;
  unsettled : (Id.t * saying) list;
  occupants : (int * Id.Set.t) option;
      (** [Hosted.Occupants] to write, at the mark's turn as read: whenever
          the status was read with no turn running, clean or not, before
          [Compared] in the same batch *)
  mark : [ `Compared of int | `Stays_dirty ];
}

(** The slot's comparison by host [me] (model 1.4), from the status read
    ([slot.status]) and each member's forge branch ([slot.forges]). Judges
    every member with export work, whoever owns it; writes only [me]'s.
    A member without export work (open, reopened, cancelled) whose value
    names a head (nothing to push, waiting, at the forge, refused by the
    host or the repository at a head) is held to it: its branch left it,
    [me]'s is written [Unknown], another's is unsettled (said once, the
    slot dirty). A member absent from the status has no branch there. A
    turn running or the status not read: nothing at all. A judged
    member's forge branch not seen: nothing judged, the slot dirty, the
    occupants still recorded. The mark's turn is the one read before the
    status (the slot's mark as given). With them, the volume's strays as
    this read finds them (S2): said on the root ([Stray], at most
    [Hosted.Told.strays_max] marks, [Strays_more] past it, in
    [unsettled]), and the root's marks of strays no longer found taken
    back ([Remove_told] in [updates]); they keep nothing dirty. *)
val comparison : me:Handle.t -> slot_observed -> comparison

(** What a comparison leaves to say: its [unsettled] members whose saying
    is not told yet (their told marks, read in [slot.members], a stray's
    on [slot.root]). With the [Say] needs of {!needs} and {!slot_needs},
    the only reads of the told marks for what is said.

    The invariant (R1 of the review of ae05112): a verdict never reads the
    told marks, and {!val:releasable} holds only when every unsettled entry
    but a stray's is another owner's member (markless entries hold the
    slot). {!val:comparison}'s [mark], [updates] (but the strays' marks
    taken back) and [unsettled], {!val:releasable}, {!val:last_read} and
    {!sweep_again} are the same whether a saying was told or not; a told
    mark lost only makes it said again. *)
val to_say : slot_observed -> comparison -> (Id.t * saying) list

(** Whether the slot's volume may be collected (model 2.3): no hold among
    its needs (not dirty, every member settled at the forge, nothing not
    known). On a clean mark: may [Collecting] be written; on a collecting
    one, the re-read after it: may the volume be destroyed (SH-4 and SH-5
    only, the same holds). *)
val collectable : slot_observed -> bool

(** SH-1's release (80f2dfbq, 7a; H1 of coalesce-61's review): whether a
    running sandbox of a host may go, from the slot as read and its
    comparison [c] by that host at that read. Not while a turn runs or the
    status was not read. Yes when the slot was read clean; or when the
    comparison marks it clean with nothing to export (its updates written
    first, as every caller does); or when nothing of [me]'s is left to write, export or
    mark and only another owner's unsettled member keeps it dirty, and no
    markless guard stands (it says nothing here, and lifts). Every
    unsettled entry but a stray's must be another owner's member: a
    markless entry holds the slot (R1 of the review of ae05112). A stray
    holds the volume, not the sandbox (S2): a person ends it by an attach
    (its [Turn] makes the slot dirty, so read again) or a reset. [due]
    (default: every one): the exports the caller will make; one it will
    not holds nothing, and a slot kept dirty only by those is released.
    Else no: something of [me]'s is due, or an input is not known. Pure: the
    caller adds what only it knows (its writes taken). *)
val releasable : ?due:(Id.t -> bool) -> slot_observed -> comparison -> bool

(** What {!val:comparison} and {!val:releasable} read of a slot to reach their
    verdict, but the status (only a read of its running sandbox gives it,
    and it changes only in a turn, which moves the mark's turn): the
    root's mark, each member's owner, typed work, pin, round, effective
    status, forge branch and merge, the strays and the host's markless
    slots (the review of the world change, C2). *)
type inputs

val inputs : slot_observed -> inputs

(** The sweep's record of a read that left something waiting on others
    (another owner's unsettled member): its {!val:inputs}
    then; [None] when it left nothing. *)
type last_read = inputs

val last_read : slot_observed -> comparison -> last_read option

(** Whether the sweep (SH-2) may make the slot's sandbox again: whether
    {!val:comparison} and {!val:releasable} would read anything different now
    from the record (a forge branch not known now counting as unchanged).
    With no record, yes. *)
val sweep_again : slot_observed -> last_read option -> bool

(** A host's last verdict on a slot: the mark's turn it was made at,
    whether the sandbox may go ({!val:releasable}), whether a read of the
    sandbox made it, and what that read left waiting on others. *)
type verdict = { at : int; releasable : bool; read : bool; seen : last_read option }

(** Whether a slot's sandbox that is down (suspended, or ended) is started
    again for the host's own sake, to be read (qvrt4rt7); if not, it stays as
    it is, which no turn can change. [rows]: what this host's tasks there
    need ({!needs}); [compared]: whether a comparison was made with the values
    they have now. Yes for an export; for a comparison not made yet; and for
    a dirty slot, unless the last verdict was a release, at this turn, by a
    read that left something waiting on others, all of it as it was
    ({!sweep_again}). Never for a clean slot otherwise, nor while it is
    collected or reset. *)
val wakes : slot_observed -> rows:need list -> compared:bool -> verdict option -> bool

(** {1 For tests only} *)

module Testing : sig
  (** A slot as given, its members not made by {!slot_of}: for the rows'
      unit tests and the world model's wrong variants. Never in a host. *)
  val unchecked_slot :
    ?strays:Id.Set.t ->
    ?markless:markless ->
    root:V1.Task_view.t ->
    members:V1.Task_view.t Id.Map.t ->
    sandbox:Sandbox_obs.t seen ->
    status:status seen ->
    forges:member_forge Id.Map.t ->
    unit ->
    slot_observed

  (** Markless slots as given, [seen] added to [maybe] (so [seen] is
      within it). *)
  val markless : maybe:Id.Set.t -> seen:Id.Set.t -> markless

  (** That slot with some of its parts replaced, unchecked. *)
  val unchecked :
    ?root:V1.Task_view.t ->
    ?members:V1.Task_view.t Id.Map.t ->
    ?sandbox:Sandbox_obs.t seen ->
    ?status:status seen ->
    ?forges:member_forge Id.Map.t ->
    ?strays:Id.Set.t ->
    ?markless:markless ->
    slot_observed ->
    slot_observed
end
