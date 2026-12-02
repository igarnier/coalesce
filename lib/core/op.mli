(** Task operations (SPEC §4, O1–O14, O5b). Each operation is a pure
    function from a state to a new state plus the set of tasks it changed.
    The result is always checked against the invariants; an operation that
    would break one is rejected. *)

(** Who acts: a person, or an agent, through its agent host's marked
    client or not ([via_host]). A person marked as a host cannot be said
    (the server refuses such a request, 400). *)
type actor_kind = Human | Agent of { via_host : bool }

type ctx = {
  actor : Handle.t;
  now : Timestamp.t;
  is_member : Handle.t -> bool;  (** member or admin of the project *)
  kind : actor_kind;
}

(** Whether this write may set the host's fields (vsvf20m2): a person's (a
    person has no host), or an agent's through its host's marked client. *)
val host_fields : ctx -> bool

(** Whether the actor may change task [id] (SPEC §4, Rights; qcx8sb59): a
    person always; an agent when it owns [id] or one of its ancestors.
    Each operation applies it to the task it names ({!apply} refuses with
    [Not_yours]), with two exceptions for an agent: adding or removing
    itself as a watcher, on any task; claiming another's task nobody has
    started (todo, ready, without steal). *)
val may_change : ctx -> State.t -> Id.t -> bool

(** The same, outside an operation (an artifact's write): by the actor's
    kind and handle. *)
val may_change_as : actor_kind -> Handle.t -> State.t -> Id.t -> bool

(** A task to create, as its creator asks for it. Its id is not the
    creator's to choose: the server gives one ({!Create}), so a client has
    none to fake (fn442ta6). *)
type create = {
  title : string;
  description : string;
  owner : Handle.t option;  (** defaults to the actor *)
  parent : Id.t option;
  depends_on : Id.Set.t;
  priority : Task.priority option;
  labels : Task.String_set.t;
  due : Date.t option;
  links : Task.link list;
  acceptance : string option;
  watchers : Handle.Set.t;
  fields : string Task.String_map.t;
  reviewers : Handle.Set.t option;
      (** [None]: the server's default, its parent's, or the project's at the
          top level (a7fbb3f9) *)
}

val create :
  title:string ->
  description:string ->
  ?owner:Handle.t ->
  ?parent:Id.t ->
  ?depends_on:Id.Set.t ->
  ?priority:Task.priority ->
  ?labels:Task.String_set.t ->
  ?due:Date.t ->
  ?links:Task.link list ->
  ?acceptance:string ->
  ?watchers:Handle.Set.t ->
  ?fields:string Task.String_map.t ->
  ?reviewers:Handle.Set.t ->
  unit ->
  create

type patch = {
  title : string option;
  description : string option;
  priority : Task.priority option;
  labels : Task.String_set.t option;
  due : Date.t option option;
  links : Task.link list option;
  acceptance : string option option;
  watchers : Handle.Set.t option;
  set_fields : (string * string) list;
  unset_fields : string list;
  reviewers : Handle.Set.t option;
}

val empty_patch : patch

type t =
  | Create of { id : Id.t; task : create }  (** [id]: given by the server, fresh *)
  | Edit of { task : Id.t; patch : patch }
  | Move of { task : Id.t; parent : Id.t option }
  | Dep_add of { dependent : Id.t; prereq : Id.t }
  | Dep_rm of { dependent : Id.t; prereq : Id.t }
  | Start of Id.t
  | Release of Id.t  (** O5c: give back a started task, in_progress -> todo. *)
  | Assign of { task : Id.t; owner : Handle.t; steal : bool }
  | Claim of { task : Id.t; steal : bool }
      (** O5b: assign to the actor and start, atomically. *)
  | Complete of { task : Id.t; force : bool; reason : string option }
      (** With reviewers, submits it for review (In_review), or, once they
          all approved, completes it. *)
  | Review of { task : Id.t; approve : bool }
      (** O13: a reviewer's verdict on a task in review. *)
  | Reopen of { task : Id.t; reason : string }
  | Cancel of { task : Id.t; reason : string }
  | Delete of Id.t
  | Give_up of { task : Id.t; reason : string }
      (** O15: a person gives the task's work up ([hosted]'s work refused,
          given up), saying why: the host stops trying until it is lifted.
          A person's only: an agent is refused whoever owns the task (an
          agent ending its own attempt is its host's refusal, O14). Which
          person (the owner, an agent's sponsor, a project admin) is the
          server's to check. *)
  | Lift of Id.t
      (** O16: a refusal lifted (given up, or the host's or the
          repository's): the work unknown, compared again. Who: as O15. *)
  | Host of { task : Id.t; updates : Hosted.update list }
      (** O14: the agent host's typed writes of its own value (Hosted), in
          order, all or none. Only through a host's marked client: the
          task's owner's host writes anything; a reviewer's or a question's
          answerer's host only the visitor's told keys (adding them); on a
          slot's root (a tree root, or a task others are pinned to), the
          host of a principal owning it or a task under it or pinned to it,
          the sandbox's turn and comparison. Nothing else builds a task's
          [Hosted.t] but this and the owner change ({!Hosted.owner_changed}):
          the setters are the type's, the rights and the edges this
          operation's. *)

(** Its name in revisions and logs ("create", "edit", …). *)
val name : t -> string

(** The task the operation is about. *)
val subject : t -> Id.t

type error =
  | Not_found of Id.t
  | Already_exists of Id.t
  | Not_member of Handle.t
  | Not_owner of { task : Id.t; owner : Handle.t }
  | Host_fields_by_host of Id.t
  | Hosted_right of { task : Id.t; reason : string }
      (** O14: an update the actor's host may not write *)
  | Hosted_stale of { task : Id.t; reason : string }
      (** O14: a compare-and-set whose expected value is no longer the
          value: read again *)
  | Not_yours of { task : Id.t; op : string }
      (** an agent's operation on a task outside the subtrees it owns
          (qcx8sb59) *)
      (** an agent's write of the host's fields, without its host's mark *)
  | Steal_required of { task : Id.t; owner : Handle.t }
  | Not_ready of { task : Id.t; unsatisfied : (Id.t * State.Prereq.t) list }
  | Precondition of { task : Id.t; reason : string; field : string option }
      (** [field]: the request's field it is about, if one (a forced
          completion's missing reason) *)
  | Invariant of Validate.violation list

val pp_error : Format.formatter -> error -> unit

(** The tasks an operation wrote or removed. *)
type change = { upserted : Id.Set.t; deleted : Id.Set.t }

val is_noop : change -> bool

(** The new state and what changed; a no-op leaves the state as it was.
    Every state [apply] and {!leave} hand back has been through the same
    post-rules, then checked (jarb2423): no task leaves done with its
    export state, no task ends with an open question. Nothing else here
    returns a state. *)
val apply : ctx -> State.t -> t -> (State.t * change, error) result

(** C1's wipe (g028244k's model §6; 80f2dfbq, 7b1b): every task's typed
    value ([hosted]) emptied but for the people's decisions in it
    ({!Hosted.wiped}: a give-up kept), for a switch after going back; the
    tasks changed (none: nothing to do). A person's, never an agent's
    ([`Not_a_person]); the server asks for a project admin and every
    agent host of the project stopped. *)
val wipe_hosted : ctx -> State.t -> (State.t * Task.t list, [ `Not_a_person | `Invalid of Validate.violation list ]) result

(** {1 Leaving (SPEC §1.3)} *)

(** [h] leaves the project, or may no longer work on it (removed, made a
    viewer, disabled): the tasks that change, each with what changed (one
    phrase each, for a note on it), and the new state, checked.
    - its open tasks go to [reassign_to], as by assign: a task in review is
      withdrawn, the host's fields dropped. Without [reassign_to],
      [`Holds_tasks] lists them, unless [keep_tasks] (disabled before
      anyone was named: they stay its own, said so);
    - it is no longer a watcher, nor a reviewer (tasks in review settle);
    - questions waiting only on it turn back to their asker; others stop
      waiting on it. *)
val leave :
  ctx ->
  State.t ->
  ?reassign_to:Handle.t ->
  keep_tasks:bool ->
  Handle.t ->
  (State.t * (Task.t * string list) list, [ `Holds_tasks of Id.t list | `Invalid of Validate.violation list ]) result
