(** Task operations (SPEC §4, O1–O13, O5b). Each operation is a pure
    function from a state to a new state plus the set of tasks it changed.
    The result is always checked against the invariants; an operation that
    would break one is rejected. *)

type ctx = {
  actor : Handle.t;
  now : Timestamp.t;
  is_member : Handle.t -> bool;  (** member or admin of the project *)
}

type create = {
  id : Id.t;  (** chosen by the caller; must be fresh *)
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
  id:Id.t ->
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
  | Create of create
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

(** Its name in revisions and logs ("create", "edit", …). *)
val name : t -> string

(** The task the operation is about. *)
val subject : t -> Id.t

type error =
  | Not_found of Id.t
  | Already_exists of Id.t
  | Not_member of Handle.t
  | Not_owner of { task : Id.t; owner : Handle.t }
  | Steal_required of { task : Id.t; owner : Handle.t }
  | Not_ready of { task : Id.t; unsatisfied : (Id.t * State.Prereq.t) list }
  | Precondition of { task : Id.t; reason : string }
  | Invariant of Validate.violation list

val pp_error : Format.formatter -> error -> unit

(** The tasks an operation wrote or removed. *)
type change = { upserted : Id.Set.t; deleted : Id.Set.t }

val is_noop : change -> bool

(** The new state and what changed; a no-op leaves the state as it was. *)
val apply : ctx -> State.t -> t -> (State.t * change, error) result

(** {1 For the store's multi-task changes (leaving)} *)

(** A task in review whose reviewers changed (SPEC §3.2): verdicts of
    former reviewers dropped; with no reviewer left, back to its owner;
    every one left approving (and no pull request to merge), done. *)
val review_settled : ctx -> Task.t -> Task.t

(** A task's owner changes (assign, a steal, a reassignment when its owner
    leaves): its host fields, the previous owner's host's state, are
    dropped; a submission, its owner's, is withdrawn (SPEC §3.2, 84jyqfmf
    §3.1). *)
val change_owner : ctx -> Task.t -> Handle.t -> Task.t
