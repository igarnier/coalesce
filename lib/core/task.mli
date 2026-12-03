(** Stored task records (SPEC §3.1, §3.2). *)

module String_set : Set.S with type elt = string
module String_map : Map.S with type key = string

(** {1 Values of the fields} *)

(** Stored status. Leaves use [Todo | In_progress | In_review | Done |
    Cancelled]; internal tasks use [Open | Cancelled] (invariant I5).
    [In_review]: submitted, waiting on its reviewers (SPEC §3.2). *)
type status = Todo | In_progress | In_review | Done | Cancelled | Open

val status_to_string : status -> string
val status_of_string : string -> (status, string) result

(** Done or cancelled: [closed_at] and [closed_by] are set (I7). *)
val is_closed_status : status -> bool

type priority = P0 | P1 | P2 | P3

val default_priority : priority
val priority_to_string : priority -> string
val priority_of_string : string -> (priority, string) result

type link_rel = Commit | Pr | Issue | File | Url | Other

val link_rel_to_string : link_rel -> string
val link_rel_of_string : string -> (link_rel, string) result

(** A rel's place, by an exhaustive match: a new rel gets one, and the
    core test then requires it in {!link_rels}. *)
val link_rel_index : link_rel -> int

(** Every rel, in {!link_rel_index}'s order. *)
val link_rels : link_rel list

type link = { rel : link_rel; target : string }
type closure = { at : Timestamp.t; by : Handle.t }

(** Whose turn it is in an open discussion: those it waits on ([On]), or
    its asker ([By]). *)
type turn = On | By

val turn_to_string : turn -> string
val turn_of_string : string -> (turn, string) result

(** An open question on the task (SPEC §5.1), the start of a discussion:
    [by] asked it at [since], of [on], offering [choices]. Replies pass the
    [turn] between [on] and [by] until the question is closed. *)
type waiting = {
  on : Handle.Set.t;
  by : Handle.t;
  since : Timestamp.t;  (** the question's time: its entry's (the time in [entry]) *)
  entry : Entry.Key.t;  (** the question's entry in the task's log (its identity), asked at [since] *)
  turn : turn;
  choices : string list;
}

(** The principals whose turn it is. *)
val waiting_for : waiting -> Handle.Set.t

(** A reviewer's verdict in the current round (SPEC §3.2, review). *)
type verdict = { reviewer : Handle.t; approve : bool; at : Timestamp.t }

(** A task's status with what it carries (fn442ta6): a closure exactly when
    done or cancelled (I7), a reason where SPEC requires one (I8), a forced
    completion's prerequisites only on a task in review, done or cancelled
    (I1), a cascade's ancestor only on a cancelled task (I10). These four
    rules are the type's, not checks. Verdicts, the round and the reviewers
    outlive a review and stay the task's own fields (checked by Validate,
    I9). *)
module Stored : sig
  (** A forced completion: the unsatisfied prerequisites it went past (at
      least one) and why (I8: a reason, not blank). Private: made only by
      {!forced}, so both hold by construction. *)
  type forced = private { over : Id.Set.t; reason : string }

  (** [None] when [over] is empty or [reason] blank. *)
  val forced : over:Id.Set.t -> reason:string -> forced option

  (** Why a completion or a submission was made as it was. [Note]: a
      reason given for a completion that needed none (an older Op kept it;
      ba0yx3ht may keep it again). On the wire ([close_reason],
      [forced_over]) the force's reason or the note, never both: a
      non-empty [forced_over] makes [Forced], an empty one with a reason
      [Note], neither [Plain]. *)
  type reason = Plain | Note of string | Forced of forced

  (** What each transition drops (op.ml): leaving review for its owner
      (changes requested, a withdrawal, a new owner, no reviewer left)
      drops its [reason]; the last approval carries it to [Done]; a reopen
      drops the closure and the reason; a cancellation records its own
      reason, and keeps the prerequisites a forced submission had gone
      past ([over], a record of what happened, not a second force: that
      submission's reason is lost to the cancellation's). *)
  type t =
    | Todo
    | In_progress
    | Open
    | In_review of { reason : reason }
    | Done of { closure : closure; reason : reason }
    | Cancelled of { closure : closure; reason : string; via : Id.t option; over : Id.Set.t }

  val status : t -> status
end

(** {1 Tasks} *)

type t = {
  id : Id.t;
  title : string;
  description : string;
  owner : Handle.t;
  parent : Id.t option;
  depends_on : Id.Set.t;
  state : Stored.t;  (** its status, and what the status carries (fn442ta6) *)
  priority : priority;
  labels : String_set.t;
  due : Date.t option;
  links : link list;
  acceptance : string option;
  watchers : Handle.Set.t;
  fields : string String_map.t;  (** the user's, and the agent host's ({!Host}) *)
  created_at : Timestamp.t;
  created_by : Handle.t;
  waiting : waiting option;
  reviewers : Handle.Set.t;  (** with reviewers, done once they all approve *)
  verdicts : verdict list;  (** of the current round: one per reviewer at most *)
  round : int;  (** submissions for review so far *)
  hosted : Hosted.t;  (** the agent host's own state ({!Hosted}): written by [Op.Host] alone *)
}

val make :
  id:Id.t ->
  title:string ->
  description:string ->
  owner:Handle.t ->
  created_at:Timestamp.t ->
  created_by:Handle.t ->
  ?parent:Id.t ->
  ?depends_on:Id.Set.t ->
  ?state:Stored.t ->
  ?priority:priority ->
  ?labels:String_set.t ->
  ?due:Date.t ->
  ?links:link list ->
  ?acceptance:string ->
  ?watchers:Handle.Set.t ->
  ?fields:string String_map.t ->
  ?waiting:waiting ->
  ?reviewers:Handle.Set.t ->
  ?verdicts:verdict list ->
  ?round:int ->
  ?hosted:Hosted.t ->
  unit ->
  t

(** {1 Review (SPEC §3.2)} *)

(** The reviewers whose approval it needs: never its owner, who does not
    review its own work, even when listed (e.g. the project's reviewers,
    copied to a task one of them owns). *)
val effective_reviewers : t -> Handle.Set.t

(** Its stored status. Read through this, not the record's field
    (fn442ta6): the field becomes a typed state, of which this is the
    plain status. *)
val status : t -> status

(** {2 Its closed state}

    Read through these, not the record's fields (fn442ta6): the fields
    become a typed status, and these keep their meaning. *)

(** When and by whom it was closed: done or cancelled (I7). *)
val closed : t -> closure option

(** A forced completion's reason (done, or in review submitted forced),
    or a cancellation's. *)
val close_reason : t -> string option

(** The ancestor whose cancellation cascaded to it (I10). *)
val cancelled_via : t -> Id.t option

(** The prerequisites a forced completion went past (done, or in review
    submitted forced); empty otherwise. *)
val forced_over : t -> Id.Set.t

(** Why a record's flat fields (as the task file and the API carry them)
    make no state: Validate's per-task rules on them before the type,
    mapped to its violations by {!Invariants.of_flat_error}. *)
type flat_error =
  | Misplaced of { field : string; reason : string }  (** I1 *)
  | Closure_mismatch  (** I7 *)
  | Missing_close_reason  (** I8 *)
  | Cancelled_via_not_cancelled of Id.t  (** I10 *)

(** The state the flat fields describe, or every rule they break. *)
val state_of_flat :
  status:status ->
  closed:closure option ->
  close_reason:string option ->
  cancelled_via:Id.t option ->
  forced_over:Id.Set.t ->
  (Stored.t, flat_error list) result

(** Every reviewer approves in the current round. *)
val approved : t -> bool

(** The reviewers who have no verdict in the current round (none unless in
    review). *)
val awaiting_review : t -> Handle.Set.t

(** Waits for its pull request's merge to be done ([host.pr] is set).
    [host.pr]: written by the owner's host when it finds or opens the
    change (F-2); read by core alone, to hold an approved task in review
    until its host merges it; dropped on an owner change and on leaving
    done. The server's one fact that a pull request exists (the forge is
    host configuration it can't see): 80f2dfbq, B6a. *)
val awaits_merge : t -> bool

(** The agent host's state between its runs (SPEC §10.4, 84jyqfmf §3.1):
    fields under the reserved prefix [host.], written only by the task's
    owner (its host acts as it), dropped when the owner changes, never by a
    push. *)
module Host : sig
  val prefix : string
  val is_key : string -> bool

  val pr : string  (** the task's pull request: its merge closes the task *)
  val pr_outcome : string
  val export : string
  val export_round : string

  (** The root whose sandbox holds the task's work: where its session was
      first opened (twfe5hap). The sandbox's own state: kept when the task
      leaves done, dropped by an owner change, as every host field. *)
  val workspace : string

  (** The head of the task's earlier work, gone from the repository (merged
      or dropped), that its agent was told of, so that it is told once a
      round (76bc52rg). Set while the task is not done, so not export state
      (W5 would warn); dropped with it when the task leaves done again, and
      by an owner change, as every host field. *)
  val earlier_work : string
  val acp_session : string
  val sandbox : string
  val sandbox_problems : string

  (** The names before the prefix (renamed once in the live stores at the
      upgrade, 2026-11-23), old name first: only the agent's edit tool
      still refuses them, for sessions that learned them earlier. Elsewhere
      they are ordinary field names. *)
  val legacy : (string * string) list

  (** What an agent may write only through its host's marked client
      (vsvf20m2), and its tools never: [is_key], and the [legacy] names. *)
  val reserved : string -> bool

  (** The user's fields only. *)
  val drop : 'a String_map.t -> 'a String_map.t

  (** The host's fields only. *)
  val only : 'a String_map.t -> 'a String_map.t

  (** A push not done yet (t56b6ag3): the work exported, its push failed
      for a reason that may pass, tried again. Set beside no [export]. *)
  val export_pending : string

  (** The fields that say the task's work was pushed (or is being pushed)
      and what became of its pull request: [export], [export_round],
      [export_pending], [pr], [pr_outcome]. True of the work as it was when
      done (22he4gt9). *)
  val export_state : string list

  (** [export_pending]'s value: since when (the first failure), and what a
      retry does. [Sandbox]: the work never reached the host's mirror, so
      exported again from the sandbox. [Mirror]: the mirror's branch was
      moved to [head] (for a task in review, its round [round]), so pushed
      from there, and exactly that recorded. [told]: the sponsor was told.
      One line, "since=… stage=… [head=… [round=…]] [told]"; a value that
      does not read so is [None]. *)
  module Export_pending : sig
    type stage = Sandbox | Mirror of { head : string; round : int option }
    type t = { since : Timestamp.t; stage : stage; told : bool }

    val to_string : t -> string
    val of_string : string -> t option
    val get : string String_map.t -> t option
  end

  val has_export_state : 'a String_map.t -> bool

  (** A transition that drops host fields, each with the fields it drops:
      - [Owner_change] (assign, a steal, a reassignment): all of them, the
        previous owner's host's state;
      - [No_longer_done] (the task's effective status was done and is not:
        a reopen, or a descendant's reopen, a new child, a move in or out):
        {!export_state}, and {!earlier_work}. The sandbox's own state ([sandbox],
        [sandbox.problems], [acp.session]) stays. *)
  type transition = Owner_change | No_longer_done

  val dropped_by : transition -> 'a String_map.t -> 'a String_map.t
end

(** {1 Well-formedness (SPEC §3.1)} *)

val is_valid_label : string -> bool
val is_valid_field_key : string -> bool

(** In code points. *)
val max_title_length : int

(** {1 Equality} *)

val equal : t -> t -> bool
val equal_verdict : verdict -> verdict -> bool
val equal_waiting : waiting option -> waiting option -> bool
