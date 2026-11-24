(** Visits: sessions on others' tasks, a review or an answer (SPEC §10.4,
    Reviews; Questions on others' tasks). What each owes, and its bounds:
    a turn that ends with it still owed gets one more prompt, then the host
    ends the visit (and says so); a question gets at most {!max_starts}
    answer visits. The counts are in memory: a restart of the host gives a
    fresh allowance. *)

open Coalesce_core
open Coalesce_api
open V1

(** What a visit owes: this round's verdict; or a reply to this question
    (known by its entry in the task's log), asked by [asker]. *)
type verdict = { task : Id.t; round : int }
type reply = {
  task : Id.t;
  question : Entry.Key.t;  (** the question's entry in the task's log: its identity *)
  asker : Handle.t;
  others_asked : bool;  (** others are asked too: the question is not only this principal's to answer *)
}
type owed = Verdict of verdict | Reply of reply

(** This round's verdict, if [me] owes it on the task. *)
val verdict_owed : me:Handle.t -> Task_view.t -> verdict option

(** A reply to the task's question, if it waits on [me]. *)
val reply_owed : me:Handle.t -> Task_view.t -> reply option

(** What a session of that kind still owes on the task, if anything (its
    own task's sessions owe nothing here). *)
val owed : me:Handle.t -> Sessions.kind -> Task_view.t -> owed option

val task_of : owed -> Id.t

(** The turns a visit gets with what it owes still owed: the first, and
    one more prompted. *)
val max_turns : int

(** The answer visits one question gets. *)
val max_starts : int

type t

val create : unit -> t

(** Whether a visit may start for it: not given up and, for a question,
    fewer than {!max_starts} visits so far. *)
val may_start : t -> owed -> bool

val started : t -> owed -> unit

(** A turn ended with it still owed: [`Again] (prompt once more), or
    [`Give_up] (end the visit, and say so). *)
val turn_ended : t -> owed -> [ `Again | `Give_up ]

(** Recorded once the host has said so (its post succeeded): no visit
    starts for it again. *)
val gave_up : t -> owed -> unit

val given_up : t -> owed -> bool

(** The posts the host makes about one thing owed (turning a question
    back, a review's note): at most {!max_said}, whatever the server does
    with the turn after them. *)
val max_said : int

(** Once the cap is reached, the thing owed counts as given up although
    nothing was said that time (the host has said it enough). *)
val may_say : t -> owed -> bool
val said : t -> owed -> unit
