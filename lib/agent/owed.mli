(** What a principal owes on tasks, and who of its own would see to it
    (SPEC §10.4, Reviews; Questions on others' tasks): one statement of
    each rule, pure over a lookup of task views, for the reconciler (the
    views it has) and the host (the server, task by task). *)

open Coalesce_core
open Coalesce_api
open V1

type lookup = Id.t -> Task_view.t option

(** Neither done nor cancelled, itself or by its subtasks. *)
val open_ : Task_view.t -> bool

(** The principal owns it. *)
val mine : me:Handle.t -> Task_view.t -> bool

(** The task is open and its question waits on [me]. *)
val asked : me:Handle.t -> Task_view.t -> bool

(** Another's task on which [me] owes this round's verdict. *)
val awaiting_verdict : me:Handle.t -> Task_view.t -> bool

(** This round's work pushed by its host (the typed work at the forge,
    its round the task's): the only signal that an agent's round is there
    to review. *)
val pushed : Task_view.t -> bool

(** A review [me] does now: a verdict owed on a leaf whose round's work is
    {!pushed} (the branch to review exists), or which no host will push
    ([expects_push] false, {!Push_expected}: a person's task, a project
    without a repository; e576j2md). Every caller says what it passes; one
    that cannot know passes [fun _ -> true] (no review without the
    branch). *)
val reviews : expects_push:(Task_view.t -> bool) -> me:Handle.t -> Task_view.t -> bool

(** The first task at or above [id] that is [me]'s own, open, with a
    session recorded (its typed [session]): the session that would see to
    what comes for [id], live or resumed. *)
val recorded_session : me:Handle.t -> lookup -> Id.t -> Task_view.t option

(** [me] owes an answer on this task: asked there, not its own, not one it
    {!reviews} (that review covers it; once its verdict is given, what is
    left is owed; a round never pushed gets no review, so the question is
    owed), and no recorded session of its own above it. *)
val owes_answer : review_runs:(Task_view.t -> bool) -> me:Handle.t -> lookup -> Task_view.t -> bool
(** [review_runs]: whether a review of it can still run ({!reviews} for
    the reconciler; the host also excludes a review it gave up). *)
