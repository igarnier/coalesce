(** The task state of one project at one revision, with reverse indexes and
    derived information (SPEC §3.3, §3.4).

    States are immutable values. Derived data (effective statuses) is
    computed lazily, once per state value.

    Functions are total on invalid states (dangling references, parent
    cycles), so a broken store can still be inspected: a missing parent is
    treated as no parent, and the parent walk stops on a cycle. *)

type t

val empty : t

val of_tasks : Task.t list -> t
(** If several tasks share an id, the last one wins. *)

val add : t -> Task.t -> t
(** Insert, or replace the task with the same id. *)

val remove : t -> Id.t -> t

val tasks : t -> Task.t Id.Map.t
val size : t -> int
val find : t -> Id.t -> Task.t option
val get : t -> Id.t -> Task.t
(** Raises [Not_found] without such a task. *)

val mem : t -> Id.t -> bool

val children : t -> Id.t -> Id.Set.t
val dependents : t -> Id.t -> Id.Set.t
(** Tasks that list the given id in their [depends_on]. *)

val is_leaf : t -> Id.t -> bool

val parent : t -> Id.t -> Id.t option
(** The parent, if it exists in the state. *)

val ancestors : t -> Id.t -> Id.t list
(** Nearest first. Stops at a missing parent or on a parent cycle. *)

val descendants : t -> Id.t -> Id.t list
(** All tasks strictly below, in depth-first order. *)

val roots : t -> Id.t list
(** Tasks without an existing parent. *)

val eff : t -> Id.t -> Eff.t
(** Effective status. Raises [Not_found] without such a task. *)

module Prereq : sig
  type t =
    | Satisfied  (** effectively done *)
    | Pending
    | Broken  (** effectively cancelled *)
    | Missing  (** dangling reference; blocks like [Broken] *)

  val to_string : t -> string
end

val prereqs : t -> Id.t -> (Id.t * Prereq.t) list
(** Effective prerequisites: the union of [depends_on] over the task and its
    ancestors, sorted by id. *)

module Readiness : sig
  type t = Ready | Blocked | Broken

  val to_string : t -> string
  val of_string : string -> t option
end

val readiness : t -> Id.t -> Readiness.t option
(** [None] unless the task is a non-terminal leaf. [Broken] wins over
    [Blocked]. *)

val resolve_prefix : t -> string -> (Id.t, [ `Not_found | `Ambiguous of Id.t list ]) result
