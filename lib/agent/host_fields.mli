(** The agent host's own fields on a task (SPEC §10.4, the [host.] fields;
    rgt4g15b): every one read and written here, each value by its type,
    so that a write cannot misspell one and a read names every case.

    A value the host does not know (a task file edited by hand before the
    rule that only the host writes them, vsvf20m2) reads as absent; for
    each field, which way that errs is said beside it. Writes are patches,
    for the caller to send (with whatever else it changes). *)

open Coalesce_core
open Coalesce_api
open V1

(** [host.sandbox]: the state of the task's sandbox, as the reconciler
    last set it. Absent: a creation failure may be said again (noise
    only). *)
module Sandbox_state : sig
  type t = Running | Suspended | Refused | Conflict | Failed | Unreadable

  (** The field's name. *)
  val key : string

  val to_string : t -> string
  val get : Task_view.t -> t option

  (** Whether the field's text is [Some] value already (compared as
      written, so that a value it does not know is still replaced). *)
  val is : Task_view.t -> t option -> bool

  (** Set ([Some]) or unset ([None]). *)
  val patch : t option -> Op.patch
end

(** [host.export]: what the export of the task's work gave: the head it
    pushed (hex, 12 digits at least: a full sha now, a 12-character prefix
    from before), nothing to export, or a failure. Absent: not exported,
    so the sandbox is kept and nothing is collected (the safe side). *)
module Export : sig
  type t = Head of string | Nothing | Failed

  val get : Task_view.t -> t option

  (** Its head, if it is one. *)
  val head : Task_view.t -> string option

  (** Whether a recorded head (as {!head} gives it) is [tip]: a full id
      (40 or 64 hex) by equality, a shorter one (an older 12-character
      prefix) as a prefix. A value shorter than 12 hex never is one: it
      reads as absent. *)
  val is_tip : string -> tip:string -> bool

  (** The field and its value, for a patch that sets more. *)
  val set : t -> string * string

  val patch : t -> Op.patch
end

(** [host.export_round]: the review round whose work is pushed. Absent (or
    not a round number): not pushed, so a review waits (the safe side). *)
module Export_round : sig
  val get : Task_view.t -> int option

  (** The task's current round is pushed. *)
  val current : Task_view.t -> bool

  val set : int -> string * string
  val patch : int -> Op.patch
end

(** [host.pr_outcome]: the outcome of the task's pull request already said
    (each said once). Absent: an outcome may be said twice (noise only). *)
module Pr_outcome : sig
  type t = Merged | Closed | Wrong_branch | Moved of int | Conflict of int

  val to_string : t -> string
  val get : Task_view.t -> t option
  val patch : t -> Op.patch
end

(** [host.pr]: the task's pull request, a URL (free-form: no proof of
    anything, 84jyqfmf §2.1). *)
module Pr : sig
  val get : Task_view.t -> string option
  val patch : string -> Op.patch
end

(** [host.workspace]: the root whose sandbox holds the task's work, where
    its first session was opened (twfe5hap). *)
module Workspace : sig
  val get : Task_view.t -> Id.t option
  val patch : Id.t -> Op.patch
end

(** [host.earlier_work]: the head of the task's earlier work (gone from the
    repository) that its agent was told of (76bc52rg). *)
module Earlier_work : sig
  val get : Task_view.t -> string option
  val patch : string -> Op.patch
end

(** [host.acp.session]: the agent's session on the task, an id
    (free-form). *)
module Acp_session : sig
  val get : Task_view.t -> string option
  val patch : string -> Op.patch
  val unset : Op.patch
end

(** [host.sandbox.problems]: the problems reported, by key, space-separated
    (keys hold no space). *)
module Sandbox_problems : sig
  (** The field's name. *)
  val key : string

  val get : Task_view.t -> string list

  (** Set, or unset when empty. *)
  val patch : string list -> Op.patch
end
