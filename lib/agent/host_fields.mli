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

(** [host.sandbox.problems]: the problems reported, by key, space-separated
    (keys hold no space). *)
module Sandbox_problems : sig
  (** The field's name. *)
  val key : string

  val get : Task_view.t -> string list

  (** Set, or unset when empty. *)
  val patch : string list -> Op.patch
end
