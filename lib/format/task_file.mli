(** [tasks/<xx>/<id>/task.md] (SPEC §7): front matter and the description.
    The id is not stored in the file: it is the name of the task's
    directory. *)

open Coalesce_core

(** Canonical: printing a parsed file gives it back. *)
val print : Task.t -> string

(** Why a file is not a task: it does not parse ([Syntax]), or its fields
    make no state (fn442ta6: [Refused], with the violations Validate gave
    such a record before the type, I1, I7, I8 or I10, their codes and texts
    unchanged). *)
type error = Syntax of string | Refused of Invariants.violation list

val error_to_string : error -> string

(** [resolve_waiting ~by ~since given]: the key of the question a waiting
    is on, from its [waiting_entry] ([given]) if the file has one (a file
    written before it existed has none): checked, or found, by the store
    against the task's log. By default, the given one, and none is an
    error. *)
val parse :
  ?resolve_waiting:(by:Handle.t -> since:Timestamp.t -> Entry.Key.t option -> (Entry.Key.t, string) result) ->
  id:Id.t ->
  string ->
  (Task.t, error) result
