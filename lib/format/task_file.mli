(** [tasks/<xx>/<id>/task.md] (SPEC §7): front matter and the description.
    The id is not stored in the file: it is the name of the task's
    directory. *)

open Coalesce_core

(** Canonical: printing a parsed file gives it back. *)
val print : Task.t -> string

(** [resolve_waiting ~by ~since given]: the key of the question a waiting
    is on, from its [waiting_entry] ([given]) if the file has one (a file
    written before it existed has none): checked, or found, by the store
    against the task's log. By default, the given one, and none is an
    error. *)
val parse :
  ?resolve_waiting:(by:Handle.t -> since:Timestamp.t -> Entry.Key.t option -> (Entry.Key.t, string) result) ->
  id:Id.t ->
  string ->
  (Task.t, string) result
