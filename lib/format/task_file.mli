(** [tasks/<xx>/<id>/task.md] (SPEC §7): front matter and the description.
    The id is not stored in the file: it is the name of the task's
    directory. *)

open Coalesce_core

(** Canonical: printing a parsed file gives it back. *)
val print : Task.t -> string

val parse : id:Id.t -> string -> (Task.t, string) result
