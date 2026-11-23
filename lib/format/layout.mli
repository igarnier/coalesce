(** Paths inside a store (SPEC §7). Paths are relative, '/'-separated. *)

open Coalesce_core

(** [coalesce.toml], at the root. *)
val project_file : string

(** [tasks/<xx>/<id>]: a task's directory, its entries and artifacts in it. *)
val task_dir : Id.t -> string

(** [tasks/<xx>/<id>/task.md]. *)
val task_file : Id.t -> string

val entries_dir : Entry.target -> string
val artifacts_dir : Entry.target -> string

(** What a path of the store is. *)
type kind =
  | Project_file
  | Task_file of Id.t
  | Entry of Entry.target * string  (** file name *)
  | Artifact of Entry.target * string  (** path relative to the artifacts dir *)
  | Unknown

val classify : string -> kind

(** An artifact path given by a user must stay inside the artifacts
    directory. *)
val valid_artifact_path : string -> bool
