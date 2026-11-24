(** The data directory (SPEC §8.1): where the registry, the inboxes and the
    projects' stores live; one server at a time (its lock). *)

type t = private { root : string; mutable lock_fd : Unix.file_descr option }

val v : string -> t
val path : t -> string -> string
val registry_file : t -> string
val inbox_file : t -> Coalesce_core.Handle.t -> string
val project_dir : t -> string -> string
val store_dir : t -> string -> string

(** Where a project's notifications are delivered up to (its cursor). *)
val cursor_file : t -> string -> string

val mkdir_p : string -> unit
val read_file : string -> string option

(** Written whole or not at all (a temporary file, fsynced, renamed). *)
val atomic_write : string -> string -> unit

(** Another server holds the lock (its message says which). *)
exception Locked of string

val lock : t -> unit
val unlock : t -> unit
val random_bytes : int -> string
val hex : string -> string
val random_id : int -> string
