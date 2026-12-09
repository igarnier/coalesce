(** Directories made as a path needs them (5bmqx0tx). *)

(** [make path]: [path] and its missing parents made, each with mode 0700 (less
    the umask). A directory that exists anywhere on the path is left as it is,
    its mode too; one reached through a link counts. A path that exists and
    isn't a directory (a file, a link to nothing) is an [Error], as is any
    other failure: it names the path and the system's reason. A directory
    made meanwhile by another process is no error. *)
val make : string -> (unit, string) result
