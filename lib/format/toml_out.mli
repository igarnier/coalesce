(** Canonical TOML printing (SPEC §7): fixed key order, sets sorted, one
    array element per line, LF line endings. Only the shapes the store
    uses. A document is built by appending to an abstract buffer
    (w32dh5ga). *)

(** A TOML basic string, quoted and escaped. *)
val string : string -> string

(** A key, bare when it may be, quoted otherwise. *)
val key : string -> string

(** A document being printed. *)
type t

val create : unit -> t
val contents : t -> string

(** [k = v], [v] already TOML (an integer, a quoted string, ...). *)
val raw : t -> string -> string -> unit

(** [k = "s"]. *)
val str : t -> string -> string -> unit

(** [k = "s"] when present. *)
val str_opt : t -> string -> string option -> unit

(** [k = [ ... ]], one element a line; nothing when empty. *)
val str_list : t -> string -> string list -> unit

(** A [[name]] table header. *)
val section : t -> string -> unit

(** A [[[name]]] array-of-tables header. *)
val array_section : t -> string -> unit
