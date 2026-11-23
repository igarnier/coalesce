(** [.../entries/<ts>-<rand>.md] (SPEC §5.1, §7). *)

open Coalesce_core

val print : Entry.t -> string

(** Read back as written ({!Entry.stored}). *)
val parse : string -> (Entry.t, string) result

(** A name of the entry files' form. *)
val is_filename : string -> bool

(** File name for an entry: [<ts>-<suffix>.md]. Filenames must sort in
    posting order (SPEC §5.1), so [existing] (the names already in the
    entries directory) constrains the suffix to be greater than the
    suffixes of entries from the same second. It is otherwise random, so
    that entries created on different branches do not collide. *)
val filename : ?existing:string list -> Entry.t -> Random.State.t -> string
