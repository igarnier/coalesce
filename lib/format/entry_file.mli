(** [.../entries/<ts>-<rand>.md] (SPEC §5.1, §7). *)

open Coalesce_core

val print : Entry.t -> string

(** Read back as written ({!Coalesce_core.Entry.stored}). *)
val parse : string -> (Entry.t, string) result

(* An entry file's name is its key's ({!Entry.Key.filename}); new ones
   from {!Entry.Key.fresh}. *)
