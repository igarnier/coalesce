(** Decoding TOML tables into the store's records (SPEC §7), with precise
    error messages. Unknown keys are errors: they are most likely typos in
    a hand edit. A table remembers the keys read from it, so that
    {!finish} can name those nobody read (w32dh5ga: abstract). *)

open Coalesce_core

(** A decoding failure: what is wrong, and where. *)
exception Error of string

(** Raise {!Error} with a formatted message. *)
val fail : ('a, unit, string, 'b) format4 -> 'a

(** "a string", "an integer", ...: for messages. *)
val type_name : Otoml.t -> string

(** A document's top-level key-value pairs. *)
val parse : string -> (string * Otoml.t) list

(** A table being decoded: [what] names it in messages. *)
type table

val table : string -> (string * Otoml.t) list -> table

(** Every key read: an {!Error} naming the first one that was not. *)
val finish : table -> unit

(** The value of key [k], as it is (it counts as read). *)
val find : table -> string -> Otoml.t option

(** The value of key [k], decoded by [f k] (which raises {!Error}); absent:
    [None] ({!opt}), an {!Error} ({!req}). *)
val opt : table -> string -> (string -> Otoml.t -> 'a) -> 'a option

val req : table -> string -> (string -> Otoml.t -> 'a) -> 'a
val string : table -> string -> string
val string_opt : table -> string -> string option

(** An array, each element decoded by [f k]; absent: empty. *)
val list : table -> string -> (string -> Otoml.t -> 'a) -> 'a list

(** {1 Decoders of values, for {!opt}, {!req} and {!list}} *)

(** A result's value, or an {!Error} naming key [k]. *)
val check : string -> ('a, string) result -> 'a

val string_value : string -> Otoml.t -> string
val task_id : string -> Otoml.t -> Id.t
val handle : string -> Otoml.t -> Handle.t
val timestamp : string -> Otoml.t -> Timestamp.t
val date : string -> Otoml.t -> Date.t
val sub_table : string -> Otoml.t -> (string * Otoml.t) list

(** An array of tables ([[k]]), each as its pairs; absent: empty. *)
val table_list : table -> string -> (string * Otoml.t) list list
