(** Text as the model holds it: UTF-8 checks and canonical forms. *)

(** The number of code points, if [s] is valid UTF-8. *)
val utf8_length : string -> int option

val is_valid_utf8 : string -> bool

(** Only whitespace. *)
val is_blank : string -> bool

(** No newline nor carriage return. *)
val is_single_line : string -> bool

(** Canonical form of multi-line text (descriptions, entry bodies,
    reasons): carriage returns are removed, leading and trailing blank lines
    are dropped, and the last line loses its trailing whitespace.
    Indentation is kept. This is what the store format can represent
    exactly (SPEC §7). *)
val normalize_body : string -> string

(** Canonical form of one-line text (titles): trimmed. *)
val normalize_line : string -> string

(** [s] cut to at most [max] bytes, at a character's start, with [marker]
    after it when cut (pgp27de4): the one rule for text from outside that
    must stay bounded (GitHub's errors, its quoted words). *)
val cut : max:int -> marker:string -> string -> string
