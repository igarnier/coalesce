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

(** {1 Scanning helpers} for the parsers of handles, dates and timestamps. *)

val is_digit : char -> bool
val is_lower : char -> bool

(** [all_digits s off n]: the [n] characters of [s] from [off] are digits. *)
val all_digits : string -> int -> int -> bool

(** [int_at s off n]: the number those characters write. *)
val int_at : string -> int -> int -> int

val is_blank_line : string -> bool
