(** Scanning helpers for the parsers of handles, dates and timestamps:
    private to the library (dune's private_modules). *)

val is_digit : char -> bool
val is_lower : char -> bool

(** Whether [s] has [n] digits from [off]. *)
val all_digits : string -> int -> int -> bool

(** The integer of [n] characters of [s] from [off] (digits: checked
    first, with {!all_digits}). *)
val int_at : string -> int -> int -> int
