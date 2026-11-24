(** Untrusted text, made safe to show (n230e9a9): what reaches a terminal,
    an agent's prompt or context, or a one-line value of the web UI goes
    through here, and the functions that write there take a {!t}, not a
    string, so that nothing from the board reaches them raw.

    Escaped, as a visible [⟨U+XXXX⟩] (or [⟨xNN⟩] for a byte that is not
    UTF-8):
    - control characters: C0 (in {!block}, newline and tab kept), DEL, C1;
    - line breaks other than newline: carriage return, vertical tab, form
      feed, U+0085, U+2028, U+2029;
    - every Default_Ignorable_Code_Point (Unicode's property): bidi
      controls, zero-width characters and joiners, variation selectors,
      Unicode tag characters (U+E0000–E007F, invisible to a person and read
      by a model), and the rest. None is kept: each can hide text from a
      person, and variation selectors and tags can carry hidden data, so
      safety comes before rendering (emoji sequences and some scripts show
      their joiners as escapes). *)

type t

(** One line: everything above escaped, newline and tab included. *)
val inline : string -> t

(** A block of lines: as {!inline}, but newline and tab are kept. *)
val block : string -> t

(** A body framed for an agent: {!block}, each line prefixed with ["│ "],
    so that no line of it can pass for the text around it (a header, an
    instruction). *)
val framed : string -> t

(** The program's own fixed text, trusted as it is. Never for text that
    came from the board, an agent or anything outside the program. *)
val literal : string -> t

val ( ^ ) : t -> t -> t
val concat : t -> t list -> t
val empty : t

(** Whether a character (a code point) is one {!inline} escapes. *)
val escaped : Uchar.t -> bool

val to_string : t -> string
