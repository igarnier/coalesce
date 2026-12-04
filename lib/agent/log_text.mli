(** A peer's text in a log line, bounded and escaped (a837m2e8): what an
    agent, a control plane, an ACP adapter, a forge or git sent reaches the
    host's log (and through it a terminal, journalctl) only through here.

    The form is abscind's own (its Log_text, experiments 4d1aa70,
    900w69ht), so that the two logs agree. Decoded as UTF-8, a character is
    kept unless it is C0 (newline and tab included), DEL, C1, the line or
    paragraph separator (U+2028, U+2029), or a bidirectional override or
    isolate (U+202A–202E, U+2066–2069): those are written [\xNN] below
    0x80 and [\u{XXXX}] above. A byte that is not UTF-8 is [\xNN].

    Not injective, by agreement with abscind: a backslash is kept as it is,
    since the output is for reading, so a peer's literal text [\x1b] and an
    escaped ESC read the same. No control byte gets through either way;
    a reader who must tell them apart reads the source. *)

(** Every character above escaped, no bound. *)
val escape : string -> string

(** {!escape}d and bounded: at most [max] bytes of the text (default 200),
    cut between characters, then ["... (N bytes)"] with its length. *)
val shown : ?max:int -> string -> string

(** The ceiling every log line is bounded to at its sink, under the
    sites' own bounds (SPEC's Bounds table): a site that forgets its bound
    floods nothing. *)
val sink_max : int

(** The one way to write a log line: [prefix] (the program's own text,
    trusted), then the message {!shown} at {!sink_max}, as one line on
    stderr. Every sink of the host, the watch, the sandboxes and the CLI is
    [sink ~prefix], so that a new one is written the same way or visibly
    is not. *)
val sink : prefix:string -> string -> unit
