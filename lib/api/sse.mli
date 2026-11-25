(** Server-sent events framing (the text/event-stream format of the WHATWG
    HTML standard), used by the live-updates endpoint (SPEC §6.3, §9.2).
    Pure: the server encodes with it, and clients (the CLI's client, the web
    UI reading a fetch() body) decode with it. Only the [event] and [data]
    fields are used; [id] and [retry] are ignored (a reconnecting reader
    resumes by its own means: the live endpoint's hello, §9.2). *)

type event = { event : string; data : string }

(** One event: an [event:] line and one [data:] line per line of [data]. *)
val encode : event -> string

(** A comment line, ignored by readers (used as a keep-alive). *)
val comment : string -> string

(** An incremental decoder: the line in progress and the event being read
    (abstract, w32dh5ga). *)
type decoder

val decoder : unit -> decoder

(** A line, and an event's data, at most: 1 MiB. *)
val max_line : int

(** Feed a chunk of any size: the events it completes, in order, and,
    once the decoder has failed, why. It fails for good (bgpv2ctd) on a
    line or an event's data over {!max_line}; the events completed before
    are still given, and the rest of the stream is ignored. Lines end with
    LF, CR or CRLF; a single leading BOM is ignored, even split across
    chunks. A [data:] line with an empty value counts (an event with data
    ""); a block without a [data] line dispatches nothing. *)
val feed : decoder -> string -> event list * string option
