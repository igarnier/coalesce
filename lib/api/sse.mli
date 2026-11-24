(** Server-sent events framing (the text/event-stream format of the WHATWG
    HTML standard), used by the live-updates endpoint (SPEC §6.3, §9.2).
    Pure: the server encodes with it, and clients (the CLI's client, the web
    UI reading a fetch() body) decode with it. Only the [event] and [data]
    fields are used; [id] and [retry] are ignored. *)

type event = { event : string; data : string }

(** One event: an [event:] line and one [data:] line per line of [data]. *)
val encode : event -> string

(** A comment line, ignored by readers (used as a keep-alive). *)
val comment : string -> string

(** An incremental decoder: the line in progress and the event being read
    (abstract, w32dh5ga). *)
type decoder

val decoder : unit -> decoder

(** Feed a chunk of any size; the events it completes, in order. Lines end
    with LF, CR or CRLF. *)
val feed : decoder -> string -> event list
