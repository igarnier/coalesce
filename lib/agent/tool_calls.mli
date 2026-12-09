(** What a permission request would run, as a person is shown it (45tjqnpy).

    Claude's requests say it themselves. Vibe's have only the tool call's id:
    the title and the input came before, in the call's updates. So the open
    tool calls of a connection are kept, by session and id, as the agent last
    said them.

    A text is kept whole or not at all: a cut command, shown as if it were
    whole, could be allowed for its harmless beginning. *)

type json = Yojson.Safe.t

type what =
  | Command of string  (** a shell command ([rawInput.command]), whole *)
  | Title of string  (** the tool call's title, all there is *)
  | Input of { title : string option; input : string }  (** a tool without a command: its whole [rawInput], as JSON *)
  | Input_too_long of { title : string }  (** the same, its input past {!max_text} *)
  | Too_long of { call : string }  (** a command, or a title, past {!max_text}: no part of it. [call]: the tool call's id *)
  | Not_said of { call : string }  (** nothing known of it; [call] may be empty *)

(** As one text, for the log (not escaped nor bounded). *)
val brief : what -> string

(** The open tool calls of one connection. *)
type t

val create : unit -> t

(** A session's update. [tool_call] replaces what is kept for its id, but
    its start ({!started}) only as an update would change it;
    [tool_call_update] changes the fields it has ([null] is none), and starts
    a call not known (the host may have attached in its middle). A call
    completed or failed is dropped. Any other update is nothing here. *)
val note : t -> session:string -> json -> unit

(** What a request's [toolCall] would run: as the request says it, if it has a
    command or a title; otherwise as the call it names was last said, with the
    request's own input if it has one. Later updates change nothing in it. *)
val what : t -> session:string -> json option -> what

(** A tool call's start, as its [tool_call] said it (ye1r8bv2): its [kind],
    and its [_meta]'s [tool_name] and [effect_kind] (Vibe's). A value past
    {!max_id} is none: no name of the host's tools is that long. *)
type start = { kind : string option; tool_name : string option; effect_kind : string option }

(** The start of the call a request's [toolCall] names: if this connection
    saw it, in a [tool_call] of [session], and nothing changed it since: no
    update, nor the request's [toolCall] itself, gave one of its fields
    another value (one repeating it changes nothing). None for a call that an
    update started, or that was not seen at all. *)
val started : t -> session:string -> json option -> start option

(** The bounds (SPEC's Bounds table): the calls kept, the one longest without
    news going first; the bytes of a title, and of an input as it is shown;
    and those of an id or a session's name (a call with a longer one is not
    kept). *)
val max_calls : int

val max_text : int
val max_id : int
