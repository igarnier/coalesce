(** Completing [@handle] mentions in a composer (e6mqzxka): typing [@] in a
    post offers the project's members by handle, so that a mention reaches
    who it means.

    A suggestion is worth what core's [Entry.mentions] makes of it, so the
    two agree by construction: a token counts only when core finds a mention
    in its place ({!token}), and the members offered are those a mention
    notifies: the project's members who work there, [V1.Member.works]
    (a member or an admin, not disabled; no viewer), the server's delivery
    rule (Registry.is_member).

    Offsets: the browser's [selectionStart] counts UTF-16 code units, an
    OCaml string is indexed in bytes. They are converted at the boundary
    (the decoder and the caret's command), with {!utf16_to_byte} and
    {!byte_to_utf16}; every other function here takes and returns bytes. *)

open Coalesce_core

val utf16_to_byte : string -> int -> int
val byte_to_utf16 : string -> int -> int

(** A mention being typed: [@prefix] from [start] up to the caret. *)
type token = { start : int; caret : int; prefix : string }

(** The token ending at the caret, if core would read a mention there:
    [@] then handle characters (letters of either case, digits, [-]) up to
    the caret; [None] inside a code span or block, after a character of a
    word, or where core finds nothing (its own parser decides, with a probe
    handle in the token's place). *)
val token : text:string -> caret:int -> token option

(** Up to 8 of [members] whose handle starts with the prefix (compared in
    lower case), sorted. *)
val matches : Handle.t list -> prefix:string -> Handle.t list

(** The token replaced by [@handle ] (a space after): the new text and the
    caret after the space. *)
val insert : text:string -> token -> Handle.t -> string * int

(** {1 A composer's mentions} *)

(** What a composer keeps: the caret (bytes), and the members a mention
    notifies, loaded once, at the first token. *)
type state

val init : state
val caret : state -> int

(** The members who work in the project, from its member list and the
    principals (for [disabled]); a principal missing from the list counts
    as enabled. *)
val notified : Coalesce_api.V1.Member.t list -> Coalesce_api.V1.Principal.t list -> Handle.t list

(** The composer's text changed or its caret moved (input, keyup, click):
    the caret in UTF-16, as the browser gives it. [true] when the members
    are to be loaded now (the first token, once). *)
val typed : state -> text:string -> caret_utf16:int -> state * bool

val loaded : state -> Handle.t list -> state

(** Cleared after a post. *)
val reset : state -> state

(** The suggestions under the composer, empty when there is no token or no
    match; [pick] for each. *)
val view : state -> text:string -> pick:(Handle.t -> 'msg) -> 'msg Dom.vdom

(** The decoder of a composer's input, keyup and click events: its text,
    and its caret in UTF-16. *)
val decoder : (string -> int -> 'msg) -> 'msg option Dom.Decoder.t
