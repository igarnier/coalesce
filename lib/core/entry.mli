(** Log entries (SPEC §5.1): on a task, or on the project. Append-only. *)

type kind = Note | Decision | Handoff | Message | Question

val kind_to_string : kind -> string
val kind_of_string : string -> (kind, string) result

type target = Task of Id.t | Project

(** Read and matched freely; built only by {!make} (a new entry, checked)
    or {!stored} (one read back as written). *)
type t = private {
  author : Handle.t;
  at : Timestamp.t;
  kind : kind;
  body : string;  (** normalized with {!Text.normalize_body} *)
  choices : string list;  (** a question's suggested answers (SPEC §5.1); [] otherwise *)
  resolves : bool;  (** closes the task's open question (SPEC §5.1) *)
}

(** A new entry: its body normalized ({!Text.normalize_body}), non-empty,
    valid UTF-8, its choices too and well-formed ({!check_choices}): the
    one way the server and its tools build one (84jyqfmf §3.2). *)
val make :
  author:Handle.t -> at:Timestamp.t -> kind:kind -> ?choices:string list -> ?resolves:bool -> string -> (t, string) result

(** An entry as stored or served, read back as written (its body
    normalized): for the decoders of the store's files and of the API. *)
val stored :
  author:Handle.t -> at:Timestamp.t -> kind:kind -> choices:string list -> resolves:bool -> string -> t

val max_choices : int

(** In bytes. *)
val max_choice_length : int

(** A question may suggest up to [max_choices] distinct answers, each one
    non-empty line of at most [max_choice_length] bytes; other kinds none. *)
val check_choices : kind -> string list -> (unit, string) result

(** Handles mentioned as [@handle] in a markdown body, outside code: code
    spans (backtick runs), fenced code blocks (``` or ~~~) and indented
    code blocks (four spaces, not continuing a paragraph). Code spans may
    cross the lines of a paragraph. *)
val mentions : string -> Handle.Set.t
