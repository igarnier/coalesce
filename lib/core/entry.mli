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
  via_host : bool;
      (** written by the agent host as itself (its own client), not by its
          agent through the tools it serves (SPEC §5.1): set only by the
          server, from the host's marked write *)
}

(** An entry's body, at most, for anything that makes one: 96 KiB, the
    body size's upper bound ({!Sizes}); the server's own setting, 64 KiB
    by default, is applied where it writes (hyvyfy85, vebfwbj9; SPEC §10.4
    Bounds). *)
val max_body : int

(** A new entry: its body normalized ({!Text.normalize_body}), non-empty,
    valid UTF-8, its choices too and well-formed ({!check_choices}): the
    one way the server and its tools build one (84jyqfmf §3.2). *)
val make :
  author:Handle.t ->
  at:Timestamp.t ->
  kind:kind ->
  ?choices:string list ->
  ?resolves:bool ->
  ?via_host:bool ->
  string ->
  (t, string) result

(** An entry as stored or served, read back as written (its body
    normalized): for the decoders of the store's files and of the API. *)
val stored :
  ?via_host:bool -> author:Handle.t -> at:Timestamp.t -> kind:kind -> choices:string list -> resolves:bool -> string -> t

(** Its author as shown: "<handle> (its agent host)" for an entry its
    agent host wrote as itself ({!via_host}), the handle otherwise. *)
val author_shown : t -> string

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

(** {1 An entry's key in its log} *)

(** What names an entry in its log (a task's, or the project's): its
    file's name without [.md] (SPEC §7), [<time>-<suffix>], e.g.
    [20261111T153700Z-4k2q]. Unique within its log, not across the
    project; in log order (the suffix grows within a second). Made by
    parsing that shape, or by naming a new entry ({!Key.fresh}): an arbitrary
    string is not one. The one definition of that shape. *)
module Key : sig
  type t

  val of_string : string -> (t, string) result
  val to_string : t -> string
  val equal : t -> t -> bool
  val compare : t -> t -> int

  (** From an entry file's name ([<key>.md]), if it has the shape. *)
  val of_filename : string -> t option

  val filename : t -> string

  (** Whether the time in the key is [at] (to the second): an entry's file
      is named after its time. *)
  val at_matches : t -> Timestamp.t -> bool

  (** A new entry's key at [at], among the keys [existing] in its log:
      greater than those of the same second (posting order), otherwise
      random (entries made on different branches do not collide). *)
  val fresh : existing:t list -> at:Timestamp.t -> Random.State.t -> t
end

(** An entry as its log holds it: with its key. (An entry being written,
    from {!make}, has none yet.) *)
type logged = { key : Key.t; entry : t }
