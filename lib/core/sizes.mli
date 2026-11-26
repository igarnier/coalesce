(** How much one write may hold (hyvyfy85, Ilias's answer; SPEC §10.4
    Bounds): for everyone, people included, on every write and on a push.
    Settings of the server (vebfwbj9: [coalesce serve --max-…]), each
    within bounds, so that none can switch off the protection it exists
    for. Checked against what changes, so that what the store already
    holds still loads, and still takes edits elsewhere. *)

(** One setting. *)
type setting =
  | Body  (** an entry's body, a description, acceptance criteria, a close reason (bytes) *)
  | Artifact  (** an artifact's content (bytes) *)
  | Request  (** a request's body, read whole (bytes) *)
  | Labels  (** a task's labels (count) *)
  | Label  (** a label (bytes) *)
  | Fields  (** a task's fields (count) *)
  | Field_key  (** a field's key (bytes) *)
  | Field_value  (** a field's value (bytes) *)
  | Links  (** a task's links (count) *)
  | Link  (** a link's target (bytes) *)
  | Dependencies  (** a task's dependencies (count) *)

val all : setting list

(** Its name: ["body"], ["artifact"], ["request"], ["labels"], ["label"],
    ["fields"], ["field-key"], ["field-value"], ["links"], ["link"],
    ["dependencies"]; the server's option is [--max-<name>]. *)
val name : setting -> string

val of_name : string -> setting option

(** Its default (today's numbers). *)
val default_value : setting -> int

(** Its bounds, both included. [Request]'s lower one also depends on
    [Artifact] (see {!make}). *)
val bounds : setting -> int * int

(** The sizes in force: made only by {!make} (or {!default}), so every one
    is within its bounds. *)
type t

val default : t

(** The given settings (each at most once), the others at their defaults;
    [Error] naming a setting out of its bounds, or the request too small
    for an artifact (at least [artifact + 64 KiB]: an artifact travels as a
    request's whole body), or the fields' count times a value's size over
    1 MiB (every field is in every task view). *)
val make : (setting * int) list -> (t, string) result

val get : t -> setting -> int

(** Every setting by name, in {!all}'s order (for [GET /api], and the push
    hook's arguments). *)
val to_assoc : t -> (string * int) list

(** Back from {!to_assoc}'s form, through {!make}: a name not known is an
    error. *)
val of_assoc : (string * int) list -> (t, string) result

(** ["body=65536,artifact=…"], and back (the push hook's argument). *)
val to_arg : t -> string

val of_arg : string -> (t, string) result

(** What of [task] is too large, among what changed since [before] (none:
    a new task, all of it): one message per field. A size: refused only
    for a value written (new, or changed). A count: refused only if it
    went up past the bound (one already over it may come down, or stay). *)
val task_changes : t -> before:Task.t option -> Task.t -> string list

(** An entry's body: too large, or not. *)
val body : t -> string -> (unit, string) result

(** An artifact's content: too large, or not. *)
val artifact : t -> string -> (unit, string) result

(** "64 KiB", "10 MiB", "300 bytes". *)
val kib : int -> string

(** A setting's value for a person: a count as a number, a size by
    {!kib}. *)
val shown : setting -> int -> string
