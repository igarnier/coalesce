(** How much one write may hold (hyvyfy85, Ilias's answer; SPEC §10.4
    Bounds): for everyone, people included, on every write and on a push.
    Checked against what changes, so that what the store already holds
    still loads, and still takes edits elsewhere. *)

val max_body : int  (** an entry's body, a description, acceptance criteria, a close reason: 64 KiB *)
val max_artifact : int  (** an artifact: 10 MiB *)
val max_labels : int  (** 32 *)
val max_label : int  (** bytes: 64 *)
val max_fields : int  (** 64 *)
val max_field_key : int  (** bytes: 64 *)
val max_field_value : int  (** bytes: 4 KiB *)
val max_links : int  (** 64 *)
val max_link : int  (** bytes of a target: 2 KiB *)
val max_dependencies : int  (** 256 *)

(** What of [task] is too large, among what changed since [before] (none:
    a new task, all of it): one message per field. *)
val task_changes : before:Task.t option -> Task.t -> string list

(** An entry's body: too large, or not. *)
val body : string -> (unit, string) result

(** An artifact's content: too large, or not. *)
val artifact : string -> (unit, string) result
