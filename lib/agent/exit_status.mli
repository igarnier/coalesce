(** How a sandbox's agent ended, as abscind says it: a record's
    [exitStatus] (an integer: 128 + n for a signal) or an attach's exit
    frame ([{"exitCode": n}], [{"signal": "SIGKILL"}]). One type for both,
    read so that no form fails what carries it (coalesce-4c's review of
    ae29430, after abscind's C9 gave signals by name). *)

(** An exit code, a signal (by name, or a number's text), or a form not
    known, kept as text. *)
type t = Code of int | Signal of string | Unknown of string

(** [None] for [null] (no status). *)
val of_json : Yojson.Safe.t -> t option

(** For a person: "exit status 137", "signal SIGKILL". *)
val to_string : t -> string

(** For a person, an optional status: {!to_string}, or that it was not
    said. *)
val describe : t option -> string

(** As a shell reports it: the code, or 128 + the signal's number (a name
    known, or a number); 1 for a form not known. *)
val exit_code : t -> int
