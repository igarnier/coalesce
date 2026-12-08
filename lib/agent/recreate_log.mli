(** The recreates the host made for a sandbox's problem (w22czbnj): when,
    by sandbox and kind, and whether the sponsor was told that the problem
    came back. Kept across the host's runs, in a file of its own beside the
    host's state file, so that a host started again (a crash loop, an
    upgrade) does not recreate again, and kill the agent again, for a
    problem it already recreated for within the period. A file that
    cannot be read is said (in [log]) and read as empty. *)

type entry = {
  at : float;  (** the window's start: its first recreate, in seconds since the epoch *)
  count : int;  (** the recreates within the window *)
  last : float;  (** the latest recreate *)
  told : bool;  (** the sponsor told that it persists; kept until the sandbox recovers *)
  persisted : bool;  (** seen persisting in this window (a Persists carried out) *)
}

type t

(** What a sandbox was recreated for: a problem the host recreates it
    for, or its egress, which the host does not accept (d1pma4vc). *)
type cause = Problem of Control_plane.Problem_kind.recreatable | Egress_not_accepted | Crashed

(** The window: an hour. *)
val period : float

(** The recreates a cause may have within a window (x8bmhnqy: one rule for
    every cause): a problem or an egress, 1; a crash (an exit while wanted
    running, or resumes that kept failing: 6qbky6sc), 3. *)
val budget : cause -> int

(** Whether [sandbox] may be recreated for [cause] now: no entry, its
    window over, or fewer than its budget within it. *)
val allowed : t -> sandbox:string -> cause -> now:float -> bool

(** Loaded from [file] if any (a missing or unreadable file: empty);
    without a file, kept in memory only. Entries older than a day are
    dropped as it loads. *)
val create : file:string option -> log:(string -> unit) -> t

(** The file beside the host's state file [state_file]. *)
val file_for : state_file:string -> string

val find : t -> sandbox:string -> cause -> entry option

(** A recreate recorded: what its deletion needs in hand, to take it back
    if the deletion fails (every recreate writes the log first). *)
type recorded

(** Recreated now ([at]), recorded before the deletion: one more within
    the window, or a new window. [told] is handed on to a new window only
    while the loop goes on: the window just ended was seen persisting
    ({!val:persisted}) and this one follows it within a period of its end;
    otherwise cleared (the sandbox recovered). Saved at once. *)
val recreated : t -> sandbox:string -> cause -> at:float -> recorded

(** Not recreated after all (its deletion failed): one taken back (the
    entry removed when none is left), so that the next pass tries again;
    saved at once. *)
val forget : t -> recorded -> unit

(** Whether the recreate of [sandbox], the one created at [made], for this
    cause is to be said: not yet, in this run. Its deletion may fail, and the
    recreate is tried again at each pass (n2epk78x). In memory only: a host
    started again may say it once more. *)
val first_said : t -> sandbox:string -> made:string option -> cause -> bool

(** Whether its failed deletion is to be said: not yet, since the recreate was
    announced ({!first_said}). Apart from a failed start's mark on the task,
    which is about something else. *)
val first_not_deleted : t -> recorded -> bool

(** Its deletion done: the next recreate is another, to be said. *)
val deleted : t -> recorded -> unit

(** Seen persisting in its window (the plan's Persists carried out for
    that sandbox and cause): saved at once. *)
val persisted : t -> sandbox:string -> cause -> unit

(** The sponsor told: saved at once. *)
val told : t -> sandbox:string -> cause -> unit
