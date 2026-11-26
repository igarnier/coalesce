(** The recreates the host made for a sandbox's problem (w22czbnj): when,
    by sandbox and kind, and whether the sponsor was told that the problem
    came back. Kept across the host's runs, in a file of its own beside the
    host's state file, so that a host started again (a crash loop, an
    upgrade) does not recreate again, and kill the agent again, for a
    problem it already recreated for within the period. *)

type entry = {
  at : float;  (** when it was recreated, in seconds since the epoch *)
  told : bool;  (** the sponsor told it came back since *)
}

type t

(** Loaded from [file] if any (a missing or unreadable file: empty);
    without a file, kept in memory only. Entries older than a day are
    dropped as it loads. *)
val create : file:string option -> log:(string -> unit) -> t

(** The file beside the host's state file [state_file]. *)
val file_for : state_file:string -> string

val find : t -> sandbox:string -> Control_plane.Problem_kind.recreatable -> entry option

(** Recreated now ([at]): the entry set, [told] cleared, saved at once. *)
val recreated : t -> sandbox:string -> Control_plane.Problem_kind.recreatable -> at:float -> unit

(** The sponsor told: saved at once. *)
val told : t -> sandbox:string -> Control_plane.Problem_kind.recreatable -> unit
