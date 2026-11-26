(** The recreates the host made for a sandbox's problem (w22czbnj): when,
    by sandbox and kind, and whether the sponsor was told that the problem
    came back. Kept across the host's runs, in a file of its own beside the
    host's state file, so that a host started again (a crash loop, an
    upgrade) does not recreate again, and kill the agent again, for a
    problem it already recreated for within the period. A file that
    cannot be read is said (in [log]) and read as empty. *)

type entry = {
  at : float;  (** when it was recreated, in seconds since the epoch *)
  told : bool;  (** the sponsor told it came back since *)
}

type t

(** What a sandbox was recreated for: a problem only a recreate fixes, or
    its egress, which the host does not accept (d1pma4vc). *)
type cause = Problem of Control_plane.Problem_kind.recreatable | Egress_not_accepted

(** Loaded from [file] if any (a missing or unreadable file: empty);
    without a file, kept in memory only. Entries older than a day are
    dropped as it loads. *)
val create : file:string option -> log:(string -> unit) -> t

(** The file beside the host's state file [state_file]. *)
val file_for : state_file:string -> string

val find : t -> sandbox:string -> cause -> entry option

(** Recreated now ([at]): the entry set, [told] cleared, saved at once. *)
val recreated : t -> sandbox:string -> cause -> at:float -> unit

(** Not recreated after all (its deletion failed): the entry taken back
    out, so that the next pass tries again; saved at once. *)
val forget : t -> sandbox:string -> cause -> unit

(** The sponsor told: saved at once. *)
val told : t -> sandbox:string -> cause -> unit
