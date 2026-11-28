(** A running sandbox's status as Host_needs reads it (g028244k's model
    1.3; step 3.0's commit 2, 80f2dfbq): each task branch's tip, and
    whether it has commits over the base, from the control plane's git
    status alone, with no field for the sandbox's side to add.

    The model reads [ahead] only as zero or not (K-3, the occupants), and
    the mirror answers that from a tip: a tip the mirror has and the base
    contains is zero; any other tip, one the mirror never saw included, is
    not zero ([ahead = 1]), which is the safe side (it holds the volume).
    The base is the project's base branch as the mirror has it after its
    fetch. *)

(** [turn_running]: a turn this host, or an earlier run of it, still
    awaits (the record carries none). Branches that are not
    [coalesce/<task>], or whose tip is not a full object id, are left
    out. [Error]: the mirror has no base tip. *)
val of_git :
  code:Code.t -> turn_running:bool -> Control_plane.git_state -> (Coalesce_api.Host_needs.status, string) result
