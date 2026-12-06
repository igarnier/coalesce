(** A running sandbox's status as Host_needs reads it (g028244k's model
    1.3; step 3.0's commit 2, 80f2dfbq): each task branch's tip, and
    whether it has commits over the base, from the control plane's git
    status alone, with no field for the sandbox's side to add.

    The model reads [ahead] only as zero or not (K-3, the occupants), and
    the mirror answers that from a tip: a tip the mirror has and the base
    contains is zero; any other tip, one the mirror never saw included, is
    not zero ([ahead = 1]), which is the safe side (it holds the volume).
    The base is the project's base branch as the mirror has it after its
    fetch.

    [copy] (kx0m7ttm, S1): the tip is reachable from the mirror's ref
    [copy_ref] names for its task ({!val:Coalesce_api.Host_needs.copy_ref}),
    read after the pass's fetch: its pending ref, or its branch as fetched
    from the forge (pruned with it; the caller asks for it only after a
    fetch that answered). That ref absent or unreadable, or a
    tip the mirror never saw: no copy, the safe side. *)

(** [turn_running]: a turn this host, or an earlier run of it, still
    awaits (the record carries none). Branches that are not
    [coalesce/<a task id>] are left out. [Error], the status not known
    (nothing judged, the slot dirty): the mirror has no base tip, or a
    task's branch has a tip that is not a full object id (left out, it
    would read as no branch: the unsafe side). A git that fails in the
    mirror's containment test answers "not contained", so "not zero": the
    safe side. *)
val of_git :
  code:Code.t ->
  turn_running:bool ->
  copy_ref:(Coalesce_core.Id.t -> Coalesce_api.Host_needs.copy_ref option) ->
  Control_plane.git_state ->
  (Coalesce_api.Host_needs.status, string) result
