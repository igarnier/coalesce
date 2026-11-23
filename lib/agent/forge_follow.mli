(** Following the pull requests of the agent host's tasks (SPEC §10.4,
    Pull requests), over the exporter's context: no reference back into
    the host. *)

open Coalesce_core

(** The host's following: its context, and the forge's own login (the
    bot's: its comments are not feedback), asked once per repository. *)
type t

val create : Exporter.ctx -> t

(** One look at the pull requests of the host's principal's tasks in
    review or in progress: what reviewers said mirrored on the task, once
    (each entry ends with the forge's id); reviews asking for changes and
    comments to the agent ({!Exporter.ctx.feedback}), the task withdrawn
    from review; an approved one merged at the head this host pushed, or
    back to its agent (not mergeable, the head moved); one merged or
    closed by hand, said. Only the task's own branch ([coalesce/<task>])
    is acted on. *)
val follow_reviews : t -> unit

(** An agent's verdict (it reviewed someone's task), on the task's pull
    request too, for whoever reads it there: a comment (GitHub refuses
    approvals from the pull request's own author, the bot account). *)
val verdict : Exporter.ctx -> Id.t -> approve:bool -> string -> unit
