(** One project's store: a branch of a bare git repository holding the
    files of SPEC §7. The server is the only writer through this module;
    other commits (pushes) are picked up by {!sync}.

    Writes are serialized per store. Each operation becomes exactly one
    commit (§8.1), the branch moves by compare-and-swap, and on a lost race
    the operation is re-applied on the new head (§8.2). The revisions a
    write pulls on the way are returned by the next call that succeeds, so
    their events are never lost (84jyqfmf §3.4). *)

open Coalesce_core
open Coalesce_format

(** {1 Snapshots} *)

(** The store at one commit, parsed. *)
type snapshot = {
  commit : Git.oid;
  project : Project_file.t;
  state : State.t;
  etags : Git.oid Id.Map.t;  (** blob of each task.md (SPEC §8.3) *)
  parse_errors : (string * string) list;  (** path, message *)
  problems : string list Lazy.t;
}

(** Every problem that makes the store invalid: unparseable files and
    invariant violations. A store with problems is read-only (§8.4). *)
val problems : snapshot -> string list

(** {1 Pushes (SPEC §8.4)} *)

(** Install (or update) the pre-receive hook of a bare repository, running
    the coalesce executable [exe]. Also sets [core.hooksPath] in the
    repository's own configuration, so that a [core.hooksPath] in the
    configuration of the user running git cannot disable the hook. *)
val install_hook : Git.t -> exe:string -> branch:string -> unit

(** Ref updates [(old, new, ref)] read from a pre-receive hook's input. *)
val parse_push_input : string -> (string * string * string) list

(** Reasons to reject a push made of [updates] (empty: accept it). Only the
    store branch may be pushed; it must move forward (no deletion, no
    forced update); its new head must have no problems (no unparseable
    file, no broken invariant I1–I10, entries added valid); entries are
    append-only; and it may not change what has an operation of its own
    (reviewers, verdicts, rounds, a task with reviewers in or out of review
    or done, the host's fields, a subtask under a task with reviewers).
    Within a pre-receive hook, [git] must be created with
    [~quarantine:true] to see the pushed objects. *)
val check_push : Git.t -> branch:string -> (Git.oid * Git.oid * string) list -> string list

(** {1 Stores} *)

type t

(** Events of one revision; notification ids are [<commit>-<index>].
    [paths] are the files the commit changed (added, modified or deleted). *)
type revision = { commit : Git.oid; actor : Handle.t option; events : Event.t list; paths : string list }

(** The branch moved in a way the store cannot follow, or a head that does
    not load. *)
exception Invalid_store of string

val open_ : Git.t -> branch:string -> t

(** Create a bare repository holding an empty project. With [hook_exe],
    install the pre-receive hook running that coalesce executable. *)
val init :
  ?hook_exe:string ->
  [> [> `Generic ] Eio.Process.mgr_ty ] Eio.Resource.t ->
  git_dir:string ->
  branch:string ->
  Project_file.t ->
  actor:Handle.t ->
  t

val snapshot : t -> snapshot
val git : t -> Git.t

(** The time a write is stamped with. *)
val now : unit -> Timestamp.t

(** Who sponsors an agent, for the events that notify sponsors (SPEC §6.2).
    The store knows no principals: the server sets this when it opens a
    store. Default: nobody. *)
val set_sponsor : t -> (Handle.t -> Handle.t option) -> unit

(** Whom an agent's questions go to by default (SPEC §5.1): its sponsor, or
    others when its sponsor cannot answer. Default: the sponsor. *)
val set_answerers : t -> (Handle.t -> Handle.Set.t) -> unit

(** Who may answer a question (SPEC §1.3, §5.1): the project's members and
    admins; a question asked of anyone else is refused. Set by the server,
    like [set_sponsor]. Default: everyone. *)
val set_can_answer : t -> (Handle.t -> bool) -> unit

(** Bring the snapshot up to the branch head, returning the revisions on
    the way (first-parent order), with those an earlier failed write
    pulled. *)
val sync : t -> revision list

(** Revisions after [from] up to the current head, recomputed from git
    (used to catch up after a restart, §9.3). *)
val events_since : t -> from:Git.oid -> revision list

(** {1 Writes}

    Each returns the revisions produced: those pulled from the branch
    first, then its own (absent for a no-op). *)

type error =
  | Op_error of Op.error
  | Read_only of string list  (** the store's problems *)
  | Precondition_failed of { task : Id.t; expected : string; actual : string option }  (** if-match (§8.3) *)
  | Bad_request of string
  | Question_open of Handle.t  (** asked by *)
  | Holds_tasks of Handle.t * Id.t list  (** leaving with open tasks and no one to take them *)
  | Busy  (** lost too many races in a row *)

val pp_error : Format.formatter -> error -> unit

(** Races lost and retried, since the start (a counter for the tests). *)
val retries : int ref

(** Apply a task operation (SPEC §4). [if_match] is an etag check on the
    operation's subject (§8.3). With [say], a message by the actor on its
    task in the same revision (a verdict's, SPEC §3.2: one operation, one
    revision, 84jyqfmf §3.3), with the effect a message has on the task's
    open question; checked as a posted entry is. *)
val apply :
  t -> ctx:Op.ctx -> ?if_match:Git.oid -> ?say:string -> Op.t -> (revision list * revision option, error) result

(** Append an entry to a task's or the project's log (SPEC §5.1), checked
    ({!Entry.make}); a question or an answer changes the task's [waiting]
    state in the same commit. *)
val post :
  ?choices:string list ->
  ?resolves:bool ->
  t ->
  actor:Handle.t ->
  now:Timestamp.t ->
  Entry.target ->
  Entry.kind ->
  string ->
  (revision list * revision option, error) result

(** [h] leaves the project, or may no longer work on it (SPEC §1.3), in one
    commit by [ctx.actor]: {!Op.leave}, a note on each task changed, and
    [h] out of the project's reviewers. *)
val leave :
  t -> ctx:Op.ctx -> ?reassign_to:Handle.t -> ?keep_tasks:bool -> Handle.t -> (revision list * revision option, error) result

(** Create, replace or (with [None]) remove an artifact (SPEC §5.2). *)
val put_artifact :
  t -> actor:Handle.t -> Entry.target -> string -> string option -> (revision list * revision option, error) result

(** Edit the project's own settings (coalesce.toml: its name, its
    repository, its reviewers). [f] gets the current ones; returning them
    unchanged is a no-op. *)
val set_project :
  t -> actor:Handle.t -> (Project_file.t -> (Project_file.t, string) result) -> (revision list * revision option, error) result

(** {1 Reads} *)

val entries : t -> Entry.target -> Entry.t list
val artifacts : t -> Entry.target -> string list
val artifact : t -> Entry.target -> string -> string option

(** Commits that touched a task's file, newest first (SPEC §5.1 timeline). *)
val task_history : t -> Id.t -> Git.log_entry list
