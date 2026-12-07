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
  etags : string Id.Map.t;
      (** each task's etag (SPEC §8.3): a digest of its task.md printed
          without the host's value, so that the host's writes (O14) do
          not fail the If-Match of people's and agents' edits; a file
          that does not parse: its blob *)
  parse_errors : (string * string) list;  (** path, message *)
  refused : (string * Validate.violation list) list;
      (** path, and why its task's fields make no state (fn442ta6): the
          violations Validate gave such a record before the type *)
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
(** [sizes]: the server's, carried by the hook's script, so that a push is
    checked with them (vebfwbj9). *)
val install_hook : sizes:Sizes.t -> Git.t -> exe:string -> branch:string -> unit

(** Ref updates [(old, new, ref)] read from a pre-receive hook's input. *)
val parse_push_input : string -> (string * string * string) list

(** Reasons to reject a push made of [updates] (empty: accept it). Only the
    store branch may be pushed; it must move forward (no deletion, no
    forced update); its new head must have no problems (no unparseable
    file, no broken invariant I1–I11, entries added valid); entries are
    append-only; and it may not change what has an operation of its own
    (reviewers, verdicts, rounds, a task with reviewers in or out of review
    or done, the host's fields, a subtask under a task with reviewers).
    Within a pre-receive hook, [git] must be created with
    [~quarantine:true] to see the pushed objects. *)
(** [updates]: git's input to the hook, as given (old, new, ref): each id
    checked as one before any use. *)
val check_push : sizes:Sizes.t -> Git.t -> branch:string -> (string * string * string) list -> string list

(** {1 Stores} *)

type t

(** Events of one revision; notification ids are [<commit>-<index>].
    [paths] are the files the commit changed (added, modified or deleted). *)
type revision = {
  commit : Git.oid;
  actor : Handle.t option;
  op : string option;  (** the server's own writes: its operation's name (Coalesce-Op); a push's: none *)
  events : Event.t list;
  paths : string list;
}

(** The branch moved in a way the store cannot follow, or a head that does
    not load. *)
exception Invalid_store of string

(** What is wrong with a store, if that is what the exception says
    (4sh91ayx): {!Invalid_store}, git failing in it ({!Git.Error}), or its
    files not readable. [None] for any other: a fault of ours, or git that
    cannot be run. On one line, but for what the store's files hold: to
    escape where it is printed. *)
val problem_of_exn : exn -> string option

(** What the store needs to know of principals, from the server (it knows
    none itself): given at construction, so that no store runs without
    them. *)
type principals = {
  sponsor : Handle.t -> Handle.t option;  (** an agent's sponsor, for the events that notify sponsors (SPEC §6.2) *)
  answerers : Handle.t -> Handle.Set.t;  (** whom an agent's questions go to by default (SPEC §5.1) *)
  can_answer : Handle.t -> bool;  (** may a question wait on them (members and admins, §1.3) *)
}

(** No sponsors, and anyone may answer: for tests and read-only tools
    only, never for a store the server serves. *)
val anyone : principals

(** [sizes]: what one write may hold, the server's. *)
val open_ : sizes:Sizes.t -> principals:principals -> Git.t -> branch:string -> t

(** Create a bare repository holding an empty project. With [hook_exe],
    install the pre-receive hook running that coalesce executable. *)
val init :
  ?hook_exe:string ->
  sizes:Sizes.t ->
  principals:principals ->
  [> [> `Generic ] Eio.Process.mgr_ty ] Eio.Resource.t ->
  git_dir:string ->
  branch:string ->
  Project_file.t ->
  actor:Handle.t ->
  t

val snapshot : t -> snapshot

(** The time a write is stamped with. *)
val now : unit -> Timestamp.t

(** Bring the snapshot up to the branch head, returning the revisions on
    the way (first-parent order), with those an earlier failed write
    pulled. *)
val sync : t -> revision list

(** Revisions after [from] up to the current head, recomputed from git
    (used to catch up after a restart, §9.3). [Error] if there is nothing to
    start from: [from] is not a commit of the store, or its snapshot does not
    load (the store was broken there, and repaired since; 4sh91ayx). *)
val events_since : t -> from:Git.oid -> (revision list, string) result

(** {1 Writes}

    Each returns the revisions produced: those pulled from the branch
    first, then its own (absent for a no-op). *)

type error =
  | Op_error of Op.error
  | Read_only of string list  (** the store's problems *)
  | Precondition_failed of { task : Id.t; expected : string; actual : string option }  (** if-match (§8.3) *)
  | Bad_request of string
  | Question_open of Handle.t  (** asked by *)
  | Path_conflict of string  (** an artifact where a directory of its name is, or the reverse (409) *)
  | Too_many_artifacts of int  (** a new artifact past the project's limit, this many (409) *)
  | Host_question of Handle.t  (** its agent host's question (§5.1), which the agent's own write would replace or close *)
  | Holds_tasks of Handle.t * Id.t list  (** leaving with open tasks and no one to take them *)
  | Busy  (** lost too many races in a row *)

val pp_error : Format.formatter -> error -> unit

(** Races lost and retried, since the start (for the tests). *)
val retries : unit -> int

(** Apply a task operation (SPEC §4). [if_match] is an etag check on the
    operation's subject (§8.3). With [say], a message by the actor on its
    task in the same revision (a verdict's, SPEC §3.2: one operation, one
    revision, 84jyqfmf §3.3), with the effect a message has on the task's
    open question; checked as a posted entry is. *)
val apply :
  t -> ctx:Op.ctx -> ?if_match:string -> ?say:string -> Op.t -> (revision list * revision option, error) result

(** Append an entry to a task's or the project's log (SPEC §5.1), checked
    ({!Entry.make}); a question or an answer changes the task's [waiting]
    state in the same commit. *)
(** A posted entry: its key in its log; for a question it opens (the
    task's waiting now names it), whom that question asks ([on]). *)
type posted = { key : Entry.Key.t; asks : Handle.Set.t option }

(* [via_host]: only the entries route passes it, from the host's header
   (SPEC §5.1); unmarked otherwise. [apply]'s [say] entries are never
   marked. *)
val post :
  ?choices:string list ->
  ?resolves:bool ->
  ?via_host:bool ->
  t ->
  actor:Handle.t ->
  now:Timestamp.t ->
  Entry.target ->
  Entry.kind ->
  string ->
  ((revision list * revision option) * posted, error) result
(** ... and the new entry's key in its log, and, for a question it opens,
    whom it asks. *)

(** [h] leaves the project, or may no longer work on it (SPEC §1.3), in one
    commit by [ctx.actor]: {!Coalesce_core.Op.leave}, a note on each task changed, and
    [h] out of the project's reviewers. *)
val leave :
  t -> ctx:Op.ctx -> ?reassign_to:Handle.t -> ?keep_tasks:bool -> Handle.t -> (revision list * revision option, error) result

(** Create, replace or (with [None]) remove an artifact (SPEC §5.2). *)
(** Create or replace an artifact: its path Fresh (the strict rule); a
    file and a directory of one name cannot both be (409). [kind]: an
    agent's, on a task outside the subtrees it owns, may add a new one (as
    posting) but not replace one ([Op.Not_yours], qcx8sb59); on the
    project, both. *)
val put_artifact :
  ?kind:Op.actor_kind ->
  t -> actor:Handle.t -> Entry.target -> Artifact_path.Fresh.t -> string -> (revision list * revision option, error) result

(** Remove an artifact, whatever its stored path ([kind]: an agent's, on a
    task outside the subtrees it owns, refused). *)
val remove_artifact :
  ?kind:Op.actor_kind -> t -> actor:Handle.t -> Entry.target -> Artifact_path.t -> (revision list * revision option, error) result

(** Edit the project's own settings (coalesce.toml: its name, its
    repository, its reviewers). [f] gets the current ones; returning them
    unchanged is a no-op. *)
val set_project :
  t -> actor:Handle.t -> (Project_file.t -> (Project_file.t, string) result) -> (revision list * revision option, error) result

(** {1 Reads} *)

val entries : t -> Entry.target -> Entry.logged list
val artifacts : t -> Entry.target -> Artifact_path.t list
val artifact : t -> Entry.target -> Artifact_path.t -> string option

(** The artifacts with their sizes in bytes, known without reading them. *)
val artifacts_sized : t -> Entry.target -> (Artifact_path.t * int) list

(** Commits that touched a task's file, newest first (SPEC §5.1 timeline). *)
val task_history : t -> Id.t -> Git.log_entry list

(** A revision's reason, for the operations that take one (complete,
    reopen, cancel: ba0yx3ht): the reason the operation was given, as its
    commit carries it, its surrounding whitespace trimmed. Cut at the
    server's bound for an entry's body, marked: the bound {!apply} holds
    every operation's reason to, so only a pushed commit's is ever cut.
    [None] for another operation, a commit without the store's trailer,
    or no reason. *)
val revision_reason : t -> Git.log_entry -> string option
