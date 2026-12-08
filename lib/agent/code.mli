(** The project's code on the agent host's side (SPEC §10.4, Code): a
    mirror of the project's repository ([repository] in coalesce.toml),
    fetched with this machine's git environment (its ssh agent, its
    credential helper); bundles made from it to seed and update workstream
    sandboxes; and the bundles a sandbox exports, checked, then fetched and
    pushed. Neither the sandbox nor the control plane ever holds a forge
    credential.

    A mirror is abstract (w32dh5ga): one operation on it at a time (a
    pruning fetch must not run between a receive's fetch and its push,
    84jyqfmf §6). *)

type t

(** A task's branch, [coalesce/<task>]: made from a task id only. *)
module Task_branch : sig
  type t = private string

  val of_task : Coalesce_core.Id.t -> t

  (** The task a branch is of, if it is a task's branch. *)
  val task : t -> Coalesce_core.Id.t option
end

(** How long a failed fetch is remembered (2yngrpsp): [first] seconds, then
    twice as long after each failure in a row, [longest] at most, counted
    by [now] from the end of the fetch that failed. [log] is told of each
    fetch that git ran and that failed. *)
type backoff = { now : unit -> float; first : float; longest : float; log : string -> unit }

(** The mirror in [dir], created if needed, its remote set to [url], and no
    commit dropped from it, its branch deleted or not (wzfc8sjc);
    [git] runs git and gives its output, with the operator's environment
    (the forge's commands, the mirror's own); [isolated] (default [git])
    runs the commands on what a sandbox sent, without the operator's
    global and system configuration (dysr9des). Bundles are written beside
    [dir]. Without [backoff], every {!fetch} runs git. *)
val mirror :
  ?isolated:(string list -> (string, string) result) ->
  ?stall:float ->
  ?backoff:backoff ->
  git:(string list -> (string, string) result) ->
  dir:string ->
  url:string ->
  branch:string ->
  unit ->
  (t, string) result

(** A git runner over [process_mgr]: the environment as it is, or
    [isolated] (no global or system configuration). Each command in a
    process group of its own, so that a cancel ends its helpers too
    (git-remote-https, ssh), and within [ceiling] (default an hour: a last
    resort; a stalled transfer ends sooner, by the mirror's [stall]). *)
val process_runner :
  ?ceiling:float ->
  process_mgr:[> Eio_unix.Process.mgr_ty ] Eio.Resource.t ->
  isolated:bool ->
  string list ->
  (string, string) result

(** The repository's URL. *)
val url : t -> string

(** The project's base branch. *)
val branch : t -> string

(** Fetch every branch of the repository into the mirror (same names).
    While a failed fetch is remembered ({!backoff}), its error again, word
    for word, without running git. A fetch that succeeds ends that, and so
    does a push that the repository took or refused: it answered. But only
    a fetch that succeeds says that the mirror is up to date ({!receive}). *)
val fetch : t -> (unit, string) result

(** In how many seconds a fetch is tried again, the last having failed (0 if
    it may be now); [None] if it did not, or with no backoff. *)
val fetch_due : t -> float option

(** The tip of [branch] (default: the base branch) in the mirror; [Error]
    when it has no such branch. *)
val tip : ?branch:Task_branch.t -> t -> (string, string) result

(** How many commits [head] has over the base branch, in the mirror; 0
    also on an error (git failing), so 0 is "none, or not known": a
    caller that must tell the two apart cannot use it. *)
val ahead : t -> head:string -> int

(** Whether the mirror has [branch]: [Ok false] only when its refs are
    listed and that one is not among them; [Error] when git cannot tell. *)
val has_branch : t -> Task_branch.t -> (bool, string) result

(** The head the mirror keeps for [branch]'s push not done yet (its
    pending ref): [Ok None] only when the refs are listed and that one is
    not among them; [Error] when git cannot tell. *)
val pending_head : t -> Task_branch.t -> (string option, string) result

(** Whether commit [head] is [tip] or in its history. [Error] when git
    cannot tell, or the mirror lacks [tip]; lacking only [head]: it is not. *)
val within : t -> head:string -> tip:string -> (bool, string) result

(** Whether the mirror keeps [head] for [branch]'s push: its pending ref is
    at [head], or ahead of it (wjpjt1p1: an export stopped between its move
    of the ref and its record), or a [Kept] ref ({!held}) is. [Error] when git
    cannot tell. *)
val keeps : t -> Task_branch.t -> head:string -> (bool, string) result

(** How the mirror holds a task's work that the repository may not have, each
    perhaps the last copy of it:
    - [Pending], [refs/coalesce-pending/<branch>]: the head last taken from a
      sandbox, its push not done, or refused;
    - [Kept], [refs/coalesce-kept/<branch>/<head>]: one that the pending ref
      left for a head without it, when no other ref had it (fkdqv3ck). *)
type held = Pending | Kept

(** All of them (xg1zbkm4), each as its task and head; a ref there of another
    form is not listed. *)
val held_refs : t -> ((Coalesce_core.Id.t * held * string) list, string) result

(** Whether another ref of the mirror has [head]: the task's branch as fetched
    from the forge, the base branch, or, for a [Kept] one, the pending ref. A
    branch the mirror lacks contains nothing; [Error] when git decides nothing
    (any failure but [merge-base --is-ancestor]'s "no"). *)
val held_elsewhere : t -> Coalesce_core.Id.t -> held -> head:string -> (bool, string) result

(** That ref deleted, only if it is still at [head]: one rewritten since it was
    read is kept ([Error]). *)
val drop_held : t -> Coalesce_core.Id.t -> held -> head:string -> (unit, string) result

(** Whether [s] is a commit's hex name: lowercase hex, 7 to 64
    characters (what the export writes in a task's link). *)
val commit_name : string -> bool

(** Whether the mirror has the commit [sha] (hex, 7 to 64 characters:
    anything else is no). *)
val has_commit : t -> string -> bool

(** The commit [sha] names (hex, 7 to 64 characters: a link's short head),
    as its full name, if the mirror has it. *)
val full_commit : t -> string -> string option

(** Whether [ancestor] is [descendant] or one of its ancestors, in the
    mirror; [false] when either is not a commit's hex name there. *)
val contains : t -> ancestor:string -> descendant:string -> bool

(** A new file name where a bundle may be written (the caller removes it). *)
val temp : t -> string

(** Bring a sandbox's copy of the base branch up to date, given its
    upstream refs ([None]: no repository yet, which the first import creates
    on branch [start]); [import] sends a bundle to the sandbox. *)
val seed :
  ?log:(string -> unit) ->
  t ->
  import:(branch:string -> ?start:string -> string -> (unit, string) result) ->
  upstream:(string * string) list option ->
  start:string ->
  ([ `Created | `Up_to_date | `Updated ], string) result

(** A sandbox's code from a branch already pushed (e.g. coalesce/<task>),
    checked out as [start], and the base branch beside it: for a review
    (SPEC §10.4, Reviews; [start] review/<task>), an answer, or work taken
    over (d9v64j5b; [start] the branch itself). The branch once, when the
    sandbox is new ([upstream] is [None]); then only the base branch: put
    there if it is not yet (its import failed after the branch's,
    1zqf8d7w), else brought up to date as {!seed} does (ckp0nwm0: a
    review's or an answer's sandbox follows the base too). [at]: the branch
    is gone from the repository; the sandbox gets it at this commit, which
    the mirror has (vqb3pgz0), and the mirror no branch of that name. *)
val seed_branch :
  ?at:string ->
  t ->
  import:(branch:string -> ?start:string -> string -> (unit, string) result) ->
  upstream:(string * string) list option ->
  branch:Task_branch.t ->
  start:string ->
  ([ `Created | `Up_to_date | `Updated ], string) result

(** A branch already pushed, imported into a sandbox beside what is checked
    out there, not checked out itself (a workstream member's pushed work in
    a new sandbox of its root, twfe5hap). *)
val import_branch :
  t -> import:(branch:string -> ?start:string -> string -> (unit, string) result) -> branch:Task_branch.t -> (unit, string) result

(** Why a push did not happen (t56b6ag3):
    - [Refused]: a decision of ours, on git's plain answer (a non-zero
      exit; git killed or cut by its ceiling decided nothing): the bundle
      does not verify, carries other refs, or is not a fast-forward of what
      was pushed;
    - [Rejected]: the repository's (a status line "!" for the ref in
      [git push --porcelain]), of [head], which the mirror goes on holding
      ({!held}). The mirror is fetched then, and the error says whether others
      pushed to the branch (hwxkwtg1);
    - [Not_in_mirror]: a failure that may pass before the mirror kept the
      work: exported again from the sandbox. [`Mirror]: the fetch from the
      bundle, the mirror's own git. [`Pushed_unknown]: it is not a
      fast-forward of the branch as the mirror has it, and the mirror's last
      fetch failed, so what is pushed now is not known (2yngrpsp);
    - [In_mirror]: the mirror keeps the work at [head], not pushed: the
      push failed for a reason that may pass ([tried]: a connection, an
      authentication, the forge's server, the git ceiling), or was not
      tried ([receive ~push:false]); pushed again by {!push}, from the
      mirror alone;
    - [Not_over_pending]: the mirror keeps another head for the branch, not
      pushed yet ([pending], its pending ref), that the task's typed value
      says waits ([waiting]; a pending ref at any other head is stale and
      moved, what it leaves kept, {!held}: F3 of coalesce-e8's review of
      B2b-2's plan), which the
      bundle's head does not contain (a rewrite of work exported but not pushed: 80f2dfbq,
      coalesce-e8's F2 on b9f6750). Nothing is moved: the waiting head
      stays, for {!push};
    - [There]: nothing to push: the repository has [head], under another's
      push to the task's branch, or in the base ([commits] over it), by a fetch
      that answered (k6k0dx2k). Nothing is moved. An answer of its own, since
      that it is there doesn't say that it is this export's work: the caller
      checks that as for [In_mirror]. From {!receive} only.
    Trying again changes nothing for the first two, nor for [Not_over_pending]
    while the branch stays as it is. *)
type failure =
  | Refused of string
  | Rejected of { head : string; error : string }
  | Not_in_mirror of { error : string; cause : [ `Mirror | `Pushed_unknown ] }
  | In_mirror of { head : string; error : string; tried : bool }
  | Not_over_pending of { pending : string; error : string }
  | There of { head : string; commits : int }

(** Take a bundle a sandbox exported for branch [ref_] (e.g.
    coalesce/<task>), and push it: [git bundle verify] in the mirror (its
    prerequisites, commits the host gave, must be there), its only head must
    be refs/heads/[ref_], then a fetch into the mirror, taken only as a
    fast-forward of the branch already pushed (the agent never rewrites
    what it exported; after a failed fetch, tried again and not refused;
    [There] if the repository has it already, unless it goes back on
    [pushed]),
    kept under refs/coalesce-pending/[ref_] (out of
    the refs a fetch resets), and {!push} unless [push] is false (the
    repository is waited for: then [In_mirror], not tried). The branch's
    new tip, and how many commits it has over the base branch.

    The caller fetches first ({!fetch}): only a fetch that failed leaves
    "not a fast-forward" to be tried again. Without one in this run, the
    mirror is taken as up to date, and it is refused for good.

    [pushed]: the commit last recorded as pushed for the task, in full or
    abbreviated. A head without it, though the repository still has it, took
    back pushed work: refused, as any rewrite. Without [pushed] (nothing says
    what was pushed: a host stopped before its first record, the link removed),
    that can't be told from another's push on top, and it is [There]. *)
val receive : ?push:bool -> ?waiting:string -> ?pushed:string -> t -> ref_:Task_branch.t -> string -> (string * int, failure) result

(** A commit's parents, in the mirror ([sha] checked as a commit name
    first). *)
val parents : t -> string -> (string list, string) result

(** Put [ref_]'s pending ref back to [was] (none: removed), only if it is
    still at [head] where a {!receive} moved it: a push the host decided
    against (80f2dfbq, B2b-1's fence), the mirror left as it was, the work
    a waiting push names kept. [head], just taken from the sandbox and
    recorded nowhere, is let go. *)
val restore_pending : t -> Task_branch.t -> was:string option -> head:string -> unit

(** Push [head] to [ref_] at the repository, not forced, if the mirror
    {!keeps} it (otherwise [Not_in_mirror]: the mirror was made again, or
    lost it); its pending ref goes once it is pushed, never for a refusal
    (fkdqv3ck). A pending ref ahead of [head] stays, whatever becomes of the
    push.

    Refused by the repository, it is fetched: if the task's branch or the base
    has [head] (an earlier push that landed, another's on top since), it is
    pushed, and the mirror's branch stays as fetched (ch9bsx2z). If that can't
    be told, [In_mirror], tried again: never a refusal, which is final. *)
val push : t -> ref_:Task_branch.t -> head:string -> (string * int, failure) result

(** How git ended, from {!process_runner}'s error (its own first line):
    a plain non-zero exit, killed or cut by the ceiling, or another
    runner's error. *)
type ended = Exited of int | Killed | Other

val ended : string -> ended

(** The forge's refusal of [ref_] in an error of [push]: its porcelain
    status line, read from the stdout section of {!process_runner}'s
    error only, with git's summary: for the tests. *)
val refusal : ref_:Task_branch.t -> string -> string option
