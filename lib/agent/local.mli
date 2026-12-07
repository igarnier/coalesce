(** The local agent (SPEC §10.4, without sandboxes): one process serving
    every session, each in a worktree of the code repository on branch
    [coalesce/<task>]; once a task is done, what its agent left is
    committed there and linked from the task. *)

open Coalesce_core
module C = Coalesce_client.Client

type ctx = {
  client : C.t;
  poster : C.As_host.t;  (** the host's own entry writes, marked as its (SPEC §5.1) *)
  project : string;
  me : Handle.t;
  repo : string option;  (** the code repository, if any *)
  worktrees : string;
  git : string list -> (string, string) result;
  log : string -> unit;
}

(** The integration's invariant (vaz0thbc): **a done task of ours with no
    session open has its worktree committed and its branch head linked,
    or its failure said once per run, as of the sweep's last look at it,
    which is at the host's start and whenever the task changes.** A
    worktree edited after a look is not looked at again until then. A worktree is committed only by
    its session's turn end ([Agents.finished]) or by the {!val:sweep} while no
    session is registered on its task, never both at once: both hold the
    task's lock, which a session's registration takes too
    ([Agents.exclusive]). A commit the sweep makes says so, in its message
    and its note: nobody's turn ended there, nobody reviewed it. What is
    left to merge counts the commits on [coalesce/<task>] that none of the
    repository's other local branches holds, whatever is checked out. *)

(** The sweep's memory, a run's: the tasks' locks, the tasks found settled
    (by their etag: any change to the task looks again, as does a new
    run), the failures said, and the paths refused to a session. *)
type sweep

val sweep_state : unit -> sweep

(** One pass: each done task of ours with a worktree, not settled at its
    etag and with no session [registered], integrated if it has something
    to integrate (a worktree not clean, or commits to merge at a head the
    task does not link), or its path refused, which is said (another
    repository's, a plain directory, another branch checked out: the last
    not once the branch's head is linked and the worktree clean); a pass
    over 10 s is logged. *)
val sweep : ctx -> sweep -> registered:(Coalesce_core.Id.t -> bool) -> unit

(** The local agent's place, for its one [link]: every task's session on
    it, in its worktree, integrated once done; no reviews (they need a
    sandbox holding the reviewed branch). *)
val agents : ctx -> sweep -> protocol:(Coalesce_core.Id.t -> string) -> Sessions.link -> Agents.t

(** The working directory of the task's session: its worktree, made, or
    found at its path and checked (b7vre2z2): a worktree of this
    repository, at its top, on the task's branch or detached. [Error]: what
    is there is left as it is, and the reason said on the task, once for
    each reason until a path is accepted; the caller tries again. (Exposed
    for tests.) *)
val workdir : ctx -> sweep -> Coalesce_core.Id.t -> (string, string) result

(** The task's lock, as the sweep and a session's registration take it
    (for tests). *)
val exclusive : sweep -> Coalesce_core.Id.t -> (unit -> 'a) -> 'a
