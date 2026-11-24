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

(** The local agent's place, for its one [link]: every task's session on
    it, in its worktree, integrated once done; no reviews (they need a
    sandbox holding the reviewed branch). *)
val agents : ctx -> protocol:(Coalesce_core.Id.t -> string) -> Sessions.link -> Agents.t
