(** What became of a task's earlier work, told to its agent before its
    next session's first prompt (76bc52rg, Ilias's choice 1 and 2).

    A task of this host's principal, not done, whose last link to its own
    branch ([coalesce/<task>@<head>], the export's) names a head, and
    whose branch the mirror says is gone from the repository: its earlier
    round was pushed, then merged or dropped. The forge says which, through
    the task's pull request link, believed only when its branch is the
    task's and its head is, or contains, the earlier head (a link is the
    task's, which its agent may edit); without a forge, or without such an
    answer, the mirror says merged when the base holds the earlier head,
    and otherwise the host says it cannot tell.

    A last link whose head is no commit's hex name (as the export writes
    it) is no earlier work: a link is the task's, which whoever may edit
    the task can write, and its text never reaches the agent.

    The mirror is as of its last fetch, which prunes: an attach's seeding,
    an export, and the base branch's following ([follow] seconds) of a
    live link. At a resume on a live link, a branch deleted since that
    last fetch is still seen there: nothing is told then, and it is at the
    next start. That errs on the silent side, and a fetch at every resume
    of a task with a pushed branch would cost more than it buys. *)

open Coalesce_api
open V1

(** Whether the earlier work's pull request was merged (by the forge, or by
    the base holding the head), closed without being merged, or neither is
    known. *)
type case = Merged of Coalesce_forge.Forge.change option | Kept of Coalesce_forge.Forge.change | Unknown

(** The head the board says the task's work was last pushed at: its typed
    work's, at the forge, else its last commit link's
    ([coalesce/<task>@<head>]), which a change of owner leaves where it
    empties the typed work (2yngrpsp). Not a typed head that was not pushed
    (waiting, refused). A local host writes the same link for a head it
    never pushed. [None]: never pushed, as far as the board says. *)
val pushed_head : Task_view.t -> string option

(** How a sandbox's own branch of a task, at [local], stands to the work
    pushed on it, at [pushed] in the mirror (hwxkwtg1): it has it; it is
    behind it; or it may lack some (neither holds the other, or the mirror
    lacks [local], with commits never exported). A head that the task's typed
    work records at the forge is our own push, from this sandbox, if the task
    is [me]'s: a change of owner empties it. For another's task, it is their
    host's. *)
type standing = Has_it | Behind | May_lack_it

val standing : Code.t -> me:Coalesce_core.Handle.t -> Task_view.t option -> local:string -> pushed:string -> standing

(** The earlier head and what to tell the agent, if there is something to
    tell and the session starting has not been told of that head: a new
    session ([fresh]) always is; a session resumed with its history, unless
    the told mark ({!mark}) names that head. The branch is believed gone only
    by a mirror that can tell: one that has the commit pushed, or just fetched,
    which this does if it must (rtfvdnq5). [Error]: it cannot be told now. *)
val check : Workstream.t -> fresh:bool -> Task_view.t -> ((string * Coalesce_core.Shown.t) option, string) result

(** For a new pull request's body: a sentence naming the earlier work the
    agent was told of, with its pull request only when the forge's answer
    about it is believed; [None] when the agent was told of none. *)
val in_body : Workstream.t -> Code.t -> Task_view.t -> string option

(** Said: the session starting was told of [head], the told mark
    [Earlier_work head] (one of its kind; 80f2dfbq, B4b). *)
val mark : Workstream.t -> Task_view.t -> string -> unit
