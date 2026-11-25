(** A principal's workstreams (SPEC §10.4), over task views: the agent
    host's rule (its sandboxes) and the web UI's Agents page (what it
    shows), one definition so that the two never disagree about which
    sandbox a task is in (xmtg3j0s). Pure. *)

open Coalesce_core

(** Not terminal. *)
val open_ : V1.Task_view.t -> bool

(** A workstream: a task assigned to the principal and the part of its
    subtree that stays the principal's. One sandbox serves it, and one
    agent session works in it. Its root: the topmost task, among a task and
    its ancestors, owned by [me] and open, reached through tasks owned by
    [me] and open. A task of [me]'s own is in its workstream's; another's
    (a visit: a review, an answer) is its own sandbox's, wherever it
    sits. *)
val root_of : me:Handle.t -> V1.Task_view.t Id.Map.t -> Id.t -> Id.t

(** The open workstreams: each root with its members ([me]'s open tasks
    under it), roots in id order, members in id order with the root
    first. *)
val list : me:Handle.t -> V1.Task_view.t Id.Map.t -> (Id.t * V1.Task_view.t list) list
