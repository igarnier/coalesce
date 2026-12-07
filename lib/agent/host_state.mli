(** The agent host's state across its runs, per task (SPEC §10.4, Sessions
    in sandboxes): the session its agent holds, a prompt in flight and
    what it delivers, the permission question last asked, the tools'
    server's name. Kept in a file with sandboxes; not kept otherwise. *)

open Coalesce_core

(* Per task. [prompt]: the id (JSON text) of the session/prompt
   in flight. *)
(** A permission question asked: its request's id (a request with this id
    is the same one, sent again), its entry, and whom it was put to.
    Written only once the post has returned and the task's waiting names
    that entry. *)
type permission = { request : string; question : Entry.Key.t; asked : Handle.Set.t }

type agent_state = {
  channel : string;
  session : string;
  prompt : string option;
  acks : string list;  (** the notifications the prompt in flight delivers *)
  permission : permission option;  (** the permission question last asked *)
  tools_name : string option;
      (** the name the session knows the coalesce tools' server by
          (the session's [tools]): a session still live in its agent after a
          restart of the host keeps it *)
  prompted : bool;
      (** [false]: this host has no evidence that the session received its
          first prompt (e9qa1d9t); a resume then sends it its first prompt,
          not "continue". Written [false] when the session is opened,
          before the board records it, so that a stop anywhere between its
          opening and its first prompt leaves [false]; [true] at the first
          evidence the agent took a prompt: an update of its own work
          ({!took_kind}) while a prompt is in flight, or the prompt's
          response with a stop reason. Not on the request's sending alone:
          a prompt lost with its agent would leave a session told to
          continue without its protocol, the worse failure; the cost is a
          first prompt sent twice to an agent that took it and died before
          showing it. *)
}

type t

(** Loaded from [file] if any (a missing or unreadable file: empty). A
    record lacking a required field ([channel], [session], [prompted]) is
    left out, the task then without saved state (its session, if the
    board names one, resumed and told to continue). *)
val create : file:string option -> log:(string -> unit) -> t

(** Whether its file was read at {!create} (or there is none to read): a
    missing or unreadable one is [false], its turns not known (A9's second
    case in g028244k's model). *)
val read : t -> bool

val find : t -> Id.t -> agent_state option

(** Asked only when {!find} gives no record: why the task's [session],
    which the board names, has none (5ebk0g4g). [true]: it had one, dropped
    at its end with nothing undelivered (a sandbox suspended while its
    question waits), and is taken to have had its first prompt. Two
    exceptions, told to continue all the same: its fiber failed on a live
    link before that prompt was taken; or its agent answered that prompt
    with an error, then went. [false]: not known, as no file is kept, or the
    file was not read at {!create} and the session is an earlier run's. *)
val dropped : t -> Id.t -> session:string -> bool

(** Change a task's state ([None]: none), saved at once. Without a file,
    nothing is kept. *)
val set : t -> Id.t -> (agent_state option -> agent_state option) -> unit

(** A session just opened (session/new answered), before the board
    records it: its record, [prompted = false], replacing the task's. A
    record of a session the board never got is harmless: a resume acts
    only on the record of the session the board names. *)
val opened : t -> Id.t -> channel:string -> session:string -> unit

(** The task's session will not be resumed: the record kept for that is
    dropped. One with a prompt in flight is left: it is what ends the turn
    an earlier run started, and frees its sandbox. *)
val drop_kept : t -> Id.t -> unit

(** Evidence that [session] took a prompt: its record (only if of that
    session) [prompted = true]; saved only when that changes. *)
val prompt_taken : t -> Id.t -> session:string -> unit

(** The [sessionUpdate] kinds that are the agent's own work on a prompt
    (its message, its thought, a tool call, a plan): evidence that it took
    the prompt in flight. Not the updates an agent sends unprompted
    (available_commands_update, current_mode_update). *)
val took_kind : string -> bool

val iter : t -> (Id.t -> agent_state -> unit) -> unit
val tasks : t -> Id.t list
