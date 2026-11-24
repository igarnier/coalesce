(** The agent host's state across its runs, per task (SPEC §10.4, Sessions
    in sandboxes): the session its agent holds, a prompt in flight and
    what it delivers, the permission question last asked, the tools'
    server's name. Kept in a file with sandboxes; not kept otherwise. *)

open Coalesce_core

(* Per task. [prompt]: the id (JSON text) of the session/prompt
   in flight. *)
type agent_state = {
  channel : string;
  session : string;
  prompt : string option;
  acks : string list;  (** the notifications the prompt in flight delivers *)
  permission : (string * Entry.Key.t) option;
      (** the permission question last asked: its request's id (a request
          with this id is the same one, sent again) and its entry (the
          question itself), saved once posted *)
  tools_name : string option;
      (** the name the session knows the coalesce tools' server by
          (the session's [tools]): a session still live in its agent after a
          restart of the host keeps it *)
}

type t

(** Loaded from [file] if any (a missing or unreadable file: empty). *)
val create : file:string option -> log:(string -> unit) -> t

val find : t -> Id.t -> agent_state option

(** Change a task's state ([None]: none), saved at once. Without a file,
    nothing is kept. *)
val set : t -> Id.t -> (agent_state option -> agent_state option) -> unit

val iter : t -> (Id.t -> agent_state -> unit) -> unit
val tasks : t -> Id.t list
