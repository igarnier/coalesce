(** The texts the agent host gives its agents (SPEC §10.4): the protocol at
    the start of a session, a notification as a prompt, a permission
    request as a question. Pure. *)

open Coalesce_core
open Coalesce_api
open V1

(** The agent protocol (docs/agent-protocol.md), below its "---" line: its
    sandbox or local variant, its placeholders filled (task, project, the
    agent, its sponsor). *)
val protocol : sandboxes:bool -> project:string -> me:Principal.t -> Id.t -> string

(** A notification as a prompt: its message, with the entry it is about
    quoted ([entry task key], the one it names; none named, or not found:
    none quoted, never another, shmahnv3), or a hint to re-read an edited
    task. *)
val describe : entry:(Id.t -> Entry.Key.t -> Entry.t option) -> Notification.t -> Shown.t

(** Choice labels for permission options (SPEC §5.1 limits): the option's
    name on one line, cut to fit (at a UTF-8 character boundary, with "…"),
    numbered when two would collide; at most [Entry.max_choices]. *)
val choice_labels : Acp.option_ list -> (string * Acp.option_) list

(** How an agent reopens sessions, for the host's log. *)
val reopening : Acp.agent_info -> string

(** How sessions reach the coalesce tools, for the host's log. *)
val describe_mode : [ `Acp | `Http of string | `None ] -> string

(** [s] as a fenced code block: a fence of backticks longer than any run
    of backticks in [s] (at least three). *)
val code_block : string -> string
