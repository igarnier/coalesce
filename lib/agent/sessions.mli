(** The agent host's sessions (SPEC §10.4): one per task at most, each on
    a link to an agent; the registry only (who is registered, lookups).
    What runs them is the host's. *)

open Coalesce_core

type item = { text : string; acks : string list; close : bool }

(* A connection to an agent process: the one local agent (shared by every
   session), or a task's agent in its sandbox (one per task). *)
type link = {
  conn : string;
      (** identifies the connection: the relay's channel, or a random id for
          a local agent; in the idempotency keys of tool calls (§9.2) *)
  acp : Acp.t;
  load_session : bool;  (** the agent supports session/load *)
  resume_session : bool;  (** the agent supports session/resume (preferred: no replay) *)
  mcp_mode : [ `Acp | `Http of string | `None ];
      (** how sessions reach the coalesce tools: MCP over ACP, HTTP at this
          base URL, or not at all *)
  mutable alive : bool;
  root : Id.t option;  (** with sandboxes: the workstream root whose sandbox this is *)
  confined : bool;
      (** in a sandbox whose egress is an allow-list (abscind's
          "allowlist"): nothing leaves it but through the host, so its tool
          calls need no approval under [`Auto] *)
}

type session = {
  task : Id.t;
  sid : string;
  link : link;
  queue : item Eio.Stream.t;
  transcript : Buffer.t;
  mutable delivering : string list;
      (** the notifications of the turn in progress, until acknowledged:
          held if the session fails (84jyqfmf §2.7) *)
}

type t

val create : log:(string -> unit) -> t

(** Register a session. One per task: the callers check first; a second
    one replaces the first, said in the log. *)
val add : t -> session -> unit

(** Forget that very session: if another is registered for its task by
    then, it is kept (said in the log). *)
val remove : t -> session -> unit

val find : t -> Id.t -> session option
val mem : t -> Id.t -> bool

(** By its link's connection and its ACP session id. *)
val find_sid : t -> conn:string -> sid:string -> session option

val iter : t -> (session -> unit) -> unit
val exists : t -> (session -> bool) -> bool
