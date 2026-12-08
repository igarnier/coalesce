(** The coalesce toolset (SPEC §10.5): what an agent may do on the board,
    as MCP tools over the typed client, served by an {!Mcp} server.

    What every tool keeps, by the one wrapper that makes each (w32dh5ga):
    - **the session's limits** ({!Limits}, hyvyfy85): a call past them is
      refused before anything is done; a write is any tool but the reads
      (context, get_artifact, list_artifacts, list, project_log);
    - **what reaches the agent goes through {!Coalesce_core.Shown}**
      (n230e9a9): results, refusals and any other exception's message, so
      that no text from the board reaches it raw;
    - **the scope:** every tool defaults to the [scope] task (the
      session's task); writes outside the scope's subtree are refused,
      reads are allowed in the whole project. *)

open Coalesce_core

(** Signals for the agent host: the agent asked a question, completed a
    task, or gave its verdict. *)
type event =
  | Asked of Id.t
  | Completed of Id.t
  | Reviewed of { task : Id.t; approve : bool; body : string }

type config = {
  client : Coalesce_client.Client.t;
  project : string;
  scope : Id.t option;  (** the subtree the agent works on; [None]: the whole project *)
  round : int option;
      (** a review's session: the round of [scope] it reviews, sent with its
          verdict there (4dpmaecz); the agent does not say it *)
  on_event : event -> unit;
}

(** Which tools a session gets: all of them ([`Own]), or only those of a
    review or of an answer on someone else's task (no write there but its
    verdict, or its reply). *)
type mode = [ `Own | `Review | `Answer ]

(** A tool as offered: made only by the wrapper, which applies the
    session's limits, checks the tool's declared access before its body
    runs (a write's targets in the session's scope; the project's root only
    without a scope), and puts every error through Shown. So a tool added
    later cannot skip any of them: a raw [Mcp.tool] cannot be offered. *)
module Tool : sig
  type t

  val name : t -> string

  (** What it was declared to do: read only; write targets checked against
      the scope; or write outside the scope, for this reason (a verdict on
      another's task, the project's own log). *)
  val access : t -> [ `Read | `Writes | `Writes_outside of string ]
end

(** Which tools each mode offers: in a review or an answer session, the
    reads, and only these writes. *)
val visit_writes : mode -> string list

(** Every operation of the API (Operations), each offered by tools,
    reached through another, or withheld with the reason: the toolset's
    surface, checked complete by {!Coalesce_api.Operations.check}. *)
val surface : ?limits:Limits.t -> config -> Tool.t list Coalesce_api.Operations.offer Coalesce_api.Operations.t

(** The server of these tools for one session, with its instructions (a
    task mentioned to a person is a link to its page; a decision that is
    someone else's is asked on the board). [limits]: what the session may
    write (the host gives one per session, as does [coalesce mcp]). *)
val server : ?name:string -> ?mode:mode -> ?max_in_flight:int -> ?limits:Limits.t -> config -> Mcp.t

(** For tests only. *)
module For_tests : sig
  (** A tool declared as writing, with no target: the wrapper refuses it
      (a bug in a tool, shown as an internal error), its body never run. *)
  val writes_nothing : config -> Mcp.tool
end
