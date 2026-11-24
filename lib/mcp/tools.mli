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
  on_event : event -> unit;
}

(** Which tools a session gets: all of them ([`Own]), or only those of a
    review or of an answer on someone else's task (no write there but its
    verdict, or its reply). *)
type mode = [ `Own | `Review | `Answer ]

(** Every operation of the API (Operations), each offered by tools,
    reached through another, or withheld with the reason: the toolset's
    surface, checked complete by {!Coalesce_api.Operations.check}. *)
val surface : ?limits:Limits.t -> config -> Mcp.tool list Coalesce_api.Operations.offer Coalesce_api.Operations.t

(** The server of these tools for one session, with its instructions (a
    task mentioned to a person is a link to its page; a decision that is
    someone else's is asked on the board). [limits]: what the session may
    write (the host gives one per session, as does [coalesce mcp]). *)
val server : ?name:string -> ?mode:mode -> ?max_in_flight:int -> ?limits:Limits.t -> config -> Mcp.t
