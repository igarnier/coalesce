(** A minimal Agent Client Protocol client (agentclientprotocol.com, v1):
    JSON-RPC 2.0 over the stdio of an agent process, one message per line
    ({!val-start}), or over any message transport ({!over}: the attach
    transport). The client offers no file-system or terminal capability:
    the agent uses its own tools. Used by the agent host (SPEC §10.4).

    A client is abstract (w32dh5ga). It keeps:
    - its requests waiting for an answer, by id. Ids are its own: with
      [id_prefix], ["PREFIX:n"] strings, so that an answer to an earlier
      host's request (another epoch, on an attach channel) is never taken
      for one of ours ([on_stale] gets it instead);
    - once the reader ends (the agent gone), every request waiting, and any
      made later, fails with {!Rpc_error} of code {!is_gone};
    - permission requests in flight: at most {!max_permissions_in_flight} a
      session and {!max_permissions_per_connection} in all; past either,
      answered cancelled at once (not allowed), hyvyfy85;
    - the open tool calls ({!Tool_calls}), for the requests that only name
      one;
    - per session, its model option as the agent last said. *)

type json = Yojson.Safe.t

(** Whose a request's failure is: the agent's own error, with its JSON-RPC
    code ([Agent]); the agent gone ([Gone]: its channel ended, or can no
    longer be written to); an answer this client cannot use ([Unusable]: no
    session id, no model to choose); or none in time ([Silent], 416jscq6: the
    agent may still be there). [Gone] is made only by
    this client: an agent's own error is never it, whatever number it
    sends (rgt4g15b). *)
type code = Agent of int | Gone | Unusable | Silent

(** A request's failure: the agent's error, or the agent gone ({!is_gone}). *)
exception Rpc_error of { code : code; message : string }

(** The agent is gone (its channel ended, or can no longer be written to),
    unlike an error it answered. *)
val is_gone : exn -> bool

(** What the agent tells the client while it works. *)
type update =
  | Message_chunk of string  (** agent_message_chunk, text *)
  | Other of string  (** any other [sessionUpdate] kind, by name *)

(** Why a turn ended (rgt4g15b). *)
module Stop_reason : sig
  type t =
    | End_turn
    | Max_tokens
    | Max_turn_requests
    | Refusal
    | Cancelled
    | Unknown of string  (** another, by name *)

  val to_string : t -> string
  val of_string : string -> t
end

(** A permission option's kind (rgt4g15b). *)
module Option_kind : sig
  type t =
    | Allow_once
    | Allow_always
    | Reject_once
    | Reject_always
    | Unknown of string  (** another, by name: never taken for an allow *)

  val to_string : t -> string
  val of_string : string -> t
end

(** A tool call's kind, as the adapter reports it (rgt4g15b). *)
module Tool_kind : sig
  type t =
    | Read
    | Edit
    | Delete
    | Move
    | Search
    | Execute
    | Think
    | Fetch
    | Switch_mode
    | Other
    | Unknown of string  (** another, or none (""): never taken for [Other] *)

  val to_string : t -> string
  val of_string : string -> t
end

type option_ = { option_id : string; kind : Option_kind.t; name : string }

(** A permission request: what it would run, and the options. The answer is
    [Some optionId] or [None] (cancelled). *)
type permission = {
  title : string;
      (** the request's own ([""]: none), by which the host knows its own tools
          ({!Permissions.own_tool}): never one from the call's updates *)
  what : Tool_calls.what;  (** what is shown of it, from its updates if need be *)
  options : option_ list;
  request_id : string;
      (** the request's JSON-RPC id, as JSON text: the same when a relay sends
          the request again *)
  tool_kind : Tool_kind.t;  (** the tool call's [kind], as the adapter reports it *)
  start : Tool_calls.start option;
      (** the start of the call it names, if the host saw it and nothing
          changed it since ({!Tool_calls.started}): by which the host knows
          its own tools in a Vibe session (ye1r8bv2) *)
}

(** The option to take for one of [kinds], the first kind that has one, then
    in the agent's order: [allow_once] before an [allow_always] listed before
    it, which may outlive the session (45tjqnpy). *)
val pick : permission -> Option_kind.t list -> option_ option

(** The bounds on permission requests waiting at once (hyvyfy85; SPEC's
    Bounds table): per session the agent names, and per connection (a
    session named anew each time would escape the first). *)
val max_permissions_in_flight : int

val max_permissions_per_connection : int

type t

(** What an MCP message for the client's server [server] (MCP over ACP)
    gets: the MCP reply, none (a notification), no such server, or a
    failure. *)
type mcp_handler = server:string -> json -> [ `Reply of json | `No_reply | `No_server | `Failed of string ]

(** Run a client over a message transport until [receive] returns [None]
    (the agent is gone) or [sw] ends. [on_update] and [on_permission] are
    called from the reader fiber; [on_permission] may block (the agent
    waits for it, in a fiber of its own). [on_stale]: a response to a
    request that is not this client's (its id, the message). [on_gone]: a
    request failed as gone ({!is_gone}), or every one will (the reader
    ended, however): the transport's owner ends it then, so that gone always
    means that the link ends (zjpf72g9); may be called again.
    [answer_within]: how long {!initialize} and {!set_model} wait for their
    answer ({!Coalesce_request.Deadline.agent}). Without
    [on_mcp], every MCP server is unknown. *)
val over :
  ?id_prefix:string ->
  ?on_stale:(json -> json -> unit) ->
  ?on_gone:(unit -> unit) ->
  ?answer_within:float ->
  sw:Eio.Switch.t ->
  send:(json -> unit) ->
  receive:(unit -> json option) ->
  on_update:(session:string -> update -> unit) ->
  on_permission:(session:string -> permission -> string option) ->
  ?on_mcp:mcp_handler ->
  log:(string -> unit) ->
  unit ->
  t

(** Start [argv] (with [env]) as an ACP agent and run the client over its
    stdio until [sw] ends; with the process. A line from the agent is at
    most a relay message's size. *)
val start :
  ?stall:float ->
  sw:Eio.Switch.t ->
  process_mgr:[> Eio_unix.Process.mgr_ty ] Eio.Resource.t ->
  env:Eio.Process.Env.t ->
  on_update:(session:string -> update -> unit) ->
  on_permission:(session:string -> permission -> string option) ->
  ?on_mcp:mcp_handler ->
  log:(string -> unit) ->
  string list ->
  t * Process_group.t

(** {1 The methods}

    Each waits for its answer, and raises {!Rpc_error} on an error or once
    the agent is gone; {!initialize} and {!set_model}, also when none comes in
    time. A session's opening and a turn have no deadline. *)

(** What the agent supports, from [initialize]. *)
type agent_info = {
  load_session : bool;
  resume_session : bool;  (** session/resume: reopening without a replay *)
  mcp_acp : bool;  (** MCP servers of type "acp" (MCP over ACP) *)
  mcp_http : bool;  (** MCP servers over HTTP *)
}

val initialize : t -> agent_info

(** A new session in [cwd], with those MCP servers; its id. *)
val new_session : ?mcp_servers:json list -> t -> cwd:string -> string

(** A session's model, if the agent offers one as a config option: its
    config id and current value. *)
val model : t -> session:string -> (string * string) option

(** Choose [session]'s model (session/set_config_option): the agent applies
    it from its next turn. *)
val set_model : t -> session:string -> string -> unit

(** Send a prompt and wait for the end of the turn: the stop reason
    (end_turn, max_tokens, max_turn_requests, refusal, cancelled). [on_id]
    learns the request's id before it is sent. *)
val prompt : ?on_id:(json -> unit) -> t -> session:string -> string -> Stop_reason.t

val cancel : t -> session:string -> unit

(** Reattach to an earlier session; the agent replays it as updates first.
    Only when [initialize] reported [load_session]. *)
val load_session : ?mcp_servers:json list -> t -> session:string -> cwd:string -> unit

(** Reopen an earlier session without its history being replayed. Only
    when [initialize] reported [resume_session]. *)
val resume_session : ?mcp_servers:json list -> t -> session:string -> cwd:string -> unit
