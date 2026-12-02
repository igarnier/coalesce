(** The typed client of API v1 (SPEC §9.2), as the CLI, the agent host and
    the MCP tools use it. Every call returns [Ok value] or [Error e], [e]
    the server's error or a transport or decoding problem.

    A client holds its server and its bearer token; the type is abstract,
    so the token is sent on its requests and read by nothing else (w32dh5ga).
    Each request runs on a switch of its own: a connection is closed when
    its request ends, never held as long as the client (a leak, once, in
    the long-running agent host). *)

open Coalesce_core
open Coalesce_api
open V1

type error =
  | Api of Api_error.t  (** the server's answer (SPEC §9.2) *)
  | Transport of string  (** cannot reach the server *)
  | Decode of string  (** unexpected response *)

val pp_error : Format.formatter -> error -> unit

type t

(** A client of [server] (e.g. [http://127.0.0.1:7777]), with [token] as
    its bearer token, if any. *)
(** [deadline]: an ordinary request's, in seconds (default
    {!Coalesce_request.Deadline.request}); a long poll's is its wait and a
    margin. *)
val make :
  ?deadline:float -> sw:Eio.Switch.t -> net:[> [> `Generic ] Eio.Net.ty ] Eio.Net.t -> server:string -> ?token:string -> unit -> t

(** Its server's URL, as given. *)
val server : t -> string

(** Its token, for one use only: handing the client's own credentials to
    a process it starts on its behalf (the dispatcher's command, SPEC
    §10.3, as [COALESCE_TOKEN]). That process then has the dispatcher's
    full rights, for as long as it runs: the decision this name records.
    Nothing else reads it. *)
val token_for_child : t -> string option

(** Run [f] with idempotency keys (SPEC §9.2) derived from [base] on its
    writes: each carries ["<base>:<n>"], [n] counting the writes from 0, so
    that running the same code again with the same base acts only once.
    [base] must identify one logical operation; a long one is hashed (keys
    are at most 255 characters). *)
val with_idempotency : string -> (unit -> 'a) -> 'a

(** For tests only: what the typed calls cannot send. No headers can be
    given (the host's mark, {!As_host}, is sent by nothing else). *)
module For_tests : sig
  (** A request under /api/v1 with [body] as its JSON body, as given (a
      malformed one, to test the server's answer): its status and body. *)
  val json_body : t -> Http.Method.t -> string list -> string -> (int * string, error) result
end

(** {1 Discovery} *)

(** The server's identity (GET /api's ["id"], bcne8w4x); [None] from a
    server older than it. *)
val server_id : t -> (string option, error) result

(** What one write may hold on the server (GET /api's ["sizes"],
    vebfwbj9); the defaults from a server older than it. *)
val server_sizes : t -> (Coalesce_core.Sizes.t, error) result

val versions : t -> (string list, error) result
val whoami : t -> (Principal.t, error) result

(** {1 Projects and members} *)

type project_entry = { id : string; name : string; role : Role.t }

val projects : t -> (project_entry list, error) result
val create_project : t -> id:string -> name:string -> (project_entry, error) result

(** [warnings]: with its warnings W1–W3 (SPEC §3.6), computed on demand. *)
val project : ?warnings:bool -> t -> string -> (Project_info.t, error) result

(** The web UI's page of a task (SPEC §10.2), on this client's server. *)
val task_url : t -> string -> Id.t -> string

(** Set ([Some]) or remove ([None]) the project's repository (admins). *)
val set_repository : t -> string -> Project_info.repository option -> (Project_info.t, error) result

(** Artifacts a task (or the project) may have at most (project admins;
    1 to 100000), ydc9why4. *)
val set_max_artifacts : t -> string -> int -> (Project_info.t, error) result

(** The principals asked to review every pull request (SPEC §10.4). *)
val set_reviewers : t -> string -> Handle.t list -> (Project_info.t, error) result

val members : t -> string -> (Member.t list, error) result

(** [reassign_to]: who takes [h]'s open tasks when it becomes a viewer
    (SPEC §1.3); without it, a 409 [holds_tasks] lists them. *)
val set_member : ?reassign_to:Handle.t -> t -> string -> Handle.t -> Role.t -> (Member.t, error) result

val remove_member : ?reassign_to:Handle.t -> t -> string -> Handle.t -> (unit, error) result

(** {1 Tasks} *)

(** GET .../tasks's filters; {!no_filter}, then the fields wanted. *)
type filter = {
  under : Id.t option;
  owner : Handle.t option;
  status : string option;
  label : string option;
  readiness : State.Readiness.t option;
  leaf : bool option;
  prefix : string option;
  waiting_on : Handle.t option;  (** open questions waiting on this principal *)
}

val no_filter : filter
val tasks : t -> string -> filter -> (Task_view.t list, error) result
val task : t -> string -> Id.t -> (Task_view.t, error) result

(** Resolve a full id or a unique prefix (≥ 4 characters, SPEC §10.1). *)
val resolve : t -> string -> string -> (Id.t, error) result

(** The writes on a task. [etag]: sent as If-Match (SPEC §9.2), the write
    refused if the task changed since. *)

val create_task : t -> string -> Op.create -> (Write_result.t, error) result
val edit_task : ?etag:string -> t -> string -> Id.t -> Op.patch -> (Write_result.t, error) result
val delete_task : ?etag:string -> t -> string -> Id.t -> (Write_result.t, error) result
val move : ?etag:string -> t -> string -> Id.t -> Id.t option -> (Write_result.t, error) result
val start : ?etag:string -> t -> string -> Id.t -> (Write_result.t, error) result
val release : ?etag:string -> t -> string -> Id.t -> (Write_result.t, error) result

(** O15: the host's work on the task given up, saying why (a person: the
    owner, an agent's sponsor, or a project admin). *)
val give_up : ?etag:string -> t -> string -> Id.t -> reason:string -> (Write_result.t, error) result

(** O16: a refusal of the host's work lifted (as O15). *)
val lift : ?etag:string -> t -> string -> Id.t -> (Write_result.t, error) result

(** C1's wipe (g028244k's model §6; 80f2dfbq, 7b1b): every task's typed
    value emptied, for a switch after going back; how many were. A
    project admin's; refused ([409], [reason: hosts_running]) while an
    agent host of a project member holds its lease. *)
val wipe_hosted : t -> string -> (int, error) result

val assign :
  ?etag:string -> t -> string -> Id.t -> ?owner:Handle.t -> steal:bool -> unit -> (Write_result.t, error) result

val claim : ?etag:string -> t -> string -> Id.t -> steal:bool -> (Write_result.t, error) result

val complete :
  ?etag:string -> t -> string -> Id.t -> force:bool -> ?reason:string -> unit -> (Write_result.t, error) result

(** A reviewer's verdict on a task in review (O13), with what to say. *)
val review : t -> string -> Id.t -> approve:bool -> ?body:string -> unit -> (Write_result.t, error) result

val reopen : ?etag:string -> t -> string -> Id.t -> reason:string -> (Write_result.t, error) result
val cancel : ?etag:string -> t -> string -> Id.t -> reason:string -> (Write_result.t, error) result
val dep_add : t -> string -> dependent:Id.t -> prereq:Id.t -> (Write_result.t, error) result
val dep_rm : t -> string -> dependent:Id.t -> prereq:Id.t -> (Write_result.t, error) result
(** A task's context; [limit] and [before]: a page of its timeline (the
    latest [limit] items, before the item whose cursor is [before]; the
    context says the total, and the cursor of the page before). [bounded]:
    the agents' bundle, every section bounded by the server (SPEC §5.3). *)
val context :
  ?inline:bool ->
  ?limit:int ->
  ?max_bytes:int ->
  ?before:string ->
  ?pinned:bool ->
  t ->
  string ->
  Id.t ->
  (Context.t, error) result

(** The agents' bundle (SPEC §5.3, [bounded=true]): bounded where it is
    built, under 1 MiB, in its own narrow types. *)
val bundle : ?inline:bool -> ?before:string -> t -> string -> Id.t -> (V1.Bundle.t, error) result

val timeline : ?limit:int -> ?before:string -> t -> string -> Id.t -> (Timeline.item list, error) result

(** {1 Logs and artifacts} *)

(** A log's entries, with their keys. *)
val log : t -> string -> Entry.target -> (Entry.logged list, error) result

(** A log's entries (their contents). *)
val entries : t -> string -> Entry.target -> (Entry.t list, error) result

(** Post an entry; its revision. [resolve]: it also closes the question
    it replies to (SPEC §5.1). *)
val post :
  ?choices:string list ->
  ?resolve:bool ->
  t ->
  string ->
  Entry.target ->
  Entry.kind ->
  string ->
  (string option, error) result

(** A posted entry: its revision, and its key in its log. *)
type posted = {
  revision : string option;
  entry : Entry.Key.t;
  asks : Handle.Set.t option;  (** for a question it opens: whom it asks *)
}

(** The agent host's own writes (SPEC §5.1): a client of its own type,
    whose requests carry the host's mark (X-Coalesce-Via: host). Its type
    keeps it apart from the plain client: the tools the host serves its
    agent take a plain one, so whatever the agent writes is unmarked.
    Nothing else in this interface can send the mark's header. Two writes:
    posts (marked [via_host] in the log), and edits, the only way an
    agent's [host.] fields are written (vsvf20m2); the mark changes nothing
    else about a request (the owner check still applies). *)
module As_host : sig
  type client := t
  type t

  (** The escape hatch, by design: whoever holds the agent's token may act
      as its host. The host does; so does a person running [coalesce agent
      reset] for that agent. *)
  val of_client : client -> t

  val post :
    ?choices:string list ->
    ?resolve:bool ->
    t ->
    string ->
    Entry.target ->
    Entry.kind ->
    string ->
    (posted, error) result

  (** A task's edit, marked: for the host's own fields. *)
  val edit_task : ?etag:string -> t -> string -> Id.t -> Op.patch -> (Write_result.t, error) result

  (** The host's typed writes of its value (O14), in order, all or none:
      guarded by their own compare-and-sets (no etag); a stale one is a
      409 [stale], to read again. *)
  val update_hosted : t -> string -> Id.t -> Hosted.update list -> (Write_result.t, error) result
end

(** Artifact paths go as one segment each side of '/', encoded by the
    URL's path (the server decodes each once, SPEC §5.2). *)

val artifacts : t -> string -> Entry.target -> (string list, error) result
val artifact : t -> string -> Entry.target -> string -> (string, error) result
val put_artifact : t -> string -> Entry.target -> string -> string -> (string option, error) result
val remove_artifact : t -> string -> Entry.target -> string -> (string option, error) result

(** {1 Inbox and live updates} *)

(** Unread notifications; [wait]: long-poll that many seconds for one. *)
val inbox : ?project:string -> ?wait:int -> t -> (Notification.t list, error) result

(** Acknowledge them, all or by id; how many were. *)
val ack : t -> [ `All | `Ids of string list ] -> (int, error) result

(** Read the live-updates stream (GET /api/v1/events, SPEC §6.3), calling
    [f] on each event, in order, until it returns [`Stop] (the connection is
    then closed) or the server ends the stream. [projects] restricts the
    stream to these projects. *)
val events : ?projects:string list -> t -> (Live.t -> [ `Continue | `Stop ]) -> (unit, error) result

(** An SSE body read to its end, or until [f] says [`Stop]: the one loop
    of the live stream and of the control plane's events (xmtg3j0s). The
    events of each chunk in order, then the decoder's failure if any (past
    its bounds, bgpv2ctd), which ends the stream: [`Stream why]. [`Event e]:
    [f]'s own error. Exceptions are the caller's. *)
val read_events :
  _ Eio.Flow.source ->
  (Sse.event -> ([ `Continue | `Stop ], 'e) result) ->
  (unit, [ `Stream of string | `Event of 'e ]) result

(** {1 Principals, profiles and tokens} *)

val principals : t -> (Principal.t list, error) result

(** Take or renew [h]'s lease as [holder] (an agent host, §9.2) for [ttl]
    seconds; a conflict when another host holds it, unless [force]. *)
val lease :
  ?force:bool -> ?offers:Offers.t -> t -> Handle.t -> holder:string -> host:string -> ttl:int -> (unit, error) result

(** [deadline]: this request's, in seconds (default the client's); a host
    stopping gives a short one (the lease lapses by itself anyway). *)
val release_lease : ?deadline:float -> t -> Handle.t -> holder:string -> (unit, error) result

(** Who is online: the principals whose agent host holds their lease. *)
val presence : t -> (Presence.t list, error) result

val add_principal :
  t ->
  handle:Handle.t ->
  kind:Principal.kind ->
  ?display_name:string ->
  ?sponsor:Handle.t ->
  ?profile:string ->
  unit ->
  (Principal.t, error) result

(** Set ([Some]) or remove ([None]) an agent's profile (server admins, or
    its sponsor). *)
val set_profile : t -> Handle.t -> string option -> (Principal.t, error) result

(** Disable (revoked at once, then leaving every project: its open tasks to
    [reassign_to]) or enable a principal (server admins, SPEC §1.3); with
    what disabling left, per project. *)
val set_disabled :
  ?reassign_to:Handle.t -> t -> Handle.t -> bool -> (Principal.t * Principal.left list * Handle.t list, error) result

(** An agent's sponsor (server admins): an existing, enabled human. *)
val set_sponsor : t -> Handle.t -> Handle.t option -> (Principal.t, error) result

(** Set ([Some]) or remove ([None]) a principal's GitHub login (server
    admins, its sponsor, or the principal itself). *)
val set_github : t -> Handle.t -> string option -> (Principal.t, error) result

(** Agent profiles (§9.2). *)
(** Agent profiles: an invalid one (stored before a rule it breaks) with
    why. *)
val profiles : t -> (Profile.entry list, error) result

val profile : t -> string -> (Profile.t, error) result

(** Create or replace a profile (server admins). *)
val put_profile : t -> Profile.t -> (Profile.t, error) result

val delete_profile : t -> string -> (unit, error) result
val tokens : t -> Handle.t -> (Token_info.t list, error) result

(** A new token for [h]: its id, and the token itself (shown once).
    [projects], [role_cap]: a restricted token (SPEC §1.2, wq8n4gkc). *)
val create_token :
  t ->
  Handle.t ->
  ?name:string ->
  ?expires_at:Timestamp.t ->
  ?projects:string list ->
  ?role_cap:Role.t ->
  unit ->
  (string * string, error) result

val revoke_token : t -> Handle.t -> string -> (unit, error) result

(** Set [h]'s password (SPEC §1.2): one's own, or anyone's as a server
    admin. [current] is only required from a web session. *)
val set_password : t -> Handle.t -> ?current:string -> string -> (unit, error) result
