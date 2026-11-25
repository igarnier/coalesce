(** Who asks (SPEC §9.2): a request authenticated by an API token or a web
    session cookie (with its CSRF token for writes), and what it may reach
    (a project at a role, server admin, oneself). *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1

(** The session cookie's value, if the request carries one. *)
val session_cookie : Api_http.request -> string option

(** The principal [h], if it exists and is enabled. *)
val active_principal : Server_state.t -> Handle.t -> Principal.t option

(** The live session [id] and its principal, if still enabled. *)
val find_session : Server_state.t -> string -> (Sessions.session * Principal.t) option

(** A request with a session cookie carries its page token (jttk1nm8). *)
val check_page_token : Api_http.request -> Sessions.session -> unit

(** The caller (by a bearer token first, then the session cookie); a 401
    otherwise. *)
val authenticate : Server_state.t -> Api_http.request -> Caller.t

(** The project [pid] for [caller] at least at [required], its role and
    its store, synced with what was pushed (Publish): 404 when it does not
    exist, the caller is not in it, or a restricted token is not for it;
    403 when the role (capped) is too low. At a write's access (member or
    admin), an agent's request is charged one write ({!charge}): every
    write to a project passes here (drpj9vnv). *)
val project_for :
  Server_state.t -> Caller.t -> string -> required:Role.t -> Registry.project * Role.t * Store.t

(** An agent caller's write, against its principal's limits, server-wide
    (drpj9vnv): past one, 429 [rate_limited] with [details.retry_after]
    (and Retry-After); more than a limit in one write, 413. A person's
    passes. *)
val charge : Server_state.t -> Caller.t -> ?writes:int -> ?tasks:int -> ?bytes:int -> unit -> unit

val require_server_admin : Caller.t -> unit
val require_self_or_admin : Caller.t -> Handle.t -> unit

(** What is done with a principal's API tokens. *)
type token_op = List_tokens | Create_token | Revoke_token

(** Whether [caller] may do [op] on [target]'s tokens (SPEC §1.2, §9.2);
    a 403 naming who may, otherwise. *)
val token_access : Server_state.t -> Caller.t -> token_op -> Handle.t -> unit
