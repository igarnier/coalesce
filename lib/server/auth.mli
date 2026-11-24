(** Who asks (SPEC §9.2): a request authenticated by an API token or a web
    session cookie (with its CSRF token for writes), and what it may reach
    (a project at a role, server admin, oneself). *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1

(** How a request authenticated. *)
type credential = Token | Session of string  (** the session id *)

(** The session cookie's value, if the request carries one. *)
val session_cookie : Api_http.request -> string option

(** The principal [h], if it exists and is enabled. *)
val active_principal : Server_state.t -> Handle.t -> Principal.t option

(** The live session [id] and its principal, if still enabled. *)
val find_session : Server_state.t -> string -> (Sessions.session * Principal.t) option

(** A write with a session cookie carries the session's CSRF token in
    X-CSRF-Token (compared in constant time); a 403 otherwise. *)
val check_csrf : Api_http.request -> string -> unit

(** The caller and how it authenticated: a bearer token first, then the
    session cookie; a 401 otherwise. *)
val authenticate_with : Server_state.t -> Api_http.request -> Principal.t * credential

val authenticate : Server_state.t -> Api_http.request -> Principal.t

(** The project [pid] for [caller] at least at [required], its role and
    its store, synced with what was pushed (Publish): 404 when it does not
    exist or the caller is not in it, 403 when the role is too low. *)
val project_for :
  Server_state.t -> Principal.t -> string -> required:Role.t -> Registry.project * Role.t * Store.t

val require_server_admin : Principal.t -> unit
val require_self_or_admin : Principal.t -> Handle.t -> unit

(** What is done with a principal's API tokens. *)
type token_op = List_tokens | Create_token | Revoke_token

(** Whether [caller] may do [op] on [target]'s tokens (SPEC §1.2, §9.2);
    a 403 naming who may, otherwise. *)
val token_access : Server_state.t -> Principal.t -> token_op -> Handle.t -> unit
