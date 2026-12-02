(** Who asks (SPEC §1.2, §9.2): the principal a request authenticated as,
    and with what, a token (perhaps restricted) or a web session. Abstract
    (wq8n4gkc): handlers know the caller only through this module, so a
    token's restriction cannot be stepped around.

    A **restricted** token (restricted to some projects, or capped at a
    role, or both; never a web session):
    - in its projects: its principal's role there, at most the cap;
    - outside them: nothing; those projects answer as if absent (404);
    - at server level: only what an agent host needs (the server's own
      allow-list), and never as a server admin. *)

open Coalesce_core
open Coalesce_api
open V1

(** A caller exists only for a credential the server has verified: it is
    made by {!authenticate}, and nothing else. *)
type t

(** A token's restriction: its projects (None: every one) and its cap. *)
type restriction = { projects : string list option; role_cap : Role.t option }

val handle : t -> Handle.t
val kind : t -> Principal.kind

(** The principal, as this credential lets it act: a restricted token's
    is never a server admin. For what is shown (whoami) and read (its
    sponsor, its kind). *)
val principal : t -> Principal.t

(** A server admin, through this credential (never with a restricted
    token). *)
val server_admin : t -> bool

val restricted : t -> bool

(** Its restriction, when restricted. *)
val restriction : t -> restriction option

(** The web session's id, when it authenticated with one. *)
val session : t -> string option

(** The token's id, when it authenticated with one. *)
val token_id : t -> string option

(** Whether it may see project [pid] at all (outside a restricted token's
    projects: no). *)
val sees_project : t -> string -> bool

(** Its role in [project]: the registry's (a server admin: Admin), [None]
    outside a restricted token's projects, at most its cap. *)
val role_in : t -> Registry.t -> Registry.project -> Role.t option

(** {1 Authentication} *)

(** The caller of a request: by a bearer token first (restricted if the
    token is), then the session cookie (never restricted; a write needs
    its CSRF token); a 401 otherwise. *)
val authenticate : Server_state.t -> Api_http.request -> t

(** The session cookie's value, if the request carries one. *)
val session_cookie : Api_http.request -> string option

(** The principal [h], if it exists and is enabled. *)
val active_principal : Server_state.t -> Handle.t -> Principal.t option

(** The live session [id] and its principal, if still enabled. *)
val find_session : Server_state.t -> string -> (Sessions.session * Principal.t) option

(** A request with a session cookie, whatever its method, carries the
    session's page token in X-Coalesce-Page-Token (jttk1nm8; compared in
    constant time, by its hash); a 403 [reason: page_token] otherwise. *)
val check_page_token : Api_http.request -> Sessions.session -> unit

(** Whether the request carries its agent host's mark (X-Coalesce-Via:
    host; SPEC §5.1): only an agent's may (a 400 otherwise), and an
    unknown value is a 400. *)
val via_host : Api_http.request -> t -> bool

(** A host older than the marks this server needs (7b): the 409 it is
    answered, [reason: host_too_old], with the version it wrote ([marks],
    from [X-Coalesce-Marks] or the lease's [marks], absent: 0). [via_host]
    refuses with it; a marks header that is not an integer, with a 400. *)
val host_too_old : int -> Api_error.t

(** Who acts, for the operations: a person, or an agent through its host's
    marked client or not ({!via_host}; a person's request carrying the
    mark is a 400). *)
val actor_kind : Api_http.request -> t -> Coalesce_core.Op.actor_kind
