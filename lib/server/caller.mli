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

type t

(** A token's restriction: its projects (None: every one) and its cap. *)
type restriction = { projects : string list option; role_cap : Role.t option }

(** A caller by a token; restricted if the token is. *)
val of_token : Principal.t -> Registry.token -> t

(** A caller by a web session, with its id: never restricted. *)
val of_session : Principal.t -> string -> t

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
