(** Web sessions (SPEC §9.2, Web sessions): a cookie naming a session,
    stored as the BLAKE2b-256 hash of its id (never the id), with its
    principal and expiry; kept in the data directory across restarts. And
    the limit on failed password checks. *)

open Coalesce_core

type session = private {
  hash : string;
  page_hash : string;  (** its page token's hash (jttk1nm8) *)
  principal : Handle.t;
  created_at : Timestamp.t;
  expires_at : Timestamp.t;
}

type t

val cookie_name : string

(** Whether [token] is this session's page token (jttk1nm8): compared in
    constant time, by its hash. *)
val page_token_ok : session -> string -> bool

(** The sessions saved in the data directory, those still live. *)
val load : ?ttl:float -> Datadir.t -> t

(** A new session for the principal, saved: it, its id (the cookie's
    value) and its page token, neither stored. *)
val create : t -> Handle.t -> session * string * string

(** How long a session lasts, in seconds. *)
val ttl : t -> float

(** The live session of an id. *)
val find : t -> string -> session option

(** End the session of an id (logout). *)
val remove : t -> string -> unit

(** End the principal's sessions, but [except] (a password change keeps
    the session that made it). *)
val remove_principal : ?except:string -> t -> Handle.t -> unit

(** Every session made to expire at [at] (for tests of expiry). *)
val expire_all : t -> at:Timestamp.t -> unit

(** Failed password checks: at most [max_failures] in [window] seconds per
    key (a handle), then refused until the oldest leaves the window. In
    memory. *)
module Limiter : sig
  val max_failures : int
  val window : float

  type t

  val v : unit -> t

  (** Seconds until the key may try again, if it may not now. *)
  val retry_after : t -> string -> int option

  val failed : t -> string -> unit
  val succeeded : t -> string -> unit
end
