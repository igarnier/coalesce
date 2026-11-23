(** [registry.json] (SPEC §9.3): principals, API tokens (hashed), password
    hashes (argon2id, §1.2), projects and their members, agent profiles.
    Small and rarely written: always rewritten whole.

    Read freely; changed only through the functions below, each of which
    saves the registry in the data directory before it returns. *)

open Coalesce_core
open Coalesce_api
open V1

type token = {
  id : string;
  principal : Handle.t;
  hash : string;  (** BLAKE2b-256 of the token, hex *)
  name : string;
  created_at : Timestamp.t;
  expires_at : Timestamp.t option;
}

type project = { id : string; name : string; branch : string; members : Role.t Handle.Map.t }

type t = private {
  mutable principals : Principal.t Handle.Map.t;
  mutable tokens : token list;
  mutable passwords : string Handle.Map.t;  (** argon2id PHC strings (Password) *)
  mutable projects : project list;
  mutable profiles : Profile.t list;  (** agent profiles (§9.2), by name *)
}

(** For [admin init] only: an empty registry, not saved yet (the first
    change saves it). *)
val empty : unit -> t

(** [None] when the data directory has no registry yet. Fails on one that
    does not parse. *)
val load : Datadir.t -> t option

(** {1 Changes, each saved} *)

(** Add or replace a principal. *)
val set_principal : Datadir.t -> t -> Principal.t -> unit

val set_password : Datadir.t -> t -> Handle.t -> string -> unit

(** Add or replace a profile, by name. *)
val set_profile : Datadir.t -> t -> Profile.t -> unit

val remove_profile : Datadir.t -> t -> string -> unit

(** Create a token for [principal]; returns it and its secret, which is not
    stored (only its hash). *)
val new_token :
  Datadir.t -> t -> principal:Handle.t -> name:string -> now:Timestamp.t -> ?expires_at:Timestamp.t -> unit -> token * string

(** Revoke [principal]'s token [id]: whether there was one. *)
val remove_token : Datadir.t -> t -> principal:Handle.t -> id:string -> bool

val add_project : Datadir.t -> t -> project -> unit

(** Replace the project of that id. *)
val update_project : Datadir.t -> t -> project -> unit

(** {1 Reads} *)

(** The enabled principal whose unexpired token this secret is. *)
val authenticate : t -> now:Timestamp.t -> string -> Principal.t option

val token_info : token -> Token_info.t
val find_project : t -> string -> project option

(** The caller's role in a project. Server admins are admins everywhere. *)
val role : t -> Principal.t -> project -> Role.t option

(** Members (role at least [Member], not disabled) may own and watch tasks,
    and review (§1.3). *)
val is_member : t -> project -> Handle.t -> bool
