(** [registry.json]'s own format (SPEC §9.3, p1b90ps1): written down once,
    here, field by field, not borrowed from the API's representations, so
    that a change to the API does not change the server's file.

    The reader is strict, since this is the file whose quiet loss of a field
    would be a security change (a token's restriction, a [disabled]):
    - a [version] other than 1 is refused (a newer server's file);
    - an unknown field, at any level, is refused, never dropped at the
      next save;
    - a field that is present must decode, [null] included: a token's
      [projects] or [role_cap] that does not is an error for the whole
      file, never "unrestricted"; [disabled] and [server_admin] are
      required booleans.
    A refusal names what and where; the server does not start on it. *)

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
  issued_by : Handle.t option;  (** who created it (a token from before: unknown) *)
  projects : string list option;  (** restricted to these projects (wq8n4gkc); None: every one *)
  role_cap : Role.t option;  (** its role in a project at most *)
}

type project = { id : string; name : string; branch : string; members : Role.t Handle.Map.t }

(** A stored profile (csdm1w1t): one that passes the check, or one that
    breaks a rule made since it was written, kept as it is (saved back
    unchanged), with why. A field it does not know is still refused. *)
type stored_profile = Valid of Profile.t | Invalid of { raw : J.t; name : string; why : string }

type contents = {
  server_id : string option;  (** absent from a registry older than it *)
  principals : Principal.t list;
  tokens : token list;
  passwords : (Handle.t * string) list;  (** argon2id PHC strings *)
  projects : project list;
  profiles : stored_profile list;
}

val to_json : server_id:string -> contents -> J.t

(** Raises [J.Error] (what and where) on anything the format does not
    allow. *)
val of_json : J.t -> contents

(** A stored profile from its JSON (the API's PUT checks with the same
    rule). *)
val stored_profile : J.t -> stored_profile

val profile_to_json : Profile.t -> J.t
