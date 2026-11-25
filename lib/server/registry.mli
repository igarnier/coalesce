(** [registry.json] (SPEC §9.3): principals, API tokens (hashed), password
    hashes (argon2id, §1.2), projects and their members, agent profiles.
    Small and rarely written: always rewritten whole.

    Read freely; changed only through the functions below, each of which
    saves the registry in its data directory before it returns. *)

open Coalesce_core
open Coalesce_api
open V1

(** Its records, as [registry.json] holds them: the file's format is
    {!Registry_file}'s. *)
type token = Registry_file.token = {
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

type project = Registry_file.project = { id : string; name : string; branch : string; members : Role.t Handle.Map.t }

(** A stored profile (csdm1w1t): one that passes the check, or one that
    breaks a rule made since it was written, kept as it is (saved back
    unchanged), with why: listed, never handed to a host. *)
type stored_profile = Registry_file.stored_profile =
  | Valid of Profile.t
  | Invalid of { raw : Coalesce_api.J.t; name : string; why : string }

type t = private {
  dd : Datadir.t;  (** where it is saved (not in the file) *)
  mutable server_id : string;
      (** this server's identity (bcne8w4x): random, made with the registry,
          or when an older one is first loaded; what its agent hosts label
          their sandboxes with. A copy of the data directory has the same. *)
  mutable principals : Principal.t Handle.Map.t;
  mutable tokens : token list;
  mutable passwords : string Handle.Map.t;  (** argon2id PHC strings (Password) *)
  mutable projects : project list;
  mutable profiles : stored_profile list;  (** agent profiles (§9.2), by name *)
}

(** For [admin init] only: an empty registry of that data directory, not
    saved yet (the first change saves it). *)
val empty : Datadir.t -> t

(** Give the server a new identity, saved (a copy of a data directory, so
    that its agent hosts do not take the original's sandboxes for theirs). *)
val new_identity : t -> unit

(** [None] when the data directory has no registry yet. Fails on one that
    does not parse. *)
val load : Datadir.t -> t option

(** {1 Changes, each saved} *)

val set_password : t -> Handle.t -> string -> unit

(** Create a token for [principal]; returns it and its secret, which is not
    stored (only its hash). *)
val new_token :
  t ->
  principal:Handle.t ->
  issued_by:Handle.t ->
  name:string ->
  now:Timestamp.t ->
  ?expires_at:Timestamp.t ->
  ?projects:string list ->
  ?role_cap:Role.t ->
  unit ->
  token * string

(** Revoke [principal]'s token [id]: whether there was one. *)
val remove_token : t -> principal:Handle.t -> id:string -> bool

(** {1 Reads} *)

(** The enabled principal whose unexpired token this secret is. *)
val authenticate : t -> now:Timestamp.t -> string -> (Principal.t * token) option

val token_info : token -> Token_info.t
val find_project : t -> string -> project option

(** The caller's role in a project. Server admins are admins everywhere. *)
val role : t -> Principal.t -> project -> Role.t option

(** Members (role at least [Member], not disabled) may own and watch tasks,
    and review (§1.3). *)
val is_member : t -> project -> Handle.t -> bool

(** Whether [k] may take [leaving]'s open tasks in the project, when it
    leaves or becomes a viewer: V1.Member.may_take_tasks, over [k]'s role
    and whether it is disabled. The rule the web's offer reads. *)
val may_take_tasks : t -> project -> leaving:Handle.t -> Handle.t -> bool

(** {1 Who answers (SPEC §5.1)} *)

(** An agent's sponsor, if it is an agent and has one. *)
val sponsor : t -> Handle.t -> Handle.t option

(** Whether [h] may answer a question in project [pid]: a member or admin
    there (server admins included), enabled. *)
val can_answer : t -> string -> Handle.t -> bool

(** Whom an agent's questions go to by default in project [pid]: its
    sponsor while the sponsor can answer there, otherwise the project's
    admins who can. *)
val answerers : t -> string -> Handle.t -> Handle.Set.t

(** What a project's store knows of principals, from the registry now. *)
val store_principals : t -> string -> Coalesce_store.Store.principals

(** {1 Integrity (SPEC §1.3, §9.2)}

    What keeps the registry consistent, whoever asks (who may ask is the
    API's business). Each operation checks, then changes and saves; or
    changes nothing and says why. *)

type error =
  | Principal_exists
  | No_such_principal
  | Profile_for_non_agent  (** only agents have a profile *)
  | No_such_profile of string  (** a principal names a profile that does not exist *)
  | Profile_not_found  (** the profile to remove does not exist *)
  | Profile_in_use of Handle.t list
  | Github_taken of { login : string; by : Handle.t }  (** one principal per login, whatever its case *)
  | Last_admin  (** a project keeps an enabled admin *)
  | Project_exists of string
  | No_sponsor  (** an agent without one *)
  | Sponsor_for_non_agent  (** only agents have a sponsor *)
  | Sponsor_unknown of Handle.t
  | Sponsor_not_human of Handle.t
  | Sponsor_disabled of Handle.t

(** Whether [p] keeps an enabled admin other than [h]. *)
val keeps_an_admin : t -> project -> Handle.t -> bool

(** A new principal: an agent's sponsor (one, existing, human, enabled),
    its profile (an agent's, existing), its handle not taken. *)
val add_principal : t -> Principal.t -> (unit, error) result

(** A principal changed: what changes is checked (an agent's sponsor,
    when its kind or sponsor changes; its GitHub login one principal's;
    its profile an agent's and existing). *)
val update_principal : t -> Principal.t -> (unit, error) result

(** A profile removed: it exists and no principal uses it. *)
val delete_profile : t -> string -> (unit, error) result

(** A new project: its id not taken. *)
val create_project : t -> project -> (unit, error) result

(** [h]'s role in [p] set ([Some]) or removed ([None]), checked now (the
    principal exists, to set a role; the project keeps an admin), done by the function
    returned: what must happen in between (it leaving the project's
    tasks) happens only once the change is known to be accepted. *)
val member_change : t -> project -> Handle.t -> Role.t option -> (unit -> unit, error) result

(** [h] disabled: the one change that must succeed whatever else is true
    (it is also what is done about a leaked token). *)
val disable : t -> Handle.t -> (unit, error) result

(** The stored profile of that name. *)
val find_profile : t -> string -> stored_profile option

(** Every stored profile, for a listing: invalid ones with why. *)
val profile_entries : t -> Profile.entry list

(** A profile created or replaced whole (checked: a [Profile.t]):
    whether it existed. *)
val put_profile : t -> Profile.t -> (bool, error) result

(** The enabled agents [h] sponsors: those left without an enabled sponsor
    when [h] is disabled. *)
val unsponsored : t -> Handle.t -> Handle.t list
