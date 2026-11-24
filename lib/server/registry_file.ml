(* registry.json's own format (p1b90ps1). See registry_file.mli. *)

open Coalesce_core
open Coalesce_api
open V1

type token = {
  id : string;
  principal : Handle.t;
  hash : string;
  name : string;
  created_at : Timestamp.t;
  expires_at : Timestamp.t option;
  issued_by : Handle.t option;
  projects : string list option;
  role_cap : Role.t option;
}

type project = { id : string; name : string; branch : string; members : Role.t Handle.Map.t }
type stored_profile = Valid of Profile.t | Invalid of { raw : J.t; name : string; why : string }

type contents = {
  server_id : string option;
  principals : Principal.t list;
  tokens : token list;
  passwords : (Handle.t * string) list;
  projects : project list;
  profiles : stored_profile list;
}

(* ---------- Strict reading ---------- *)

(* Only these fields. *)
let only what allowed j =
  List.iter (fun (k, _) -> if not (List.mem k allowed) then J.fail "%s: unknown field %S" what k) (J.assoc what j)

(* A field, if present; present, it must decode (null is not absent). *)
let present k f j =
  match List.assoc_opt k (J.assoc k j) with
  | None -> None
  | Some `Null -> J.fail "%s: null" k
  | Some v -> Some (J.in_field k f v)

let required k f j = match present k f j with Some v -> v | None -> J.fail "missing field %S" k
let or_default k f d j = Option.value (present k f j) ~default:d

(* ---------- Principals ---------- *)

let kind_to_string = Principal.kind_to_string

let principal_to_json (p : Principal.t) =
  J.obj
    J.
      [
        "handle" @: handle p.handle;
        "kind" @: string (kind_to_string p.kind);
        "display_name" @: string p.display_name;
        opt "sponsor" handle p.sponsor;
        "disabled" @: bool p.disabled;
        "server_admin" @: bool p.server_admin;
        opt "profile" string p.profile;
        opt "github" string p.github;
      ]

let principal_of_json j : Principal.t =
  only "principal" [ "handle"; "kind"; "display_name"; "sponsor"; "disabled"; "server_admin"; "profile"; "github" ] j;
  {
    handle = required "handle" J.get_handle j;
    kind = required "kind" (fun v -> J.of_result (Principal.kind_of_string (J.get_string v))) j;
    display_name = or_default "display_name" J.get_string "" j;
    sponsor = present "sponsor" J.get_handle j;
    disabled = required "disabled" J.get_bool j;
    server_admin = required "server_admin" J.get_bool j;
    profile = present "profile" J.get_string j;
    github = present "github" J.get_string j;
  }

(* ---------- Tokens ---------- *)

let token_to_json (t : token) =
  J.obj
    J.
      [
        "id" @: string t.id;
        "principal" @: handle t.principal;
        "hash" @: string t.hash;
        "name" @: string t.name;
        "created_at" @: timestamp t.created_at;
        opt "expires_at" timestamp t.expires_at;
        opt "issued_by" handle t.issued_by;
        opt "projects" (list string) t.projects;
        opt "role_cap" Role.to_json t.role_cap;
      ]

let token_of_json j : token =
  only "token" [ "id"; "principal"; "hash"; "name"; "created_at"; "expires_at"; "issued_by"; "projects"; "role_cap" ] j;
  {
    id = required "id" J.get_string j;
    principal = required "principal" J.get_handle j;
    hash = required "hash" J.get_string j;
    name = or_default "name" J.get_string "" j;
    created_at = required "created_at" J.get_timestamp j;
    expires_at = present "expires_at" J.get_timestamp j;
    issued_by = present "issued_by" J.get_handle j;
    (* A restriction that does not decode is an error, never none. *)
    projects = present "projects" (J.get_list J.get_string) j;
    role_cap = present "role_cap" Role.of_json j;
  }

(* ---------- Projects ---------- *)

let member_to_json (h, role) = J.obj J.[ "handle" @: handle h; "role" @: Role.to_json role ]

let member_of_json j =
  only "member" [ "handle"; "role" ] j;
  (required "handle" J.get_handle j, required "role" Role.of_json j)

let project_to_json (p : project) =
  J.obj
    J.
      [
        "id" @: string p.id;
        "name" @: string p.name;
        "branch" @: string p.branch;
        "members" @: list member_to_json (Handle.Map.bindings p.members);
      ]

let project_of_json j : project =
  only "project" [ "id"; "name"; "branch"; "members" ] j;
  {
    id = required "id" J.get_string j;
    name = required "name" J.get_string j;
    branch = or_default "branch" J.get_string "coalesce" j;
    members =
      or_default "members" (J.get_list member_of_json) [] j
      |> List.fold_left (fun m (h, r) -> Handle.Map.add h r m) Handle.Map.empty;
  }

(* ---------- Profiles ---------- *)

let profile_to_json (p : Profile.t) =
  J.obj
    J.
      [
        "name" @: string p.name;
        "runtime" @: string (Profile.runtime_to_string p.runtime);
        "agent" @: string p.agent;
        opt "image" string p.image;
        opt "command" string p.command;
        "permissions" @: string (Profile.policy_to_string p.permissions);
        "egress_allow" @: list string p.egress_allow;
        "open_egress" @: bool p.open_egress;
        opt "model" string p.model;
      ]

(* Its fields read strictly; then the profile's check (Profile.make): one
   that fails it is kept as it is, with why. *)
let stored_profile j =
  only "profile" [ "name"; "runtime"; "agent"; "image"; "command"; "permissions"; "egress_allow"; "open_egress"; "model" ] j;
  let name = required "name" J.get_string j in
  let checked =
    let ( let* ) = Result.bind in
    let* runtime = Profile.runtime_of_string (or_default "runtime" J.get_string "sandbox" j) in
    let* permissions = Profile.policy_of_string (or_default "permissions" J.get_string "auto" j) in
    Profile.make ~name ~runtime ~agent:(or_default "agent" J.get_string "claude" j) ?image:(present "image" J.get_string j)
      ?command:(present "command" J.get_string j) ~permissions
      ~egress_allow:(or_default "egress_allow" (J.get_list J.get_string) [] j)
      ~open_egress:(or_default "open_egress" J.get_bool false j)
      ?model:(present "model" J.get_string j) ()
  in
  match checked with Ok p -> Valid p | Error why -> Invalid { raw = j; name; why }

let stored_to_json = function Valid p -> profile_to_json p | Invalid { raw; _ } -> raw

(* ---------- The file ---------- *)

let to_json ~server_id c =
  J.obj
    J.
      [
        "version" @: int 1;
        "server_id" @: string server_id;
        "principals" @: list principal_to_json c.principals;
        "tokens" @: list token_to_json c.tokens;
        "passwords" @: `Assoc (List.map (fun (h, p) -> (Handle.to_string h, string p)) c.passwords);
        "projects" @: list project_to_json c.projects;
        "profiles" @: list stored_to_json c.profiles;
      ]

let of_json j =
  only "registry" [ "version"; "server_id"; "principals"; "tokens"; "passwords"; "projects"; "profiles" ] j;
  (match required "version" J.get_int j with
  | 1 -> ()
  | v -> J.fail "version %d: this server reads version 1 (a newer server's registry?)" v);
  {
    server_id = present "server_id" J.get_string j;
    principals = or_default "principals" (J.get_list principal_of_json) [] j;
    tokens = or_default "tokens" (J.get_list token_of_json) [] j;
    passwords =
      List.map
        (fun (k, v) -> (J.of_result (Handle.of_string k), J.in_field k J.get_string v))
        (or_default "passwords" (J.assoc "passwords") [] j);
    projects = or_default "projects" (J.get_list project_of_json) [] j;
    profiles = or_default "profiles" (J.get_list stored_profile) [] j;
  }
