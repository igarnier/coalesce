(* registry.json (SPEC §9.3): principals, API tokens (hashed), password
   hashes (argon2id, §1.2), projects and their members. Small and rarely written: always rewritten whole. *)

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

type project = {
  id : string;
  name : string;
  branch : string;
  members : Role.t Handle.Map.t;
}

(* A stored profile (csdm1w1t): one that passes the check, or one that
   breaks a rule made since it was written, kept as it is, with why. *)
type stored_profile = Valid of Profile.t | Invalid of { raw : J.t; name : string; why : string }

type t = {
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

let new_server_id () = Datadir.random_id 16

let empty dd =
  { dd; server_id = new_server_id (); principals = Handle.Map.empty; tokens = []; passwords = Handle.Map.empty; projects = []; profiles = [] }

(* ---------- JSON ---------- *)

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
  {
    id = J.req "id" J.get_string j;
    principal = J.req "principal" J.get_handle j;
    hash = J.req "hash" J.get_string j;
    name = J.default "name" J.get_string "" j;
    created_at = J.req "created_at" J.get_timestamp j;
    expires_at = J.opt_field "expires_at" J.get_timestamp j;
    issued_by = J.opt_field "issued_by" J.get_handle j;
    projects = J.opt_field "projects" (J.get_list J.get_string) j;
    role_cap = J.opt_field "role_cap" Role.of_json j;
  }

let project_to_json (p : project) =
  J.obj
    J.
      [
        "id" @: string p.id;
        "name" @: string p.name;
        "branch" @: string p.branch;
        "members"
        @: list
             (fun (handle, role) -> Member.to_json { handle; role })
             (Handle.Map.bindings p.members);
      ]

let project_of_json j : project =
  {
    id = J.req "id" J.get_string j;
    name = J.req "name" J.get_string j;
    branch = J.default "branch" J.get_string "coalesce" j;
    members =
      J.list_field "members" Member.of_json j
      |> List.fold_left (fun m (x : Member.t) -> Handle.Map.add x.handle x.role m) Handle.Map.empty;
  }

let profile_name = function Valid (p : Profile.t) -> p.name | Invalid { name; _ } -> name

(* A stored profile as read: checked (Profile.of_json, through make), or
   kept as it is with why, when it breaks a rule made since (csdm1w1t). *)
let stored_of_json j =
  match J.decode_json Profile.of_json j with
  | Ok p -> Valid p
  | Error why -> Invalid { raw = j; name = J.default "name" J.get_string "" j; why }

let stored_to_json = function Valid p -> Profile.to_json p | Invalid { raw; _ } -> raw

let to_json (r : t) =
  J.obj
    J.
      [
        "version" @: int 1;
        "server_id" @: string r.server_id;
        "principals" @: list Principal.to_json (List.map snd (Handle.Map.bindings r.principals));
        "tokens" @: list token_to_json r.tokens;
        "passwords"
        @: `Assoc (List.map (fun (h, p) -> (Handle.to_string h, string p)) (Handle.Map.bindings r.passwords));
        "projects" @: list project_to_json r.projects;
        "profiles" @: list stored_to_json r.profiles;
      ]

let of_json dd j =
  {
    dd;
    server_id = (match J.opt_field "server_id" J.get_string j with Some id -> id | None -> new_server_id ());
    principals =
      J.list_field "principals" Principal.of_json j
      |> List.fold_left (fun m (p : Principal.t) -> Handle.Map.add p.handle p m) Handle.Map.empty;
    tokens = J.list_field "tokens" token_of_json j;
    passwords =
      (match J.member "passwords" j with
      | None -> []
      | Some v -> J.assoc "passwords" v)
      |> List.fold_left
           (fun m (k, v) -> Handle.Map.add (J.of_result (Handle.of_string k)) (J.in_field k J.get_string v) m)
           Handle.Map.empty;
    projects = J.list_field "projects" project_of_json j;
    profiles = J.list_field "profiles" stored_of_json j;
  }

let load dd =
  match Datadir.read_file (Datadir.registry_file dd) with
  | None -> None
  | Some s -> (
      match J.decode (of_json dd) s with
      | Ok r ->
          (* An older registry had none: made now, and kept. *)
          if J.decode (fun j -> J.opt_field "server_id" J.get_string j) s = Ok None then
            Datadir.atomic_write (Datadir.registry_file dd) (J.to_pretty_string (to_json r) ^ "\n");
          Some r
      | Error e -> failwith (Printf.sprintf "%s: %s" (Datadir.registry_file dd) e))

let save r = Datadir.atomic_write (Datadir.registry_file r.dd) (J.to_pretty_string (to_json r) ^ "\n")

(* ---------- Changes: each one saved ---------- *)

let set_principal r (p : Principal.t) =
  r.principals <- Handle.Map.add p.handle p r.principals;
  save r

let set_password r h encoded =
  r.passwords <- Handle.Map.add h encoded r.passwords;
  save r

let set_profile r (x : Profile.t) =
  r.profiles <-
    (if List.exists (fun y -> profile_name y = x.name) r.profiles then
       List.map (fun y -> if profile_name y = x.name then Valid x else y) r.profiles
     else r.profiles @ [ Valid x ]);
  save r

let remove_profile r name =
  r.profiles <- List.filter (fun y -> profile_name y <> name) r.profiles;
  save r

let find_profile r name = List.find_opt (fun y -> profile_name y = name) r.profiles

let profile_entries r =
  List.map
    (function
      | Valid p -> { Profile.entry_name = p.name; profile = Ok p }
      | Invalid { name; why; _ } -> { Profile.entry_name = name; profile = Error why })
    r.profiles

(* ---------- Tokens ---------- *)

let hash_token token = Digest.BLAKE256.to_hex (Digest.BLAKE256.string token)

(** Create a token for [principal]; returns the token info and the secret,
    which is not stored. *)
let new_token r ~principal ~issued_by ~name ~now ?expires_at ?projects ?role_cap () =
  let secret = "coa_" ^ Datadir.hex (Datadir.random_bytes 32) in
  let t : token =
    {
      id = Datadir.random_id 8;
      principal;
      hash = hash_token secret;
      name;
      created_at = now;
      expires_at;
      issued_by = Some issued_by;
      projects;
      role_cap;
    }
  in
  r.tokens <- r.tokens @ [ t ];
  save r;
  (t, secret)

(** Revoke [principal]'s token [id]: whether there was one. *)
let remove_token r ~principal ~id =
  let before = List.length r.tokens in
  r.tokens <- List.filter (fun (tok : token) -> not (tok.id = id && Handle.equal tok.principal principal)) r.tokens;
  let removed = List.length r.tokens < before in
  if removed then save r;
  removed

let authenticate r ~now secret =
  let h = hash_token secret in
  match List.find_opt (fun t -> String.equal t.hash h) r.tokens with
  | None -> None
  | Some t -> (
      match t.expires_at with
      | Some e when Timestamp.compare e now <= 0 -> None
      | _ -> (
          match Handle.Map.find_opt t.principal r.principals with
          | Some p when not p.disabled -> Some (p, t)
          | _ -> None))

let token_info (t : token) =
  {
    Token_info.id = t.id;
    name = t.name;
    created_at = t.created_at;
    expires_at = t.expires_at;
    issued_by = t.issued_by;
    projects = t.projects;
    role_cap = t.role_cap;
  }

(* ---------- Projects ---------- *)

let find_project r id = List.find_opt (fun (p : project) -> p.id = id) r.projects

let update_project r (p : project) =
  r.projects <- List.map (fun (q : project) -> if q.id = p.id then p else q) r.projects;
  save r

let add_project r (p : project) =
  r.projects <- r.projects @ [ p ];
  save r

(** The caller's role in a project. Server admins are admins everywhere. *)
let role _r (principal : Principal.t) (p : project) =
  if principal.server_admin then Some Role.Admin else Handle.Map.find_opt principal.handle p.members

(** Members (role at least [Member]) may own and watch tasks (§1.3). *)
let is_member r (p : project) h =
  match Handle.Map.find_opt h r.principals with
  | Some { disabled = false; _ } -> (
      match Handle.Map.find_opt h p.members with
      | Some role -> Role.at_least role ~required:Role.Member
      | None -> false)
  | _ -> false

let find_principal r h = Handle.Map.find_opt h r.principals

let sponsor r h =
  match Handle.Map.find_opt h r.principals with
  | Some { V1.Principal.kind = Agent; sponsor; _ } -> sponsor
  | _ -> None

(* Who may answer a question in project [pid]: a principal whose role
   there is member or admin (§1.3), as the registry says now; not a
   viewer, a disabled principal, or a handle that is nobody. *)
let can_answer r pid h =
  match List.find_opt (fun (p : project) -> p.id = pid) r.projects with
  | Some p -> (
      (* Server admins too: they act as admins of every project. *)
      match Handle.Map.find_opt h r.principals with
      | Some ({ disabled = false; _ } as principal) -> (
          match role r principal p with
          | Some role -> V1.Role.at_least role ~required:V1.Role.Member
          | None -> false)
      | _ -> false)
  | None -> false

(* Whom an agent's questions go to by default in project [pid] (SPEC
   §5.1): its sponsor, while the sponsor can answer there; otherwise the
   project's admins. *)
let answerers r pid h =
  match sponsor r h with
  | None -> Handle.Set.empty
  | Some s when can_answer r pid s -> Handle.Set.singleton s
  | Some _ -> (
      match List.find_opt (fun (p : project) -> p.id = pid) r.projects with
      | None -> Handle.Set.empty
      | Some p ->
          Handle.Map.fold
            (fun x role acc -> if role = V1.Role.Admin && can_answer r pid x then Handle.Set.add x acc else acc)
            p.members Handle.Set.empty)

let store_principals r pid =
  { Coalesce_store.Store.sponsor = sponsor r; answerers = answerers r pid; can_answer = can_answer r pid }

(* ---------- Integrity (SPEC §1.3, §9.2) ---------- *)

(* What keeps the registry consistent, whoever asks: who may ask is the
   API's business. Each operation checks, then changes and saves; or
   changes nothing. *)

type error =
  | Principal_exists
  | No_such_principal
  | Profile_for_non_agent
  | No_such_profile of string
  | Profile_not_found
  | Profile_in_use of Handle.t list
  | Github_taken of { login : string; by : Handle.t }
  | Last_admin
  | Project_exists of string
  | No_sponsor
  | Sponsor_for_non_agent
  | Sponsor_unknown of Handle.t
  | Sponsor_not_human of Handle.t
  | Sponsor_disabled of Handle.t

let keeps_an_admin r (p : project) h =
  Handle.Map.exists
    (fun x role ->
      (not (Handle.equal x h))
      && role = Role.Admin
      && match Handle.Map.find_opt x r.principals with Some pr -> not pr.Principal.disabled | None -> false)
    p.members

let ( let* ) = Result.bind
let check b e = if b then Ok () else Error e

let check_profile r (p : Principal.t) =
  match p.profile with
  | Some _ when p.kind <> Agent -> Error Profile_for_non_agent
  | Some name when not (List.exists (fun y -> profile_name y = name) r.profiles) -> Error (No_such_profile name)
  | _ -> Ok ()

(* One principal per GitHub login (reviews map back to it), whatever its
   case. *)
let check_github r (p : Principal.t) =
  match p.github with
  | None -> Ok ()
  | Some s -> (
      let lower = String.lowercase_ascii s in
      match
        Handle.Map.fold
          (fun _ (o : Principal.t) acc ->
            match o.github with
            | Some g when String.lowercase_ascii g = lower && not (Handle.equal o.handle p.handle) -> Some o.handle
            | _ -> acc)
          r.principals None
      with
      | Some by -> Error (Github_taken { login = s; by })
      | None -> Ok ())

(* An agent's sponsor (SPEC §1.3, "the human principal accountable for
   the agent"): one, existing, human, enabled. Checked when an agent is
   created and when its kind or sponsor changes; what is there already
   stays acceptable (a sponsor disabled later, say). Kind cannot change
   through the API today: if it ever can, this applies there too, and to
   a sponsor whose kind changes. *)
let check_sponsor r (p : Principal.t) =
  match (p.kind, p.sponsor) with
  | Agent, None -> Error No_sponsor
  | Agent, Some s -> (
      match Handle.Map.find_opt s r.principals with
      | None -> Error (Sponsor_unknown s)
      | Some sp when sp.kind <> Human -> Error (Sponsor_not_human s)
      | Some sp when sp.disabled -> Error (Sponsor_disabled s)
      | Some _ -> Ok ())
  (* Agents only (SPEC §1.1). *)
  | Human, Some _ -> Error Sponsor_for_non_agent
  | Human, None -> Ok ()

let add_principal r (p : Principal.t) =
  let* () = check_profile r p in
  let* () = check (not (Handle.Map.mem p.handle r.principals)) Principal_exists in
  let* () = check_sponsor r p in
  set_principal r p;
  Ok ()

let update_principal r (p : Principal.t) =
  match Handle.Map.find_opt p.handle r.principals with
  | None -> Error No_such_principal
  | Some old ->
      (* Only what changes is checked: what is there stays acceptable. *)
      let* () = if p.kind <> old.kind || p.sponsor <> old.sponsor then check_sponsor r p else Ok () in
      let* () = if p.github <> old.github then check_github r p else Ok () in
      let* () = if p.profile <> old.profile then check_profile r p else Ok () in
      set_principal r p;
      Ok ()

let delete_profile r name =
  if not (List.exists (fun y -> profile_name y = name) r.profiles) then Error Profile_not_found
  else
    let users = Handle.Map.fold (fun h (p : Principal.t) acc -> if p.profile = Some name then h :: acc else acc) r.principals [] in
    if users <> [] then Error (Profile_in_use (List.rev users))
    else (
      remove_profile r name;
      Ok ())

let create_project r (p : project) =
  if find_project r p.id <> None then Error (Project_exists p.id)
  else (
    add_project r p;
    Ok ())

let member_change r (p : project) h role =
  (* Setting a role needs a principal; removing one that is not there is
     no error. *)
  let* () = check (role = None || Handle.Map.mem h r.principals) No_such_principal in
  let previous = Handle.Map.find_opt h p.members in
  let* () = check (not (previous = Some Role.Admin && role <> Some Role.Admin && not (keeps_an_admin r p h))) Last_admin in
  Ok
    (fun () ->
      (* The project as it is then (what came between may have changed
         it). *)
      let p = Option.value (find_project r p.id) ~default:p in
      update_project r
        { p with members = (match role with Some role -> Handle.Map.add h role p.members | None -> Handle.Map.remove h p.members) })

(* Disabling (SPEC §1.3): the one change that must succeed whatever else
   is true (it is also what is done about a leaked token). *)
let disable r h =
  match Handle.Map.find_opt h r.principals with
  | None -> Error No_such_principal
  | Some p ->
      set_principal r { p with disabled = true };
      Ok ()

(* A profile created or replaced whole: checked already (a Profile.t is
   made only by Profile.make). Whether it existed. *)
let put_profile r (x : Profile.t) =
  let existed = List.exists (fun y -> profile_name y = x.name) r.profiles in
  set_profile r x;
  Ok existed

let unsponsored r h =
  Handle.Map.fold
    (fun _ (p : Principal.t) acc -> if p.kind = Agent && p.sponsor = Some h && not p.disabled then p.handle :: acc else acc)
    r.principals []
  |> List.rev

(* A new identity (a copy of a data directory must not pass for the
   original, bcne8w4x). *)
let new_identity r =
  r.server_id <- new_server_id ();
  save r
