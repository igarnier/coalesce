(* A project in API v1 (SPEC §9.2): its information and settings, its
   members; its tasks and log are Tasks_api's, dispatched from here. *)

open Coalesce_core
open Coalesce_format
open Coalesce_store
open Coalesce_api
open V1
open Api_http
open Server_state
open Auth
open Membership

let max_warnings = 50

let project_info ?(warnings = false) t (p : Registry.project) role store : Project_info.t =
  let snap = Store.snapshot store in
  (* W1–W3 (84jyqfmf §3.2), only when asked ([?warnings=true]: a pass over
     every task); W3 against membership as the operations see it (a role
     of member or more, not disabled). At most [max_warnings], then a
     count. *)
  let warnings =
    if not warnings then []
    else
      let all =
        Validate.warnings
          ~known_principal:(fun h -> Handle.Map.mem h t.registry.principals)
          ~is_member:(Registry.is_member t.registry p)
          snap.state
      in
      let n = List.length all in
      List.map (Format.asprintf "%a" Validate.pp_warning) (List.filteri (fun i _ -> i < max_warnings) all)
      @ if n > max_warnings then [ Printf.sprintf "and %d more" (n - max_warnings) ] else []
  in
  {
    id = p.id;
    name = p.name;
    role;
    revision = Some (snap.commit :> string);
    problems = Store.problems snap;
    warnings;
    repository =
      Option.map
        (fun (r : Project_file.repository) ->
          { Project_info.kind = (match r.kind with `Git -> "git"); url = r.url; branch = r.branch })
        snap.project.repository;
    reviewers = snap.project.reviewers;
    max_artifacts = Project_file.max_artifacts snap.project;
  }

let handle t (req : request) caller pid rest =
  match Tasks_api.split_log_route rest with
  | Some (prefix, tail) -> Tasks_api.handle_log t req caller pid prefix tail
  | None ->
  let read () = project_for t caller pid ~required:Role.Viewer in
  match (req.meth, rest) with
  | `GET, [] ->
      let p, role, store = read () in
      json (Project_info.to_json (project_info ~warnings:(query req "warnings" = Some "true") t p role store))
  | `PATCH, [] -> (
      (* The project's settings (§7, coalesce.toml): for now its repository;
         null removes it. *)
      let p, role, store = project_for t caller pid ~required:Role.Admin in
      let fields = match body_json req with `Assoc l -> l | _ -> fail (Api_error.bad_request "a JSON object is expected") in
      (* Reviewers: principals who may work on the project (members or
         admins), asked to review every pull request. *)
      let reviewers =
        match List.assoc_opt "reviewers" fields with
        | None -> None
        | Some (`List l) ->
            Some
              (List.map
                 (fun j ->
                   match j with
                   | `String s -> (
                       match Handle.of_string s with
                       | Error e -> fail (Api_error.bad_request ~field:"reviewers" e)
                       | Ok h -> (
                           match Handle.Map.find_opt h t.registry.principals with
                           | None -> fail (Api_error.bad_request ~field:"reviewers" ("no such principal " ^ s))
                           | Some _ when Registry.is_member t.registry p h -> h
                           | Some _ -> fail (Api_error.bad_request ~field:"reviewers" (s ^ " is not a member of the project"))))
                   | _ -> fail (Api_error.bad_request ~field:"reviewers" "handles expected"))
                 l)
        | Some _ -> fail (Api_error.bad_request ~field:"reviewers" "a list of handles")
      in
      let repository =
        match `Assoc fields with
        | `Assoc l -> (
            match List.assoc_opt "repository" l with
            | None -> `Keep
            | Some `Null -> `Remove
            | Some j -> (
                match J.decode Project_info.repository_of_json (Yojson.Safe.to_string j) with
                | Ok r -> `Set r
                | Error e -> fail (Api_error.bad_request ~field:"repository" e)))
        | _ -> fail (Api_error.bad_request "a JSON object is expected")
      in
      (* The artifact limit (ydc9why4): here only, never by a push. *)
      let max_artifacts =
        match List.assoc_opt "max_artifacts" fields with
        | None -> None
        | Some (`Int n) -> (
            match Project_file.check_max_artifacts n with
            | Ok n -> Some n
            | Error e -> fail (Api_error.bad_request ~field:"max_artifacts" e))
        | Some _ -> fail (Api_error.bad_request ~field:"max_artifacts" "an integer")
      in
      let edit (pf : Project_file.t) =
        let pf = match reviewers with Some reviewers -> { pf with reviewers } | None -> pf in
        let pf = match max_artifacts with Some n -> { pf with max_artifacts = Some n } | None -> pf in
        match repository with
        | `Keep -> Ok pf
        | `Remove -> Ok { pf with repository = None }
        | `Set (r : Project_info.repository) -> (
            if r.kind <> "git" then Error "repository.kind: only \"git\" is supported"
            else
              match Project_file.check_repository { kind = `Git; url = r.url; branch = r.branch } with
              | Ok repo -> Ok { pf with repository = Some repo }
              | Error e -> Error e)
      in
      match Store.set_project store ~actor:(Caller.handle caller) edit with
      | Error e -> error_response (store_error e)
      | Ok (pending, own) ->
          Publish.process t p (pending @ Option.to_list own);
          json (Project_info.to_json (project_info t p role store)))
  | `GET, [ "members" ] ->
      let p, _, _ = read () in
      json (J.list (fun (handle, role) -> Member.to_json { handle; role }) (Handle.Map.bindings p.members))
  | `PUT, [ "members"; h ] ->
      let p, _, store = project_for t caller pid ~required:Role.Admin in
      let h = parse_handle h in
      if not (Handle.Map.mem h t.registry.principals) then fail (registry_error No_such_principal);
      let role, reassign_to =
        decode_body req (fun j -> (J.req "role" Role.of_json j, J.opt_field "reassign_to" J.get_handle j))
      in
      let previous = Handle.Map.find_opt h p.members in
      let commit = or_fail (Registry.member_change t.registry p h (Some role)) in
      (* Made a viewer: it may no longer work on the project. *)
      if role = Role.Viewer && (previous = Some Role.Member || previous = Some Role.Admin) then
        leaving t caller p store ?reassign_to h;
      commit ();
      json (Member.to_json { handle = h; role })
  | `DELETE, [ "members"; h ] ->
      let p, _, store = project_for t caller pid ~required:Role.Admin in
      let h = parse_handle h in
      let commit = or_fail (Registry.member_change t.registry p h None) in
      let reassign_to = Option.map parse_handle (query req "reassign_to") in
      if Handle.Map.mem h p.members then leaving t caller p store ?reassign_to h;
      commit ();
      ok_empty ()
  | _, "tasks" :: _ -> Tasks_api.handle t req caller pid rest
  (* C1's wipe of every task's typed value (80f2dfbq, 7b1b). *)
  | _, "hosted" :: _ -> Tasks_api.handle t req caller pid rest
  | _ -> error_response (Api_error.not_found "no such endpoint")


let project_entry t caller (p : Registry.project) =
  match Caller.role_in caller t.registry p with
  | Some role -> Some (J.obj J.[ "id" @: string p.id; "name" @: string p.name; "role" @: Role.to_json role ])
  | None -> None

(* The projects: those the caller is in (GET), a new one (POST, server
   admins: its store made, the caller its admin). *)
let handle_collection t (req : request) (caller : Caller.t) =
  match (req.meth, [ "projects" ]) with
  | `GET, [ "projects" ] -> json (`List (List.filter_map (project_entry t caller) t.registry.projects))
  | `POST, [ "projects" ] ->
      require_server_admin caller;
      let pid, pname = decode_body req (fun j -> (J.req "id" J.get_string j, J.req "name" J.get_string j)) in
      if not (Project_file.valid_id pid) then
        fail (Api_error.bad_request ~field:"id" ("invalid project id " ^ pid));
      (* Checked before anything is made on disk; and again as it is added. *)
      if Registry.find_project t.registry pid <> None then fail (registry_error (Project_exists pid));
      let project =
        { Registry.id = pid; name = pname; branch = "coalesce"; members = Handle.Map.singleton (Caller.handle caller) Role.Admin }
      in
      Datadir.mkdir_p (Datadir.project_dir t.dd pid);
      let store =
        t.init_store ~principals:(Registry.store_principals t.registry pid) ~git_dir:(Datadir.store_dir t.dd pid)
          { Project_file.id = pid; name = pname; repository = None; reviewers = []; max_artifacts = None } ~actor:(Caller.handle caller)
      in
      Stores.add t.stores pid store;
      or_fail (Registry.create_project t.registry project);
      Datadir.atomic_write (Datadir.cursor_file t.dd pid) (((Store.snapshot store).commit :> string) ^ "\n");
      json ~status:201 (J.obj J.[ "id" @: string pid; "name" @: string pname; "role" @: Role.to_json Role.Admin ])
  | _ -> error_response (Api_error.not_found "no such endpoint")
