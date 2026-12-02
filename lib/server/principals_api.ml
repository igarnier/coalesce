(* The principals in API v1 (SPEC §1.3, §9.2): listing and creating them,
   changing one (its profile, GitHub login, disabling), its API tokens and
   password, and agent hosts' leases on them. Who may ask is checked here;
   what keeps the registry consistent, in Registry. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1
open Api_http
open Server_state
open Auth
open Membership

let handle t (req : request) (caller : Caller.t) rest =
  match (req.meth, rest) with
  | (`POST | `DELETE), [ "principals"; h; "lease" ] -> (
      (* A principal's own lease: only it takes, renews or releases it. *)
      let h = parse_handle h in
      if not (Handle.equal h (Caller.handle caller)) then
        fail (Api_error.make 403 "forbidden" "only a principal itself holds its lease");
      let holder, ttl, host, force, offers, marks =
        decode_body req (fun j ->
            ( J.req "holder" J.get_string j,
              J.default "ttl" J.get_int 60 j,
              J.default "host" J.get_string "" j,
              J.default "force" J.get_bool false j,
              J.opt_field "offers" Offers.of_json j,
              J.default "marks" J.get_int 0 j ))
      in
      (* A host older than the marks: refused at its lease (and so at its
         next renewal, which it reads as its lease lost: it stops). *)
      if req.meth = `POST && marks < Coalesce_core.Hosted.min_host_marks then fail (Caller.host_too_old marks);
      (* Kept in memory and shown with presence (hyvyfy85). *)
      if String.length holder > 256 || String.length host > 256 then
        fail (Api_error.bad_request "holder and host: at most 256 bytes each");
      if req.meth = `DELETE then begin
        Lease.release t.leases h ~holder ~stamp:(Store.now ());
        ok_empty ()
      end
      else
        let ttl = float_of_int (min 300 (max 10 ttl)) in
        match Lease.take ~force ?offers t.leases h ~holder ~host ~ttl ~now:(Unix.gettimeofday ()) ~stamp:(Store.now ()) with
        | Ok _ -> json (J.obj J.[ "ttl" @: int (int_of_float ttl) ])
        | Error l ->
            error_response
              (conflict ~reason:"lease_held"
                 ~details:[ ("host", J.string l.host); ("since", J.timestamp l.since) ]
                 (Printf.sprintf "another agent host holds %s's lease: %s, since %s" (Handle.to_string h) l.host
                    (Timestamp.to_string l.since))))
  | `GET, [ "principals" ] ->
      json (J.list Principal.to_json (List.map snd (Handle.Map.bindings t.registry.principals)))
  | `POST, [ "principals" ] ->
      require_server_admin caller;
      let p =
        decode_body req (fun j ->
            {
              Principal.handle = J.req "handle" J.get_handle j;
              kind = J.req "kind" (fun v -> J.of_result (Principal.kind_of_string (J.get_string v))) j;
              display_name = J.default "display_name" J.get_string "" j;
              sponsor = J.opt_field "sponsor" J.get_handle j;
              disabled = false;
              server_admin = false;
              profile = J.opt_field "profile" J.get_string j;
              github = None;
            })
      in
      or_fail (Registry.add_principal t.registry p);
      json ~status:201 (Principal.to_json p)
  | `PATCH, [ "principals"; h ] -> (
      (* An agent's profile: server admins, or its sponsor choosing among
         the existing ones (§9.2, Profiles). Its GitHub login: also the
         principal itself. null removes either. *)
      let h = parse_handle h in
      match Handle.Map.find_opt h t.registry.principals with
      | None -> fail (Api_error.not_found "no such principal")
      | Some p ->
          let sponsor = match p.sponsor with Some s -> Handle.equal s (Caller.handle caller) | None -> false in
          let fields = match body_json req with `Assoc l -> l | _ -> fail (Api_error.bad_request "a JSON object is expected") in
          (* Disabling (SPEC §1.3): server admins; revoked at once, then
             it leaves each project it can, its open tasks to
             [reassign_to] where that one is a member (else kept); a
             project that fails is skipped; all of it reported. *)
          (* What disabling left, per project, for the caller to see (SPEC
             §1.3): tasks kept by the disabled principal, a project skipped
             (left for later), a project without an enabled admin. *)
          let report = ref [] in
          let unsponsored = ref [] in
          (match List.assoc_opt "disabled" fields with
          | None -> ()
          | Some (`Bool d) ->
              if not (Caller.server_admin caller) then fail (Api_error.forbidden "server admin, to disable or enable a principal");
              if d && not p.disabled then begin
                if Handle.equal p.handle (Caller.handle caller) then fail (Api_error.bad_request ~field:"disabled" "not oneself");
                (* Revoke first, clean up after (ilias, 7nqpj7x0): disabled at
                   once, whatever its projects hold (it is also what is done
                   about a leaked token); then, in each project it can be,
                   it leaves: its open tasks to [reassign_to] where that one
                   is a member, else kept with a note; a read-only project
                   is left for later (removing it then cleans up). *)
                let reassign_to =
                  match List.assoc_opt "reassign_to" fields with
                  | Some (`String s) -> Some (parse_handle s)
                  | _ -> None
                in
                or_fail (Registry.disable t.registry p.handle);
                (* The agents it sponsors, now without an enabled sponsor:
                   said (their sponsor can be changed by a server admin). *)
                unsponsored := Registry.unsponsored t.registry p.handle;
                Sessions.remove_principal t.sessions p.handle;
                List.iter
                  (fun (pr : Registry.project) ->
                    if Handle.Map.mem p.handle pr.members then begin
                      let reassign_to =
                        Option.bind reassign_to (fun k ->
                            if (not (Handle.equal k p.handle)) && Registry.is_member t.registry pr k then Some k else None)
                      in
                      let no_admin = Handle.Map.find_opt p.handle pr.members = Some Role.Admin && not (keeps_an_admin t pr p.handle) in
                      (* One project's failure, whatever it is, does not stop
                         the others': it is reported as skipped. *)
                      (* Its open tasks, read first: skipped, they stay its own
                         too, and are reported. *)
                      let owned = try Option.fold ~none:[] ~some:(fun s -> open_owned s p.handle) (Stores.find t.stores pr.id) with
                        | Eio.Cancel.Cancelled _ as e -> raise e
                        | _ -> [] in
                      let kept, skipped =
                        try
                          let store = match Stores.find t.stores pr.id with Some s -> s | None -> failwith ("no store for " ^ pr.id) in
                          leaving t caller pr store ?reassign_to ~keep_tasks:(reassign_to = None) p.handle;
                          ((if reassign_to = None then owned else []), None)
                        with
                        | Eio.Cancel.Cancelled _ as e -> raise e
                        | Fail e -> (owned, Some e.message)
                        | e -> (owned, Some (Printexc.to_string e))
                      in
                      Option.iter
                        (fun why ->
                          prerr_endline (Printf.sprintf "coalesce: disabling %s, project %s skipped: %s" (Handle.to_string p.handle) pr.id why))
                        skipped;
                      if kept <> [] || skipped <> None || no_admin then
                        report :=
                          J.obj
                            J.[
                                "project" @: string pr.id;
                                "kept_tasks" @: list (fun i -> string (Id.to_string i)) kept;
                                opt "skipped" string skipped;
                                "no_admin" @: bool no_admin;
                              ]
                          :: !report
                    end)
                  t.registry.projects
              end
          | Some _ -> fail (Api_error.bad_request ~field:"disabled" "a boolean"));
          let disabled = match List.assoc_opt "disabled" fields with Some (`Bool d) -> d | _ -> p.disabled in
          let fields = List.filter (fun (k, _) -> k <> "disabled" && k <> "reassign_to") fields in
          let self = Handle.equal (Caller.handle caller) p.handle in
          (* An agent's sponsor: server admins (the rule: Registry). *)
          if List.mem_assoc "sponsor" fields && not (Caller.server_admin caller) then
            fail (Api_error.forbidden "server admin, to change an agent's sponsor");
          if not ((Caller.server_admin caller) || sponsor || (self && List.for_all (fun (k, _) -> k = "github") fields)) then
            fail (Api_error.forbidden "server admin or the agent's sponsor (or oneself, for one's GitHub login)");
          let github =
            match List.assoc_opt "github" fields with
            | None -> p.github
            | Some `Null -> None
            | Some (`String s) -> (
                match Principal.check_github s with
                | Error e -> fail (Api_error.bad_request ~field:"github" e)
                (* One principal per login: Registry.update_principal. *)
                | Ok s -> Some s)
            | Some _ -> fail (Api_error.bad_request ~field:"github" "a GitHub login or null")
          in
          let profile =
            match `Assoc fields with
            | `Assoc l -> (
                match List.assoc_opt "profile" l with
                | None -> p.profile
                | Some `Null -> None
                (* An agent's, existing: Registry.update_principal. *)
                | Some (`String name) -> Some name
                | Some _ -> fail (Api_error.bad_request ~field:"profile" "a profile name or null"))
            | _ -> fail (Api_error.bad_request "a JSON object is expected")
          in
          let new_sponsor =
            match List.assoc_opt "sponsor" fields with
            | None -> p.sponsor
            | Some `Null -> None
            | Some (`String s) -> (
                match Handle.of_string s with
                | Ok s -> Some s
                | Error e -> fail (Api_error.bad_request ~field:"sponsor" e))
            | Some _ -> fail (Api_error.bad_request ~field:"sponsor" "a handle or null")
          in
          let p = { p with profile; github; disabled; sponsor = new_sponsor } in
          or_fail (Registry.update_principal t.registry p);
          let extra =
            (match !report with [] -> [] | r -> [ ("disabling", `List (List.rev r)) ])
            @ match !unsponsored with [] -> [] | l -> [ ("agents_without_sponsor", J.list J.handle l) ]
          in
          match Principal.to_json p with `Assoc l when extra <> [] -> json (`Assoc (l @ extra)) | j -> json j)
  | `GET, [ "principals"; h; "tokens" ] ->
      let h = parse_handle h in
      token_access t caller List_tokens h;
      json
        (J.list Token_info.to_json
           (List.filter_map
              (fun (tok : Registry.token) ->
                if Handle.equal tok.principal h then Some (Registry.token_info tok) else None)
              t.registry.tokens))
  | `POST, [ "principals"; h; "tokens" ] ->
      let h = parse_handle h in
      token_access t caller Create_token h;
      if not (Handle.Map.mem h t.registry.principals) then fail (Api_error.not_found "no such principal");
      let name, expires_at, projects, role_cap =
        decode_body req (fun j ->
            ( J.default "name" J.get_string "" j,
              J.opt_field "expires_at" J.get_timestamp j,
              J.opt_field "projects" (J.get_list J.get_string) j,
              J.opt_field "role_cap" Role.of_json j ))
      in
      (* A restriction (wq8n4gkc): existing projects, at least one. *)
      Option.iter
        (fun l ->
          if l = [] then fail (Api_error.bad_request ~field:"projects" "at least one project (or none given: every one)");
          List.iter
            (fun pid ->
              if Registry.find_project t.registry pid = None then fail (Api_error.bad_request ~field:"projects" ("no such project " ^ pid)))
            l)
        projects;
      let projects = Option.map (List.sort_uniq String.compare) projects in
      let tok, secret =
        Registry.new_token t.registry ~principal:h ~issued_by:(Caller.handle caller) ~name ~now:(Store.now ()) ?expires_at ?projects ?role_cap ()
      in
      json ~status:201 (J.obj J.[ "id" @: string tok.id; "token" @: string secret ])
  | `PUT, [ "principals"; h; "password" ] -> Web_session.set_password t req caller (parse_handle h)
  | `DELETE, [ "principals"; h; "tokens"; tid ] ->
      let h = parse_handle h in
      token_access t caller Revoke_token h;
      (* Only a token of [h]'s: the authorization is on [h]. *)
      if not (Registry.remove_token t.registry ~principal:h ~id:tid) then fail (Api_error.not_found "no such token");
      ok_empty ()
  | _ -> error_response (Api_error.not_found "no such endpoint")
