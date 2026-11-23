(* Server state and API v1 request handling (SPEC §9.2). [handle] is a pure
   request -> response function over this state (plus git and file IO), so
   it can be tested without sockets; Http_server adapts it to cohttp-eio. *)

open Coalesce_core
open Coalesce_format
open Coalesce_store
open Coalesce_api
open V1

include Api_http
include Server_state
open Auth
open Tasks_api
open Membership

let server_version = "0.1.0"





let create ?session_ttl ?secure_cookies ~dd ~registry ~init_store ~open_store ~timeout () =
  let t = Server_state.create ?session_ttl ?secure_cookies ~dd ~registry ~init_store ~open_store ~timeout () in
  List.iter (Publish.catch_up t) registry.projects;
  t

let sync_all = Publish.sync_all
let process = Publish.process

let idempotent t (req : request) caller pid f =
  let run () = try f () with Fail e -> error_response e in
  match (req.meth, req.header "idempotency-key") with
  | (`POST | `PUT | `PATCH | `DELETE), Some key -> (
      if not (Idempotency.valid key) then
        fail (Api_error.bad_request ~field:"Idempotency-Key" "Idempotency-Key: 1 to 255 visible ASCII characters");
      let fingerprint =
        Digest.to_hex
          (Digest.string
             (String.concat "\000" [ Http.Method.to_string req.meth; String.concat "/" req.path; req.body ]))
      in
      match
        Idempotency.run t.idempotency
          ~scope:(pid ^ "\000" ^ Handle.to_string caller.Principal.handle)
          ~key ~fingerprint
          ~keep:(fun (r : response) -> r.status < 500)
          run
      with
      | `Fresh r -> r
      | `Replayed r -> { r with headers = ("idempotent-replayed", "true") :: r.headers }
      | `Reused ->
          error_response
            (Api_error.make 422 "idempotency_key_reused" "this Idempotency-Key was used for another request"))
  | _ -> f ()

let project_entry t caller (p : Registry.project) =
  match Registry.role t.registry caller p with
  | Some role -> Some (J.obj J.[ "id" @: string p.id; "name" @: string p.name; "role" @: Role.to_json role ])
  | None -> None

let handle_v1 t (req : request) ~via caller rest =
  match (req.meth, rest) with
  | `GET, [ "whoami" ] -> json (Principal.to_json caller)
  | `GET, [ "projects" ] -> json (`List (List.filter_map (project_entry t caller) t.registry.projects))
  | `POST, [ "projects" ] ->
      require_server_admin caller;
      let pid, pname = decode_body req (fun j -> (J.req "id" J.get_string j, J.req "name" J.get_string j)) in
      if not (Project_file.valid_id pid) then
        fail (Api_error.bad_request ~field:"id" ("invalid project id " ^ pid));
      (* Checked before anything is made on disk; and again as it is added. *)
      if Registry.find_project t.registry pid <> None then fail (registry_error (Project_exists pid));
      let project =
        { Registry.id = pid; name = pname; branch = "coalesce"; members = Handle.Map.singleton caller.handle Role.Admin }
      in
      Datadir.mkdir_p (Datadir.project_dir t.dd pid);
      let store =
        t.init_store ~principals:(Registry.store_principals t.registry pid) ~git_dir:(Datadir.store_dir t.dd pid)
          { Project_file.id = pid; name = pname; repository = None; reviewers = [] } ~actor:caller.handle
      in
      Hashtbl.replace t.stores pid store;
      or_fail (Registry.create_project t.registry project);
      Datadir.atomic_write (Datadir.cursor_file t.dd pid) ((Store.snapshot store).commit ^ "\n");
      json ~status:201 (J.obj J.[ "id" @: string pid; "name" @: string pname; "role" @: Role.to_json Role.Admin ])
  | _, "projects" :: pid :: rest -> idempotent t req caller pid (fun () -> Project_api.handle t req caller pid rest)
  | `GET, [ "inbox" ] ->
      let project = query req "project" in
      let wait =
        match query req "wait" with
        | None -> 0.
        | Some s -> (
            match float_of_string_opt s with
            | Some w when w >= 0. -> Float.min w 300.
            | _ -> fail (Api_error.bad_request ~field:"wait" "wait must be a number of seconds"))
      in
      let deadline = Unix.gettimeofday () +. wait in
      let rec loop () =
        let l = Notifier.list ?project t.notifier caller.handle in
        let remaining = deadline -. Unix.gettimeofday () in
        if l <> [] || remaining <= 0. then l
        else begin
          t.timeout remaining (fun () -> Eio.Condition.await_no_mutex (Notifier.changed t.notifier));
          loop ()
        end
      in
      json (J.list Notification.to_json (loop ()))
  | `POST, [ "inbox"; "ack" ] ->
      let which =
        decode_body req (fun j ->
            if J.default "all" J.get_bool false j then `All else `Ids (J.list_field "ids" J.get_string j))
      in
      json (J.obj J.[ "acked" @: int (Notifier.ack t.notifier caller.handle which) ])
  | `GET, [ "presence" ] ->
      let now = Unix.gettimeofday () in
      json
        (J.list Presence.to_json
           (List.map
              (fun (handle, (l : Lease.lease)) ->
                let online = Lease.online l ~now in
                { Presence.handle; online; host = l.host; since = l.since; last_seen = l.renewed; offers = (if online then l.offers else None) })
              (List.sort (fun (a, _) (b, _) -> Handle.compare a b) (Lease.bindings t.leases))))
  | _, "principals" :: _ -> Principals_api.handle t req ~via caller rest
  | `GET, [ "profiles" ] -> json (J.list Profile.to_json t.registry.profiles)
  | `GET, [ "profiles"; name ] -> (
      match List.find_opt (fun (x : Profile.t) -> x.name = name) t.registry.profiles with
      | Some x -> json (Profile.to_json x)
      | None -> fail (Api_error.not_found "no such profile"))
  | `PUT, [ "profiles"; name ] ->
      (* Created or replaced whole, by server admins (§9.2, Profiles). *)
      require_server_admin caller;
      let x = decode_body req (fun j -> Profile.of_json (match j with `Assoc l -> `Assoc (("name", `String name) :: List.remove_assoc "name" l) | j -> j)) in
      let existed = or_fail (Registry.put_profile t.registry x) in
      json ~status:(if existed then 200 else 201) (Profile.to_json x)
  | `DELETE, [ "profiles"; name ] ->
      require_server_admin caller;
      or_fail (Registry.delete_profile t.registry name);
      ok_empty ()
  | _ -> error_response (Api_error.not_found "no such endpoint")

let handle t (req : request) =
  try
    match req.path with
    | [ "api" ] when req.meth = `GET ->
        json (J.obj J.[ "versions" @: list string [ V1.version ]; "server" @: string server_version ])
    | [ "api"; "v1"; "session" ] -> Web_session.handle t req
    | "api" :: "v1" :: rest ->
        let caller, via = authenticate_with t req in
        handle_v1 t req ~via caller rest
    | "api" :: _ -> error_response (Api_error.not_found "no such endpoint")
    | path ->
        (* The web UI (§9.2, "Web UI"). *)
        let status, headers, body = Static.serve ~meth:req.meth ~header:req.header path in
        { status; headers; body }
  with
  | Fail e -> error_response e
  (* A body (or a field of it) that does not decode, wherever it was read:
     the client's mistake (84jyqfmf §1.1). *)
  | J.Error msg -> error_response (Api_error.bad_request msg)
  | Store.Invalid_store msg | Failure msg -> error_response (Api_error.make 500 "internal" msg)
  | Git.Error _ as e -> error_response (Api_error.make 500 "internal" (Printexc.to_string e))
  (* Anything else is a bug: answered, not a dropped connection. Eio's
     cancellation is not ours to catch. *)
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e ->
      (* The detail in the server's log, not to the client: it may name the
         data directory's paths. *)
      prerr_endline ("coalesce: internal error: " ^ Printexc.to_string e);
      error_response (Api_error.make 500 "internal" "internal error (see the server's log)")
