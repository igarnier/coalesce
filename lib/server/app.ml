(* API v1's entry (SPEC §9.2): a request authenticated once, then handed
   to the module of its resource; writes to a project made idempotent by
   their key; whatever a handler raises turned into an answer. [handle] is
   a pure request -> response function over the state (plus git and file
   IO), so it can be tested without sockets; Http_server adapts it to
   cohttp-eio. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1
open Api_http
open Server_state

type t = Server_state.t

let server_version = "0.1.0"

let create ?session_ttl ?secure_cookies ?write_limits ~sizes ~dd ~registry ~init_store ~open_store ~timeout () =
  let t = Server_state.create ?session_ttl ?secure_cookies ?write_limits ~sizes ~dd ~registry ~init_store ~open_store ~timeout () in
  Publish.open_stores t;
  List.iter (Publish.catch_up t) registry.projects;
  t

let sync_all = Publish.sync_all

let idempotent t (req : request) caller pid f =
  let run () = try f () with Fail e -> error_response e in
  match (req.meth, req.header "idempotency-key") with
  | (`POST | `PUT | `PATCH | `DELETE), Some key -> (
      if not (Idempotency.valid key) then
        fail (Api_error.bad_request ~field:"Idempotency-Key" "Idempotency-Key: 1 to 255 visible ASCII characters");
      (* The request: its method, path, body, and whether its agent host
         wrote it as itself (X-Coalesce-Via, SPEC §5.1): the same key with
         and without the mark is another request. *)
      let fingerprint =
        Digest.to_hex
          (Digest.string
             (String.concat "\000"
                [
                  Http.Method.to_string req.meth;
                  String.concat "/" req.path;
                  req.body;
                  Option.value ~default:"" (req.header "x-coalesce-via");
                ]))
      in
      match
        Idempotency.run t.idempotency
          (* A restricted token's keys are its own (wq8n4gkc): a key used by
             its principal's other credentials never replays for it, nor
             the reverse. *)
          ~scope:
            (String.concat "\000"
               ([ pid; Handle.to_string (Caller.handle caller) ]
               @ match (Caller.restricted caller, Caller.token_id caller) with true, Some id -> [ id ] | _ -> []))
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

(* What a restricted token may do at server level (wq8n4gkc, SPEC §1.2):
   an allow-list, checked before dispatch, of what an agent host needs.
   A route not on it is refused, so one added later is refused until
   classified here. Project routes go through Auth.project_for (absent
   outside the token's projects). *)
let restricted_allows caller (meth : Http.Method.t) path =
  let me = Handle.to_string (Caller.handle caller) in
  match (meth, path) with
  | `GET, ([ "whoami" ] | [ "projects" ] | [ "principals" ] | [ "presence" ] | [ "inbox" ]) -> true
  | `POST, [ "inbox"; "ack" ] -> true
  | (`POST | `DELETE), [ "principals"; h; "lease" ] -> h = me
  | `GET, [ "profiles"; name ] -> (Caller.principal caller).profile = Some name
  | _, "projects" :: _ :: _ -> true
  | _ -> false

let handle_v1 t (req : request) caller rest =
  if Caller.restricted caller && not (restricted_allows caller req.meth rest) then
    fail (Api_error.make 403 "restricted_token" "a restricted token cannot do this: it may work only in its projects");
  match (req.meth, rest) with
  | `GET, [ "whoami" ] -> (
      (* With a restricted token's restriction, so that a client can tell
         why it sees less (wq8n4gkc). *)
      match (Principal.to_json (Caller.principal caller), Caller.restriction caller) with
      | `Assoc l, Some r ->
          json
            (`Assoc
               (l
               @ [
                   ( "restriction",
                     J.obj J.[ opt "projects" (list string) r.projects; opt "role_cap" Role.to_json r.role_cap ] );
                 ]))
      | j, _ -> json j)
  | _, [ "projects" ] -> Project_api.handle_collection t req caller
  | _, "projects" :: pid :: rest -> idempotent t req caller pid (fun () -> Project_api.handle t req caller pid rest)
  | _, ("inbox" | "presence") :: _ -> Inbox_api.handle t req caller rest
  | _, "principals" :: _ -> Principals_api.handle t req caller rest
  | _, "profiles" :: _ -> Profiles_api.handle t req caller rest
  | _ -> error_response (Api_error.not_found "no such endpoint")

let handle t (req : request) =
  try
    match req.path with
    | [ "api" ] when req.meth = `GET ->
        (* "id": this server's identity (bcne8w4x), what its agent hosts
           label their sandboxes with. *)
        (* "sizes": what one write may hold here (vebfwbj9), by name. *)
        json
          (J.obj
             J.
               [
                 "versions" @: list string [ V1.version ];
                 "server" @: string server_version;
                 "id" @: string t.registry.server_id;
                 "sizes" @: obj (List.map (fun (n, v) -> n @: int v) (Sizes.to_assoc t.sizes));
               ])
    | [ "api"; "v1"; "session" ] -> Web_session.handle t req
    | "api" :: "v1" :: rest ->
        let caller = Auth.authenticate t req in
        handle_v1 t req caller rest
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
