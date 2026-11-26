(* HTTP front-end (cohttp-eio) and server lifecycle. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api

let log fmt = Printf.ksprintf (fun s -> prerr_endline ("coalesce: " ^ s)) fmt
(* A request's body at most (hyvyfy85): an artifact (10 MiB, sent as raw
   bytes) with margin; everything else is far smaller. Enforced while
   reading, before anything is parsed; past it, 413. *)

(* Raised after a response that must be the connection's last (a body
   left unread on the socket would be read as the next request): it ends
   the connection, closing the socket. *)
exception Close_connection

let to_request (req : Http.Request.t) body : Api_http.request =
  let uri = Uri.of_string (Http.Request.resource req) in
  let path = String.split_on_char '/' (Uri.path uri) |> List.filter (( <> ) "") in
  let query = List.map (fun (k, vs) -> (k, String.concat "," vs)) (Uri.query uri) in
  let headers = Http.Request.headers req in
  { meth = Http.Request.meth req; path; query; header = (fun k -> Http.Header.get headers k); body }

(* The address option (jttk1nm8): with [allowed] names, a request whose
   Host is none of them (its name, without the port, compared without
   case) is refused; an absent Host too. The guard against DNS rebinding,
   and what makes "open the board by its own name" enforced. *)
let host_allowed ~allowed (host : string option) =
  match allowed with
  | [] -> true
  | l -> (
      match host with
      | None -> false
      | Some h ->
          let h = String.lowercase_ascii (String.trim h) in
          let name =
            if String.starts_with ~prefix:"[" h then
              (* [v6]:port *)
              match String.index_opt h ']' with Some i -> String.sub h 0 (i + 1) | None -> h
            else match String.rindex_opt h ':' with Some i -> String.sub h 0 i | None -> h
          in
          List.exists (fun a -> String.lowercase_ascii a = name) l)

let misdirected =
  {
    Api_http.status = 421;
    headers = [ ("content-type", "application/json") ];
    body = {|{"error":{"code":"misdirected","message":"this server is not reached by that name (coalesce serve --allowed-host)"}}|};
  }

let callback ~clock ?keepalive ?(allowed_hosts = []) app ((conn_sw, _), _) (req : Http.Request.t) body =
  (* A request without Content-Length or Transfer-Encoding has no body
     (RFC 9112, 6.3): not read, since reading it would wait for the
     connection to close. Browsers send a DELETE without a body that way,
     which used to hang (removing a member from the web UI). *)
  let headers = Http.Request.headers req in
  let max_body = Sizes.get app.Server_state.sizes Sizes.Request in
  let declared = Option.bind (Http.Header.get headers "content-length") Int64.of_string_opt in
  let body =
    match declared with
    (* Declared too large: refused before reading any of it. *)
    | Some n when Int64.compare n (Int64.of_int max_body) > 0 -> Error ()
    | _ when Http.Header.mem headers "content-length" || Http.Header.mem headers "transfer-encoding" -> (
        match Eio.Buf_read.(parse_exn take_all) body ~max_size:max_body with
        | b -> Ok b
        | exception Eio.Buf_read.Buffer_limit_exceeded -> Error ()
        (* How parse_exn reports it: Eio's wording, which the server test
           of a request past the limit (test_request_body) guards. *)
        | exception Failure m when String.starts_with ~prefix:"Buffer size limit exceeded" m -> Error ()
        )
    | _ -> Ok ""
  in
  let respond (r : Api_http.response) =
    (* No content sniffing, on every answer (the static ones set it too). *)
    let headers =
      if List.mem_assoc "x-content-type-options" r.headers then r.headers
      else ("x-content-type-options", "nosniff") :: r.headers
    in
    Cohttp_eio.Server.respond_string ~headers:(Http.Header.of_list headers)
      ~status:(Http.Status.of_int r.status) ~body:r.body ()
  in
  if not (host_allowed ~allowed:allowed_hosts (Http.Header.get headers "host")) then respond misdirected
  else
  match body with
  | Error () ->
      (* The rest of the body may still be on the socket: this answer is
         the connection's last, and the connection is closed. *)
      let answer =
        respond
          {
            status = 413;
            headers = [ ("content-type", "application/json"); ("connection", "close") ];
            body = Printf.sprintf {|{"error":"payload_too_large","message":"the request's body is larger than %s"}|} (Sizes.kib max_body);
          }
      in
      (* Written, then the connection ended. *)
      fun conn ->
        answer conn;
        raise Close_connection
  | Ok body ->
  let req = to_request req body in
  (* GET /api/v1/events streams server-sent events (Live_endpoint). *)
  match Live_endpoint.handle ~clock ?keepalive ~on_close:(Eio.Switch.on_release conn_sw) app req with
  | Some (`Stream (headers, body)) ->
      Cohttp_eio.Server.respond ~headers:(Http.Header.of_list headers) ~status:`OK ~body ()
  | Some (`Response r) -> respond r
  | None -> respond (App.handle app req)

(** Build the application over a data directory (which must be locked).
    Every store gets a pre-receive hook running [hook_exe], the coalesce
    executable, to validate pushes (SPEC §8.4): when it is created, and when
    it is opened, which upgrades older stores and follows the executable if
    it moves. Web sessions last [session_ttl] seconds; [secure_cookies] marks
    their cookie [Secure] even without [X-Forwarded-Proto: https]. *)
let make_app ?session_ttl ?secure_cookies ?write_limits ?(sizes = Sizes.default) env dd ~hook_exe =
  let registry =
    match Registry.load dd with
    | Some r -> r
    | None -> failwith (dd.Datadir.root ^ " is not initialized; run: coalesce admin init")
  in
  let mgr = Eio.Stdenv.process_mgr env and clock = Eio.Stdenv.clock env in
  App.create ?session_ttl ?secure_cookies ?write_limits ~sizes ~dd ~registry
    ~init_store:(fun ~principals ~git_dir project ~actor -> Store.init ~hook_exe ~sizes ~principals mgr ~git_dir ~branch:"coalesce" project ~actor)
    ~open_store:(fun ~principals ~git_dir ~branch ->
      let git = Git.v mgr ~git_dir in
      (* Every store is opened at start (Publish.catch_up): every hook
         carries the server's sizes from then on. *)
      Store.install_hook ~sizes git ~exe:hook_exe ~branch;
      Store.open_ ~sizes ~principals git ~branch)
    ~timeout:(fun secs f -> ignore (Eio.Time.with_timeout clock secs (fun () -> f (); Ok ())))
    ()

let poll_interval = 2.0

(** Serve [app] on an already listening socket until cancelled. Commits
    pushed directly to the stores are picked up every [poll_interval]. SSE
    streams send a keep-alive after [keepalive] seconds without data. *)
let serve ?keepalive ?allowed_hosts env ~sw app socket =
  let clock = Eio.Stdenv.clock env in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec loop () =
        Eio.Time.sleep clock poll_interval;
        (try App.sync_all app with e -> log "sync failed: %s" (Printexc.to_string e));
        loop ()
      in
      loop ());
  let server = Cohttp_eio.Server.make ~callback:(callback ~clock ?keepalive ?allowed_hosts app) () in
  Cohttp_eio.Server.run socket server ~on_error:(function
    | Close_connection -> ()
    | e -> log "connection error: %s" (Printexc.to_string e))

let listen env ~sw ~host ~port =
  let ip =
    match Unix.inet_addr_of_string host with
    | a -> a
    | exception Failure _ -> (Unix.gethostbyname host).h_addr_list.(0)
  in
  let addr = `Tcp (Eio_unix.Net.Ipaddr.of_unix ip, port) in
  Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true (Eio.Stdenv.net env) addr

let run ?secure_cookies ?allowed_hosts ?(limits = Write_limits.default) ?(sizes = Sizes.default) env ~data ~host ~port =
  let dd = Datadir.v data in
  Datadir.lock dd;
  (* The hooks run this very executable (an absolute path on Linux). *)
  let app = make_app ?secure_cookies ~write_limits:(Write_limits.create limits) ~sizes env dd ~hook_exe:Sys.executable_name in
  Eio.Switch.run @@ fun sw ->
  let socket = listen env ~sw ~host ~port in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, p) -> p | `Unix _ -> port in
  log "serving %s on http://%s:%d (API %s)%s" data host port V1.prefix
    (match allowed_hosts with Some (_ :: _ as l) -> ", reached only as " ^ String.concat ", " l | _ -> "");
  log "an agent principal writes at most %d times a minute, creates %d tasks and %d bytes of artifacts an hour (drpj9vnv)"
    limits.writes_per_minute limits.tasks_per_hour limits.artifact_bytes_per_hour;
  log "one write holds at most: %s (vebfwbj9)"
    (String.concat ", " (List.map (fun s -> Printf.sprintf "%s %s" (Sizes.name s) (let v = Sizes.get sizes s in match s with Sizes.Labels | Fields | Links | Dependencies -> string_of_int v | _ -> Sizes.kib v)) Sizes.all));
  serve ?allowed_hosts env ~sw app socket

(** Create a data directory with its first principal, a server admin, and
    return an API token for it (SPEC §1.2 bootstrap). *)
let admin_init ~data ~handle ~display_name =
  let dd = Datadir.v data in
  Datadir.lock dd;
  Fun.protect ~finally:(fun () -> Datadir.unlock dd) @@ fun () ->
  if Registry.load dd <> None then failwith (data ^ " is already initialized");
  let r = Registry.empty dd in
  let p =
    { V1.Principal.handle; kind = Human; display_name; sponsor = None; disabled = false; server_admin = true; profile = None; github = None }
  in
  (match Registry.add_principal r p with Ok () -> () | Error _ -> failwith "admin init: the first principal refused");
  let _, secret = Registry.new_token r ~principal:handle ~issued_by:handle ~name:"admin init" ~now:(Store.now ()) () in
  secret

(** Set a human principal's password directly in a data directory (no
    server may be running on it), and end its web sessions: for
    [coalesce admin init --password-file] and to recover a lost password. *)
let admin_set_password ~data ~handle password =
  let dd = Datadir.v data in
  Datadir.lock dd;
  Fun.protect ~finally:(fun () -> Datadir.unlock dd) @@ fun () ->
  let r = match Registry.load dd with Some r -> r | None -> failwith (data ^ " is not initialized") in
  (match Handle.Map.find_opt handle r.principals with
  | Some { kind = Human; _ } -> ()
  | Some _ -> failwith "agents authenticate with API tokens only"
  | None -> failwith ("no such principal " ^ Handle.to_string handle));
  (match Password.check password with Ok () -> () | Error e -> failwith e);
  Registry.set_password r handle (Password.hash_blocking password);
  let sessions = Sessions.load dd in
  Sessions.remove_principal sessions handle

let admin_new_identity ~data =
  let dd = Datadir.v data in
  Datadir.lock dd;
  Fun.protect ~finally:(fun () -> Datadir.unlock dd) @@ fun () ->
  let r = match Registry.load dd with Some r -> r | None -> failwith (data ^ " is not initialized") in
  Registry.new_identity r;
  r.server_id
