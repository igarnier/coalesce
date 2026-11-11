(* HTTP front-end (cohttp-eio) and server lifecycle. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api

let log fmt = Printf.ksprintf (fun s -> prerr_endline ("coalesce: " ^ s)) fmt
let max_body = 64 * 1024 * 1024

let to_request (req : Http.Request.t) body : App.request =
  let uri = Uri.of_string (Http.Request.resource req) in
  let path = String.split_on_char '/' (Uri.path uri) |> List.filter (( <> ) "") in
  let query = List.map (fun (k, vs) -> (k, String.concat "," vs)) (Uri.query uri) in
  let headers = Http.Request.headers req in
  { meth = Http.Request.meth req; path; query; header = (fun k -> Http.Header.get headers k); body }

let callback ~clock ?keepalive app ((conn_sw, _), _) (req : Http.Request.t) body =
  let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_body in
  let req = to_request req body in
  let respond (r : App.response) =
    Cohttp_eio.Server.respond_string ~headers:(Http.Header.of_list r.headers)
      ~status:(Http.Status.of_int r.status) ~body:r.body ()
  in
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
    it moves. *)
let make_app env dd ~hook_exe =
  let registry =
    match Registry.load dd with
    | Some r -> r
    | None -> failwith (dd.Datadir.root ^ " is not initialized; run: coalesce admin init")
  in
  let mgr = Eio.Stdenv.process_mgr env and clock = Eio.Stdenv.clock env in
  App.create ~dd ~registry
    ~init_store:(fun ~git_dir project ~actor -> Store.init ~hook_exe mgr ~git_dir ~branch:"coalesce" project ~actor)
    ~open_store:(fun ~git_dir ~branch ->
      let git = Git.v mgr ~git_dir in
      Store.install_hook git ~exe:hook_exe ~branch;
      Store.open_ git ~branch)
    ~timeout:(fun secs f -> ignore (Eio.Time.with_timeout clock secs (fun () -> f (); Ok ())))

let poll_interval = 2.0

(** Serve [app] on an already listening socket until cancelled. Commits
    pushed directly to the stores are picked up every [poll_interval]. SSE
    streams send a keep-alive after [keepalive] seconds without data. *)
let serve ?keepalive env ~sw app socket =
  let clock = Eio.Stdenv.clock env in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec loop () =
        Eio.Time.sleep clock poll_interval;
        (try App.sync_all app with e -> log "sync failed: %s" (Printexc.to_string e));
        loop ()
      in
      loop ());
  let server = Cohttp_eio.Server.make ~callback:(callback ~clock ?keepalive app) () in
  Cohttp_eio.Server.run socket server ~on_error:(fun e -> log "connection error: %s" (Printexc.to_string e))

let listen env ~sw ~host ~port =
  let ip =
    match Unix.inet_addr_of_string host with
    | a -> a
    | exception Failure _ -> (Unix.gethostbyname host).h_addr_list.(0)
  in
  let addr = `Tcp (Eio_unix.Net.Ipaddr.of_unix ip, port) in
  Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true (Eio.Stdenv.net env) addr

let run env ~data ~host ~port =
  let dd = Datadir.v data in
  Datadir.lock dd;
  (* The hooks run this very executable (an absolute path on Linux). *)
  let app = make_app env dd ~hook_exe:Sys.executable_name in
  Eio.Switch.run @@ fun sw ->
  let socket = listen env ~sw ~host ~port in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, p) -> p | `Unix _ -> port in
  log "serving %s on http://%s:%d (API %s)" data host port V1.prefix;
  serve env ~sw app socket

(** Create a data directory with its first principal, a server admin, and
    return an API token for it (SPEC §1.2 bootstrap). *)
let admin_init ~data ~handle ~display_name =
  let dd = Datadir.v data in
  Datadir.lock dd;
  Fun.protect ~finally:(fun () -> Datadir.unlock dd) @@ fun () ->
  if Registry.load dd <> None then failwith (data ^ " is already initialized");
  let r = Registry.empty () in
  let p =
    { V1.Principal.handle; kind = Human; display_name; sponsor = None; disabled = false; server_admin = true }
  in
  r.principals <- Handle.Map.singleton handle p;
  let _, secret = Registry.new_token r ~principal:handle ~name:"admin init" ~now:(Store.now ()) () in
  Registry.save dd r;
  secret
