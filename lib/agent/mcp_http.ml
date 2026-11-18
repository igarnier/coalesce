(* The agent host's HTTP endpoint for the coalesce tools (SPEC §10.4):
   POST /mcp/<secret> carries one session's MCP messages (Streamable HTTP,
   answered with JSON; no server-initiated stream, so GET is 405). Listens
   on 127.0.0.1, on a port chosen by the system. *)

let respond ~status ?(content_type = "application/json") body =
  Cohttp_eio.Server.respond_string
    ~headers:(Http.Header.of_list [ ("content-type", content_type) ])
    ~status:(Http.Status.of_int status) ~body ()

(** Start the endpoint; its base URL ([http://127.0.0.1:PORT]). *)
let start ~sw ~net ~log (servers : (string, Coalesce_mcp.Mcp.t) Hashtbl.t) =
  let socket =
    Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, p) -> p | `Unix _ -> 0 in
  let callback _conn (req : Http.Request.t) body =
    let path = Uri.path (Uri.of_string (Http.Request.resource req)) in
    let secret = match String.split_on_char '/' path with [ ""; "mcp"; s ] -> Some s | _ -> None in
    match (Http.Request.meth req, Option.bind secret (Hashtbl.find_opt servers)) with
    | _, None -> respond ~status:404 {|{"error":"no such MCP endpoint"}|}
    | `POST, Some server ->
        let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:(16 * 1024 * 1024) in
        let status, content_type, reply = Coalesce_mcp.Mcp.http_post server ~body in
        respond ~status ~content_type reply
    | (`GET | `DELETE), Some _ -> respond ~status:405 ""
    | _, Some _ -> respond ~status:405 ""
  in
  let server = Cohttp_eio.Server.make ~callback () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Cohttp_eio.Server.run socket server ~on_error:(fun e -> log ("MCP endpoint: " ^ Printexc.to_string e)));
  Printf.sprintf "http://127.0.0.1:%d" port
