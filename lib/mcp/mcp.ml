(* A Model Context Protocol server, tools only: JSON-RPC 2.0 messages in,
   responses out. Independent of the transport: stdio and HTTP below, and
   the agent host also feeds it messages tunnelled over ACP (mcp/message). *)

type json = Yojson.Safe.t

(** The outcome of a tool call: text for the model, and whether it is an
    error the model should react to (MCP tool errors, not protocol
    errors). *)
type result = { text : string; is_error : bool }

let ok text = { text; is_error = false }
let error text = { text; is_error = true }

type tool = {
  name : string;
  description : string;
  input_schema : json;  (** a JSON Schema object *)
  call : json -> result;  (** the arguments object *)
}

type t = {
  name : string;
  version : string;
  instructions : string option;
      (** for the client to give its model: how to use these tools (MCP's
          server instructions, in [initialize] and [server/discover]) *)
  tools : tool list;
  max_in_flight : int option;
      (** calls handled at once at most; past it, a call is refused with an
          error at once (hyvyfy85: an agent flooding its tools' server) *)
  in_flight : int ref;
}

(* A server holds its count of calls in flight ([max_in_flight]): it is
   stateful, so one per session whose calls are counted apart (the host
   makes one per session); never shared between them. *)
let make ?instructions ?max_in_flight ~name ~version tools =
  { name; version; instructions; tools; max_in_flight; in_flight = ref 0 }

let tools t = t.tools
let instructions_field t = match t.instructions with Some i -> [ ("instructions", `String i) ] | None -> []

(* Legacy protocol versions (an [initialize] handshake), newest first. A
   client asking for another one gets the newest. *)
let versions = [ "2025-06-18"; "2025-03-26"; "2024-11-05" ]

(* The modern, stateless revision: no handshake; every request carries its
   version and the client's capabilities in [_meta]. *)
let modern = "2026-07-28"

(** Which revisions a transport serves: [Modern] only (MCP over ACP, whose
    binding is 2026-07-28 only), [Dual] (both, chosen per request: a
    request with the modern [_meta] is served statelessly, [initialize]
    selects legacy), or [Legacy] only. *)
type era = Modern | Dual | Legacy

let member k = function `Assoc l -> List.assoc_opt k l | _ -> None

let response id result : json = `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]

let error_response ?data id code message : json =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ( "error",
        `Assoc
          ([ ("code", `Int code); ("message", `String message) ] @ match data with Some d -> [ ("data", d) ] | None -> []) );
    ]

let tool_json (t : tool) : json =
  `Assoc [ ("name", `String t.name); ("description", `String t.description); ("inputSchema", t.input_schema) ]

let result_json (r : result) : json =
  `Assoc [ ("content", `List [ `Assoc [ ("type", `String "text"); ("text", `String r.text) ] ]); ("isError", `Bool r.is_error) ]

let call_tool t params =
  let name = match member "name" params with Some (`String n) -> n | _ -> "" in
  let args = Option.value (member "arguments" params) ~default:(`Assoc []) in
  match List.find_opt (fun (tool : tool) -> tool.name = name) t.tools with
  | None -> Error ("unknown tool: " ^ name)
  | Some tool -> (
      match tool.call args with
      | r -> Ok (result_json r)
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e -> Ok (result_json (error ("internal error: " ^ Printexc.to_string e))))

(* A legacy request (2025-06-18 and earlier). *)
let handle_legacy t id meth params =
  match meth with
  | "initialize" ->
      let version =
        match member "protocolVersion" params with
        | Some (`String v) when List.mem v versions -> v
        | _ -> List.hd versions
      in
      response id
        (`Assoc
           ([
              ("protocolVersion", `String version);
              ("capabilities", `Assoc [ ("tools", `Assoc [ ("listChanged", `Bool false) ]) ]);
              ("serverInfo", `Assoc [ ("name", `String t.name); ("version", `String t.version) ]);
            ]
           @ instructions_field t))
  | "ping" -> response id (`Assoc [])
  | "tools/list" -> response id (`Assoc [ ("tools", `List (List.map tool_json t.tools)) ])
  | "tools/call" -> (
      match call_tool t params with Ok r -> response id r | Error m -> error_response id (-32602) m)
  | m -> error_response id (-32601) ("method not found: " ^ m)

(* A modern request (2026-07-28): validated metadata, [resultType] and the
   server's identity on every result. The tool list depends on who calls
   and on the toolset's scope: private, and not cached for long. *)
let handle_modern t ~era id meth params =
  let meta = Option.value (member "_meta" params) ~default:(`Assoc []) in
  let supported = match era with Dual -> modern :: versions | Modern | Legacy -> [ modern ] in
  let reply fields =
    response id
      (`Assoc
         ((("resultType", `String "complete") :: fields)
         @ [
             ( "_meta",
               `Assoc
                 [
                   ( "io.modelcontextprotocol/serverInfo",
                     `Assoc [ ("name", `String t.name); ("version", `String t.version) ] );
                 ] );
           ]))
  in
  match (member "io.modelcontextprotocol/protocolVersion" meta, member "io.modelcontextprotocol/clientCapabilities" meta) with
  | Some (`String v), _ when v <> modern ->
      error_response id (-32022) "Unsupported protocol version"
        ~data:(`Assoc [ ("supported", `List (List.map (fun v -> `String v) supported)); ("requested", `String v) ])
  | Some (`String _), Some (`Assoc _) -> (
      let cache = [ ("ttlMs", `Int 60_000); ("cacheScope", `String "private") ] in
      match meth with
      | "server/discover" ->
          reply
            ([
               ("supportedVersions", `List (List.map (fun v -> `String v) supported));
               ("capabilities", `Assoc [ ("tools", `Assoc []) ]);
             ]
            @ instructions_field t @ cache)
      | "tools/list" -> reply (("tools", `List (List.map tool_json t.tools)) :: cache)
      | "tools/call" -> (
          match call_tool t params with
          | Ok (`Assoc fields) -> reply fields
          | Ok _ -> error_response id (-32603) "invalid tool result"
          | Error m -> error_response id (-32602) m)
      | m -> error_response id (-32601) ("method not found: " ^ m))
  | _ ->
      error_response id (-32602)
        ("missing or invalid _meta: io.modelcontextprotocol/protocolVersion and \
          io.modelcontextprotocol/clientCapabilities are required (this server speaks " ^ String.concat ", " supported ^ ")")
        ~data:(`Assoc [ ("supported", `List (List.map (fun v -> `String v) supported)) ])

let is_modern params =
  match member "_meta" params with
  | Some meta -> member "io.modelcontextprotocol/protocolVersion" meta <> None
  | None -> false

(** Handle one message: [Some response] for a request, [None] for a
    notification. [era] (default [Dual]) says which revisions to serve.
    Exceptions raised by a tool become tool errors. *)
let handle ?(era = Dual) t (msg : json) : json option =
  let id = member "id" msg in
  let params = match member "params" msg with Some (`Assoc _ as p) -> p | _ -> `Assoc [] in
  match (id, member "method" msg) with
  | None, _ -> None (* notifications: initialized, cancelled, ... *)
  | Some id, Some (`String _) when Option.fold ~none:false ~some:(fun m -> !(t.in_flight) >= m) t.max_in_flight ->
      Some (error_response id (-32000) "too many calls in flight on this server: wait for one to finish")
  | Some id, Some (`String meth) -> (
      incr t.in_flight;
      Fun.protect ~finally:(fun () -> decr t.in_flight) @@ fun () ->
      match era with
      | Legacy -> Some (handle_legacy t id meth params)
      | Modern -> Some (handle_modern t ~era id meth params)
      | Dual -> Some (if is_modern params then handle_modern t ~era id meth params else handle_legacy t id meth params))
  | Some id, _ -> Some (error_response id (-32600) "invalid request")

(** Handle one JSON-RPC message given as text (or a batch); the reply as
    text, if any. Malformed input gets a parse error. *)
let handle_string ?era t (s : string) : string option =
  match Yojson.Safe.from_string s with
  | exception Yojson.Json_error e -> Some (Yojson.Safe.to_string (error_response `Null (-32700) ("parse error: " ^ e)))
  | `List msgs -> (
      match List.filter_map (handle ?era t) msgs with [] -> None | l -> Some (Yojson.Safe.to_string (`List l)))
  | msg -> Option.map Yojson.Safe.to_string (handle ?era t msg)

(** Serve over stdio: one message per line, until end of input. *)
let serve_stdio t ~(stdin : _ Eio.Flow.source) ~(stdout : _ Eio.Flow.sink) =
  let r = Eio.Buf_read.of_flow stdin ~max_size:(64 * 1024 * 1024) in
  try
    while true do
      let line = Eio.Buf_read.line r in
      if String.trim line <> "" then
        match handle_string t line with Some reply -> Eio.Flow.copy_string (reply ^ "\n") stdout | None -> ()
    done
  with End_of_file -> ()

(** Streamable HTTP, minimal: a POSTed message (or batch) is answered in
    the response body as JSON; a notification gets 202 Accepted. The HTTP
    server is the caller's (status, content type, body). *)
let http_post t ~body =
  (* Legacy only: the modern revision's HTTP binding (required headers and
     their validation) is not implemented. *)
  match handle_string ~era:Legacy t body with
  | Some reply -> (200, "application/json", reply)
  | None -> (202, "application/json", "")
