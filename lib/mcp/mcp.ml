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

type t = { name : string; version : string; tools : tool list }

let make ~name ~version tools = { name; version; tools }

(* Protocol versions this server speaks, newest first. A client asking for
   another one gets the newest. *)
let versions = [ "2025-06-18"; "2025-03-26"; "2024-11-05" ]

let member k = function `Assoc l -> List.assoc_opt k l | _ -> None

let response id result : json = `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]

let error_response id code message : json =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
    ]

let tool_json (t : tool) : json =
  `Assoc [ ("name", `String t.name); ("description", `String t.description); ("inputSchema", t.input_schema) ]

let result_json (r : result) : json =
  `Assoc [ ("content", `List [ `Assoc [ ("type", `String "text"); ("text", `String r.text) ] ]); ("isError", `Bool r.is_error) ]

(** Handle one message: [Some response] for a request, [None] for a
    notification. Exceptions raised by a tool become tool errors. *)
let handle t (msg : json) : json option =
  let id = member "id" msg in
  let params = Option.value (member "params" msg) ~default:(`Assoc []) in
  match (id, member "method" msg) with
  | None, _ -> None (* notifications: initialized, cancelled, ... *)
  | Some id, Some (`String "initialize") ->
      let version =
        match member "protocolVersion" params with
        | Some (`String v) when List.mem v versions -> v
        | _ -> List.hd versions
      in
      Some
        (response id
           (`Assoc
              [
                ("protocolVersion", `String version);
                ("capabilities", `Assoc [ ("tools", `Assoc [ ("listChanged", `Bool false) ]) ]);
                ("serverInfo", `Assoc [ ("name", `String t.name); ("version", `String t.version) ]);
              ]))
  | Some id, Some (`String "ping") -> Some (response id (`Assoc []))
  | Some id, Some (`String "tools/list") -> Some (response id (`Assoc [ ("tools", `List (List.map tool_json t.tools)) ]))
  | Some id, Some (`String "tools/call") -> (
      let name = match member "name" params with Some (`String n) -> n | _ -> "" in
      let args = Option.value (member "arguments" params) ~default:(`Assoc []) in
      match List.find_opt (fun (tool : tool) -> tool.name = name) t.tools with
      | None -> Some (error_response id (-32602) ("unknown tool: " ^ name))
      | Some tool ->
          let r =
            match tool.call args with
            | r -> r
            | exception (Eio.Cancel.Cancelled _ as e) -> raise e
            | exception e -> error ("internal error: " ^ Printexc.to_string e)
          in
          Some (response id (result_json r)))
  | Some id, Some (`String m) -> Some (error_response id (-32601) ("method not found: " ^ m))
  | Some id, _ -> Some (error_response id (-32600) "invalid request")

(** Handle one JSON-RPC message given as text (or a batch); the reply as
    text, if any. Malformed input gets a parse error. *)
let handle_string t (s : string) : string option =
  match Yojson.Safe.from_string s with
  | exception Yojson.Json_error e -> Some (Yojson.Safe.to_string (error_response `Null (-32700) ("parse error: " ^ e)))
  | `List msgs -> (
      match List.filter_map (handle t) msgs with [] -> None | l -> Some (Yojson.Safe.to_string (`List l)))
  | msg -> Option.map Yojson.Safe.to_string (handle t msg)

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
  match handle_string t body with
  | Some reply -> (200, "application/json", reply)
  | None -> (202, "application/json", "")
