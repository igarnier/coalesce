(** The agent host's HTTP endpoint for the coalesce tools (SPEC §10.4):
    [POST /mcp/<secret>] carries one session's MCP messages (Streamable
    HTTP, answered with JSON; no server-initiated stream, so GET is 405).
    It listens on 127.0.0.1, on a port the system chooses; a request whose
    secret names no session is 404, and a body is at most 16 MiB. *)

(** Start the endpoint until [sw] ends, [servers] giving each secret's
    session's tools; its base URL ([http://127.0.0.1:PORT]). *)
val start :
  sw:Eio.Switch.t ->
  net:[> [> `Generic ] Eio.Net.ty ] Eio.Net.t ->
  log:(string -> unit) ->
  (string -> Coalesce_mcp.Mcp.t option) ->
  string
