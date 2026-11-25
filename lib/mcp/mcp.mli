(** A Model Context Protocol server, tools only: JSON-RPC 2.0 messages in,
    responses out. Independent of the transport: stdio and HTTP here, and
    the agent host also feeds it messages tunnelled over ACP
    (mcp/message).

    A server is abstract (w32dh5ga): it holds its count of calls in flight,
    bounded by [max_in_flight] (hyvyfy85: an agent flooding its tools'
    server; past it, a call is refused with an error at once). It is
    stateful, so there is one per session whose calls are counted apart
    (the host makes one per session), never shared between them. *)

type json = Yojson.Safe.t

(** The outcome of a tool call: text for the model, and whether it is an
    error the model should react to (MCP tool errors, not protocol
    errors). *)
type result = { text : string; is_error : bool }

val ok : string -> result
val error : string -> result

type tool = {
  name : string;
  description : string;
  input_schema : json;  (** a JSON Schema object *)
  call : json -> result;  (** given the arguments object; an exception becomes a tool error *)
}

type t

(** [instructions]: for the client to give its model, how to use these
    tools (MCP's server instructions, in [initialize] and
    [server/discover]). *)
val make : ?instructions:string -> ?max_in_flight:int -> name:string -> version:string -> tool list -> t

(** Its tools (calling one directly bypasses the in-flight bound: tests,
    and a check of a tool's name). *)
val tools : t -> tool list

(** The legacy protocol versions (an [initialize] handshake), newest first.
    A client asking for another one gets the newest. *)
val versions : string list

(** Which revisions a transport serves: [Modern] only (MCP over ACP, whose
    binding is 2026-07-28 only), [Dual] (both, chosen per request: a
    request with the modern [_meta] is served statelessly, [initialize]
    selects legacy), or [Legacy] only. *)
type era = Modern | Dual | Legacy

(** Handle one message: [Some response] for a request, [None] for a
    notification or a client's response (this server sends no requests).
    [era] (default [Dual]) says which revisions to serve. Anything else is
    answered -32600 (c3cq15ma), its id null when it has no valid one (a
    string, a number or null): not an object, or an object with neither a
    method nor a result or error. ["jsonrpc"] is not checked (lenient: a
    client omitting it is answered all the same). *)
val handle : ?era:era -> t -> json -> json option

(** Handle one JSON-RPC message given as text (or a batch); the reply as
    text, if any. Malformed input gets a parse error (-32700); an empty
    batch one -32600 (not a list); a batch's elements each as by
    {!handle}. *)
val handle_string : ?era:era -> t -> string -> string option

(** A message on stdio, at most: 64 MiB (one line). *)
val max_line : int

(** Serve over stdio: one message per line, until end of input. Serially:
    one message at a time, each answered before the next line is read, so
    a long tool call delays the next request (the in-flight bound does not
    apply; concurrency is the HTTP transport's, each POST on its own). A
    line over [max_line] (default {!max_line}) is answered -32700, id null,
    and skipped (never held whole), and serving goes on. *)
val serve_stdio :
  ?max_line:int -> t -> stdin:[> Eio.Flow.source_ty ] Eio.Resource.t -> stdout:[> Eio.Flow.sink_ty ] Eio.Resource.t -> unit

(** Streamable HTTP, minimal and legacy only: a POSTed message (or batch)
    is answered in the response body as JSON; a notification gets 202
    Accepted. The HTTP server is the caller's: the status, content type
    and body to send. *)
val http_post : t -> body:string -> int * string * string
