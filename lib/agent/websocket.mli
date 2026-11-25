(** A minimal WebSocket (RFC 6455), for the attach transport ({!Attach}):
    the client side, and the server side tests need ({!For_tests}). Text
    and binary messages, fragmentation, ping/pong and close; no extensions.
    cohttp-eio has no WebSocket support.

    A socket is abstract (w32dh5ga). It keeps its role (a client masks
    what it sends), one writer at a time, whether its close was sent
    (after it, {!send_text} raises {!Closed}), and the size a message may
    reach: past [max_message] bytes, the connection is given up
    (hyvyfy85). A socket is whole or broken (3ezk3hn1): a write that fails,
    is cancelled, or takes longer than [write_deadline] (default 60 s)
    leaves it broken, and nothing is written to it again ({!send_text}
    raises {!Closed}). No write is protected from cancellation: stopping
    always ends one, whatever the peer does. A frame that breaks RFC 6455 ends it (va1c7n15); a Text
    message's UTF-8 is not checked (its reader parses it as JSON). *)

(** The handshake's accept key for a client's key (RFC 6455 §4.2.2). *)
val accept_key : string -> string

type t
type message = Text of string | Binary of string

(** Sending on a socket whose close was sent, or that is broken (a write
    failed, was cancelled, or passed its deadline). *)
exception Closed

(** A message's size at most, by default: 16 MiB (the tools take an
    artifact of at most 10 MiB; the agent's own messages are far smaller). *)
val default_max_message : int

(** Open a WebSocket on [flow] (a connection to [host]) for [resource],
    with [headers] on the upgrade request. [Error (status, body)] when the
    server answers without upgrading, or with a 101 lacking
    [Upgrade: websocket], [Connection: Upgrade] or the right
    [Sec-WebSocket-Accept] (502). *)
val connect :
  ?max_message:int ->
  ?write_deadline:float ->
  [> `Flow | `R | `W ] Eio.Resource.t ->
  host:string ->
  resource:string ->
  headers:(string * string) list ->
  (t, int * string) result

val send_text : t -> string -> unit

(** The next message, answering pings on the way (between a message's
    fragments too). [Error code] once the connection is closed: [Some]
    the peer's close code, when it closed with a valid one; [None]
    otherwise, including when a frame broke RFC 6455 (closed then with
    1002) or a message passed [max_message] (1009) (va1c7n15). *)
val receive : t -> (message, int option) result

(** Send a close frame (once; [code] default 1000). *)
val close : ?code:int -> t -> unit

(** The server side, for tests (a fake relay). *)
module For_tests : sig
  (** A server's socket over an upgraded connection: [reader] for what
      comes in, [write] for what goes out. *)
  val server : reader:Eio.Buf_read.t -> write:(string -> unit) -> t

  (** Accept a client's upgrade on [flow], with [respond] choosing, from
      the request line and headers, between upgrading and an HTTP refusal
      [(status, body)]. *)
  val accept : [> `Flow | `R | `W ] Eio.Resource.t -> respond:(string -> (string * string) list -> (unit, int * string) result) -> t option
end
