(** The attach transport (abscind relay mode, A2): JSON-RPC messages with a
    relay-mode sandbox's agent, through the control plane's
    [GET /v1/sandboxes/ID/attach] WebSocket (SPEC §10.4).

    Frames from the relay: [{"hello": {"channel", "lastHostSeq"}}] first,
    then [{"seq", "msg"}] numbered within the channel, and
    [{"exit": {"status"}}] when the agent has exited (then the connection
    closes). Frames to it: [{"seq", "msg"}] numbered within our epoch, and
    [{"ack": n}].

    An attach is abstract (w32dh5ga). It keeps:
    - the connection, reopened when it drops, with the same epoch and
      [after]/[channel], so that only what we have not seen is replayed;
    - our frames until a hello confirms them: those the relay already has
      (its hello says up to which) are not sent again. Past
      [max_unconfirmed] bytes sent since the last hello, it reattaches to
      have them confirmed (nyr516cx); a hello then confirming none of
      them ends the attach. A frame's write that fails or takes longer
      than [write_deadline] (default 60 s: a relay that stops reading)
      drops the connection, which reattaches (3ezk3hn1); no send is
      protected from cancellation, so a stop always ends one;
    - the highest seq received: a message seen once is not delivered twice
      (the relay sends the agent's unanswered requests again on every
      attach);
    - the agent's messages held for the reader, at most [max_queued] bytes
      (hyvyfy85): past it, the reader of the relay waits, reading nothing
      more, and the relay keeps what it has not had acknowledged. One
      message is always let in, whatever its size;
    - its ending, once: after it, nothing reattaches and {!receive} gives
      [None]. *)

type json = Yojson.Safe.t

type ending =
  | Exited of Exit_status.t option  (** The agent exited, with how ([None]: not said): one type with a record's exitStatus *)
  | Lost of string  (** Refused or unreachable: why. *)

type config = {
  base : Uri.t;
      (** The control plane: http, or https (TLS, its certificate checked);
          any other scheme is refused, so the token never goes in clear to
          an https URL (84jyqfmf §6). *)
  token : string;  (** The control plane's. *)
  sandbox : string;  (** Its id or key. *)
  epoch : int;  (** Higher than any earlier host's for this sandbox. *)
}

type t

(** Bytes of the agent's messages held for the reader at most, by
    default: 64 MiB. *)
val default_max_queued : int

(** Bytes of our frames sent since the last hello, unconfirmed, before a
    reattach to have them confirmed, by default: 16 MiB. *)
val default_max_unconfirmed : int

(** Attach to [config.sandbox], returning once attached: [Error] when
    refused (a stale epoch, not relay mode, the agent already exited, …) or
    unreachable for [patience] seconds (default 120). The connection is
    kept, and reopened, until the channel ends or [sw] does. [steady]: how
    long a connection must last after its hello to count as one (no backoff
    after it; default 10 s); [hello_timeout]: how long the relay has to say
    hello once upgraded (default 30 s). *)
val connect :
  ?log:(string -> unit) ->
  ?patience:float ->
  ?steady:float ->
  ?hello_timeout:float ->
  ?max_queued:int ->
  ?max_unconfirmed:int ->
  ?write_deadline:float ->
  sw:Eio.Switch.t ->
  net:[> [> `Generic ] Eio.Net.ty ] Eio.Net.t ->
  clock:[> float Eio.Time.clock_ty ] Eio.Resource.t ->
  config ->
  (t, ending) result

(** Resolved once the channel has ended, with how. *)
val ending : t -> ending Eio.Promise.t

(** The relay's channel, once a hello named it. *)
val channel : t -> string option

(** Send one message to the agent (numbered, and kept until a hello
    confirms it). *)
val send : t -> json -> unit

(** The next message from the agent; [None] once the channel has ended
    (see {!ending}). *)
val receive : t -> json option

(** End the channel from this side (an attach given up): the socket
    closed, no reattaching, {!ending} resolved and {!receive} told. *)
val close : t -> unit
