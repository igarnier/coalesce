(** The attach transport (abscind relay mode, A2): JSON-RPC messages with a
    relay-mode sandbox's agent, through the control plane's
    [GET /v1/sandboxes/ID/attach] WebSocket (SPEC §10.4).

    Frames from the relay: [{"hello": {"channel", "lastHostSeq"}}] first,
    then [{"seq", "msg"}] numbered within the channel, [{"ack": n}] (it has
    our frames up to [n], and keeps them), and [{"exit": {"status"}}] when
    the agent has exited (then the connection closes). Frames to it: [{"seq", "msg"}] numbered within our epoch, and
    [{"ack": n}]. Each attach has its own epoch ({!Epoch}), higher than
    any earlier one's, so that the relay numbers our frames from 1 again.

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
    - the highest seq it delivered: a message it delivered once is not
      delivered twice (the relay sends the agent's unanswered requests
      again on every attach, with their seq); a later attach of the same
      {!State} gets them (the highest seq received by any, kept in the
      state, is only where the next one resumes);
    - the agent's messages held for the reader, at most [max_queued] bytes
      (hyvyfy85): past it, the reader of the relay waits, reading nothing
      more, and the relay keeps what it has not had acknowledged. One
      message is always let in, whatever its size;
    - its ending, once: after it, nothing reattaches and {!receive} gives
      [None]. *)

type json = Yojson.Safe.t

type ending =
  | Exited of Exit_status.t option  (** The agent exited, with how ([None]: not said): one type with a record's exitStatus *)
  | Gone of string
      (** The agent is there no more, without its exit: another runs in its
          place (a new channel), or its sandbox is not there: which. *)
  | Lost of string  (** Refused, unreachable, or closed by this host: why. The agent may still run. *)

type config = {
  base : Uri.t;
      (** The control plane: http, or https (TLS, its certificate checked);
          any other scheme is refused, so the token never goes in clear to
          an https URL (84jyqfmf §6). *)
  token : string;  (** The control plane's. *)
  sandbox : string;  (** Its id or key. *)
  epoch : Epoch.t;  (** This attach's: higher than any earlier one's. *)
}

(** The run's state for one sandbox: the relay's channel and the highest
    seq received on it, across the attaches of a host's run, so that a
    later attach resumes with [after]/[channel] like a reattach. Another
    channel at an attach's first hello (another agent process) is
    followed from its start; within an attach, it ends the attach (its
    sessions went with the earlier process). At most one live attach per
    state: {!connect} refuses a second. *)
module State : sig
  type t

  val create : unit -> t
end

type t

(** Bytes of the agent's messages held for the reader at most, by
    default: 64 MiB. *)
val default_max_queued : int

(** Bytes of our frames sent since the last hello, unconfirmed, before a
    reattach to have them confirmed, by default: 16 MiB. *)
val default_max_unconfirmed : int

(** Attach to [config.sandbox], returning once attached: [Error] when
    refused (a stale epoch, not relay mode, the agent already exited, …) or
    unreachable for [patience] seconds (default 120); [Error (Lost _)] at
    once while another attach of [state] lives. The state is left when
    the attach ends. The connection is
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
  state:State.t ->
  config ->
  (t, ending) result

(** Resolved once the channel has ended, with how. *)
val ending : t -> ending Eio.Promise.t

(** The relay's channel, once a hello named it. *)
val channel : t -> string option

(** The connection up now, by its number: one more at each hello, so the
    same number twice is one connection all along. [None] while it is down
    (being reopened) or the channel has ended. *)
val connection : t -> int option

(** This attach's epoch, which its requests' ids start with. *)
val epoch : t -> Epoch.t

(** The highest seq this attach received. *)
val received : t -> int

(** The highest seq its reader has finished with: a message counts once the
    reader asks for the next one, so neither one that is queued nor one being
    handled does. With the control plane's [lastSeq] at or below it, no
    response from before that read is still to come (0pfknnrn), also in a host
    started again, which does not know what its earlier run acknowledged. That
    relies on two things: each attach's [initialize] is answered before its
    link is handed out, with a seq above everything from before the attach;
    and a connection's frames come in ascending seq, the replay first. *)
val handled : t -> int

(** Send one message to the agent (numbered, and kept until a hello
    confirms it). *)
val send : t -> json -> unit

(** The next message from the agent; [None] once the channel has ended
    (see {!val:ending}). *)
val receive : t -> json option

(** End the channel from this side (an attach given up): the socket
    closed, no reattaching, {!val:ending} resolved and {!receive} told. *)
val close : t -> unit

(** For tests only: what cannot be timed from outside. *)
module For_tests : sig
  val unconfirmed_bytes : t -> int

  (** Drop the connection to have our frames confirmed, as past the bound. *)
  val reattach : t -> unit

  (** An ack of [n], as the pump reads one: also after {!reattach}. *)
  val ack : t -> int -> unit
end
