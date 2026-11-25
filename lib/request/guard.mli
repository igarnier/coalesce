(** A request's exceptions, sorted (xmtg3j0s): one guard for the host's
    clients (the coalesce client, the control plane's, GitHub's). *)

(** [Peer]: what the peer did (the network, a closed connection, an
    answer cohttp cannot parse, past a buffer's bound), the request's
    error. [Unexpected]: anything else, a bug of ours. *)
type failure = Peer of string | Unexpected of string

(** [f ()], its exceptions as a [failure]. [peer]: more exceptions that are
    the peer's (a TLS failure, for a client over TLS). An unexpected one is
    said to [unexpected] (default: stderr) with its backtrace, before it is
    returned. A cancel, [Out_of_memory] and [Stack_overflow] are re-raised,
    never caught. *)
val run : ?peer:(exn -> bool) -> ?unexpected:(string -> unit) -> (unit -> 'a) -> ('a, failure) result
