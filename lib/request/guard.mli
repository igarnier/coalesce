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
(** What a guarded closure may hold: the exchange with the peer (the call,
    reading its answer), and nothing of ours unmarked. A decoder of ours or
    a caller's callback run inside it goes through {!ours}; otherwise its
    [Failure] ([failwith], [int_of_string], …) would be read as the
    peer's. Decoding the answer after [run] needs no mark. *)

(** [ours f]: [f ()], code of ours inside a guarded closure. An exception
    it raises is the enclosing {!run}'s [Unexpected], said with [f]'s own
    backtrace, whatever the exception (a [Failure] included). A cancel,
    [Out_of_memory] and [Stack_overflow] pass through. Only inside a
    {!run}. *)
val ours : (unit -> 'a) -> 'a
