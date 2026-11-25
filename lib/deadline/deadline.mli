(** A request with a deadline (pgp27de4): [f] run, and cancelled if it has
    not returned within [seconds] (its switch then ends, closing its
    connection). [None] on the deadline. The host's HTTP clients use it for
    every request but their streams (the live events, the control plane's
    events), which are long-lived by design: a stalled peer can block none
    of them for ever. *)
val within : float -> (unit -> 'a) -> 'a option

(** The deadlines, in seconds: an ordinary request; a file's transfer (a
    git bundle, up to 256 MiB); the margin past a long poll's own wait. *)
val request : float

val file : float
val long_poll_margin : float

(** A request a stopping process makes on its way out (an agent host's
    lease release): short, so that a stop is prompt whatever the server;
    what it releases lapses by itself if the request fails. *)
val release_at_stop : float
