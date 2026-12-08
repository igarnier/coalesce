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

(** A request that makes, deletes, suspends or resumes a sandbox (n2epk78x). The
    control plane ends a Podman command that hangs after two minutes, and one
    request can take that twice; it goes on with one that was given up, so the
    next would only wait behind it. *)
val sandbox : float

val file : float
val long_poll_margin : float

(** An agent's answer to a request that neither opens a session nor is a turn
    (416jscq6). *)
val agent : float

(** A request a stopping process makes on its way out (an agent host's
    lease release): short, so that a stop is prompt whatever the server;
    what it releases lapses by itself if the request fails. *)
val release_at_stop : float

(** A transfer with no progress for this long is stalled (git's own
    low-speed limit, ssh's keep-alive): 60 s. *)
val stall : float

(** A git command's whole run at most, as a last resort for a transfer
    that trickles for ever (the operator's to change): an hour. *)
val git_ceiling : float
