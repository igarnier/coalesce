(** TLS for the host's HTTPS clients (the forge, the sandbox control plane,
    the attach): over a connection, checked against the system's CA
    certificates and the host's name. The CA store is read at the first
    connection, not before: a host that only speaks http needs none. *)

(** Wrap [flow], a connection to [uri]'s host, in TLS, verifying its
    certificate for that host. *)
val connect : Uri.t -> [> `Close | `Flow | `R | `Shutdown | `W ] Eio.Resource.t -> Tls_eio.t

(** Whether an exception is a TLS failure, the peer's: what a client over
    TLS gives {!Coalesce_request.Guard.run} as [peer]. *)
val peer_failure : exn -> bool
