(* TLS for the host's HTTPS clients (the forge, the sandbox control plane,
   Attach): over a connection, checked against the system's CA
   certificates and the host's name. The CA store is read at the first
   connection, not before: a host that only speaks http needs none. *)

let config =
  lazy
    (Mirage_crypto_rng_unix.use_default ();
     let authenticator =
       match Ca_certs.authenticator () with Ok a -> a | Error (`Msg m) -> failwith ("CA certificates: " ^ m)
     in
     match Tls.Config.client ~authenticator () with Ok c -> c | Error (`Msg m) -> failwith ("TLS: " ^ m))

(** TLS over [raw], a connection to [uri]'s host: the hook of a
    cohttp-eio client. The certificate is checked against the host's name:
    without one that parses (an IP address, a malformed name), no
    connection, rather than a certificate accepted for any name
    (84jyqfmf §6). *)
let connect uri raw =
  match Option.bind (Uri.host uri) (fun h -> Result.to_option (Result.bind (Domain_name.of_string h) Domain_name.host)) with
  | Some host -> Tls_eio.client_of_flow (Lazy.force config) ~host raw
  | None ->
      failwith
        (Printf.sprintf "TLS: %s is not a host name: its certificate cannot be checked"
           (Option.value (Uri.host uri) ~default:"(none)"))

(* A TLS failure is the peer's (Coalesce_request.Guard's [peer]). *)
let peer_failure = function Tls_eio.Tls_failure _ | Tls_eio.Tls_alert _ -> true | _ -> false
