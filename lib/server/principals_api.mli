(** The principals in API v1 (SPEC §1.3, §9.2): listing and creating them,
    changing one (its profile, GitHub login, disabling), its API tokens and
    password, and agent hosts' leases on them. Who may ask is checked
    here; what keeps the registry consistent, in {!Registry}. *)

open Coalesce_api
open V1

(** [principals/…]; [via]: how the caller authenticated (a password
    change keeps the caller's own session). *)
val handle : Server_state.t -> Api_http.request -> via:Auth.credential -> Principal.t -> string list -> Api_http.response
