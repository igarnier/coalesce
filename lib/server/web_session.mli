(** Web sessions and passwords (SPEC §1.2): signing in with a password
    (rate limited), the session cookie (Secure behind HTTPS), signing out,
    and changing a password. *)

open Coalesce_core
open Coalesce_api
open V1

(** [api/v1/session]: POST signs in, GET says who, DELETE signs out. *)
val handle : Server_state.t -> Api_http.request -> Api_http.response

(** [PUT principals/<h>/password]: oneself (with the current password) or
    a server admin; [h]'s other sessions end, the caller's own one kept
    when it authenticated [via] it. *)
val set_password :
  Server_state.t -> Api_http.request -> via:Auth.credential -> Principal.t -> Handle.t -> Api_http.response
