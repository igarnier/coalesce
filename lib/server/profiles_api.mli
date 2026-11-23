(** Agent profiles in API v1 (SPEC §9.2, Profiles): read by anyone signed
    in, created, replaced and removed by server admins. *)

open Coalesce_api
open V1

(** [profiles/…]. *)
val handle : Server_state.t -> Api_http.request -> Principal.t -> string list -> Api_http.response
