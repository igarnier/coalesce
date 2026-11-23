(** A principal's inbox in API v1 (SPEC §6, §9.2): its notifications
    (long-polled), acknowledging them, and the agent hosts' presence. *)

open Coalesce_api
open V1

(** [inbox], [inbox/ack], [presence]. *)
val handle : Server_state.t -> Api_http.request -> Principal.t -> string list -> Api_http.response
