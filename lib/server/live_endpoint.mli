(** GET /api/v1/events (SPEC §9.3): the live stream, as server-sent
    events: a hello (each project's revision), then revisions of the
    caller's projects and its own notifications, with a keep-alive comment
    every [keepalive] seconds; ended when the connection closes. *)

(** [Some] for the events route ([`Stream], or a [`Response] refusing it),
    [None] for any other request. *)
val handle :
  clock:[> float Eio.Time.clock_ty ] Eio.Time.clock ->
  ?keepalive:float ->
  on_close:((unit -> unit) -> 'a) ->
  Server_state.t ->
  Api_http.request ->
  [ `Response of Api_http.response | `Stream of (string * string) list * Eio.Flow.source_ty Eio.Resource.t ] option
