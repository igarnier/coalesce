(** GitHub as a {!Forge.t} (SPEC §10.4, Pull requests): its REST API, with
    a token. The client (its connection, its token, its cache of
    conditional requests) is the forge's own: nothing outside reads the
    token (w32dh5ga). *)

(** [https://api.github.com]. *)
val default_api : string

(** The forge of [repository] ([owner/name]), through [api] (default
    {!default_api}) with [token]. *)
(** [api] must be https: the token would go in clear otherwise
    ([Invalid_argument]); [insecure_http_for_tests] allows an http one, for
    the tests' fake GitHub only. Every request has a deadline
    ({!Coalesce_deadline.Deadline.request}). *)
val make :
  ?api:string ->
  ?insecure_http_for_tests:bool ->
  ?deadline:float ->
  ?max_cached:int ->
  net:[> [> `Generic ] Eio.Net.ty ] Eio.Net.t ->
  clock:[> float Eio.Time.clock_ty ] Eio.Resource.t ->
  token:string ->
  string ->
  Forge.t
