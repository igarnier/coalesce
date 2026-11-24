(** The web UI's files (SPEC §9.2, Web UI), embedded: served with their
    ETag and a content security policy; anything else under the UI's
    routes is its page. *)

(** Status, headers and body for a GET or HEAD of [path] (its segments). *)
val serve : meth:Http.Method.t -> header:(string -> string option) -> string list -> int * (string * string) list * string
