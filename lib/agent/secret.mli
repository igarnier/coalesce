(** Random bytes for ids and secrets (lease holders, connection ids in
    idempotency keys, local MCP URL secrets, WebSocket keys), from the
    kernel (getrandom(2): all [n] bytes, or Unix_error): unpredictable, and different in every process.
    OCaml's Random is neither unless seeded, and nothing in the CLI seeds
    it. *)

(** [n] random bytes. *)
val bytes : int -> string

(** [n] random hexadecimal digits. *)
val hex : int -> string
