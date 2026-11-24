(** Random bytes for ids and secrets (lease holders, connection ids in
    idempotency keys, local MCP URL secrets, WebSocket keys), from the
    kernel (/dev/urandom): unpredictable, and different in every process.
    OCaml's Random is neither unless seeded, and nothing in the CLI seeds
    it. *)

(** [n] random bytes. *)
val bytes : int -> string

(** [n] random hexadecimal digits. *)
val hex : int -> string
