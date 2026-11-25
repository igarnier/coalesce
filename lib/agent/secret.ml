(* Random bytes for ids and secrets (lease holders, connection ids in
   idempotency keys, local MCP URL secrets, WebSocket keys and masks), from
   the kernel: getrandom(2), through mirage-crypto-rng's stub (xwsxs2c6),
   which loops until it has all [n] (a short return continues, EINTR
   retries) and raises Unix_error otherwise; no descriptor per call, no
   generator to seed. Unpredictable, and different in every process:
   OCaml's Random is neither unless seeded, and nothing in the CLI seeds
   it. The agent's one source. *)

let bytes n = Mirage_crypto_rng_unix.getrandom n

let hex n = String.sub (Ohex.encode (bytes ((n + 1) / 2))) 0 n
