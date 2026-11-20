(* Random bytes for ids and secrets (lease holders, connection ids in
   idempotency keys, local MCP URL secrets, WebSocket keys), from the
   kernel: unpredictable, and different in every process. OCaml's Random is
   neither unless seeded, and nothing in the CLI seeds it. *)

let bytes n = In_channel.with_open_bin "/dev/urandom" (fun ic -> really_input_string ic n)

let hex n =
  let b = bytes ((n + 1) / 2) in
  String.sub (String.concat "" (List.init (String.length b) (fun i -> Printf.sprintf "%02x" (Char.code b.[i])))) 0 n
