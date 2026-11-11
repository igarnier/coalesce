(* Password hashes (SPEC §1.2): argon2id, as PHC strings
   ($argon2id$v=19$m=…,t=…,p=…$salt$hash), through the system libargon2
   (argon2_stubs.c). The parameters are in the string, so they can be raised
   later without invalidating stored hashes. Hashing takes tens of
   milliseconds and about 19 MiB: callers run it in a system thread, and at
   most [max_concurrent] at once. *)

external argon2id_hash : int -> int -> int -> string -> string -> string = "coalesce_argon2id_hash"
external argon2id_verify : string -> string -> bool = "coalesce_argon2id_verify"

(* OWASP's minimum for argon2id: 19 MiB of memory, 2 passes, 1 lane. *)
let t_cost = 2
let m_cost_kib = 19 * 1024
let parallelism = 1
let min_length = 8
let max_length = 1024

(** [Error] explains why [p] is not acceptable as a password. *)
let check p =
  if String.length p < min_length then Error (Printf.sprintf "a password has at least %d characters" min_length)
  else if String.length p > max_length then Error (Printf.sprintf "a password has at most %d bytes" max_length)
  else Ok ()

let max_concurrent = 4
let slots = Eio.Semaphore.make max_concurrent

(* Run [f] in a system thread, with at most [max_concurrent] at once. *)
let offload f =
  Eio.Semaphore.acquire slots;
  Fun.protect ~finally:(fun () -> Eio.Semaphore.release slots) (fun () -> Eio_unix.run_in_systhread f)

(** Hash [password] in the calling thread (outside Eio: [coalesce admin init]). *)
let hash_blocking password = argon2id_hash t_cost m_cost_kib parallelism (Datadir.random_bytes 16) password

(** Hash [password] (in a system thread). *)
let hash password =
  let salt = Datadir.random_bytes 16 in
  offload (fun () -> argon2id_hash t_cost m_cost_kib parallelism salt password)

(** Whether [password] matches [encoded]. A malformed hash never matches. *)
let verify ~encoded password =
  String.starts_with ~prefix:"$argon2id$" encoded
  && offload (fun () -> try argon2id_verify encoded password with Failure _ -> false)

(* Verified against when a login names no password, so that a failed login
   takes about as long whether or not the handle exists. *)
let dummy_hash = ref None

let dummy () =
  match !dummy_hash with
  | Some h -> h
  | None ->
      (* Not a [lazy]: hashing suspends the fiber, and two fibers may get here. *)
      let h = hash (Datadir.hex (Datadir.random_bytes 16)) in
      dummy_hash := Some h;
      h
