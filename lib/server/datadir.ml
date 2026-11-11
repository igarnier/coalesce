(* The server data directory (SPEC §9.3). Files are small and replaced
   atomically; plain Unix IO is used (it does not yield, which also makes
   each update atomic with respect to other fibers). *)

type t = { root : string; mutable lock_fd : Unix.file_descr option }

let v root = { root; lock_fd = None }
let path t rel = Filename.concat t.root rel
let registry_file t = path t "registry.json"
let inbox_dir t = path t "inbox"
let inbox_file t handle = Filename.concat (inbox_dir t) (Coalesce_core.Handle.to_string handle ^ ".json")
let project_dir t id = path t (Filename.concat "projects" id)
let store_dir t id = Filename.concat (project_dir t id) "store.git"
let cursor_file t id = Filename.concat (project_dir t id) "cursor"

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let read_file path =
  match In_channel.with_open_bin path In_channel.input_all with
  | s -> Some s
  | exception Sys_error _ -> None

let fsync_dir dir =
  match Unix.openfile dir [ Unix.O_RDONLY ] 0 with
  | fd -> (try Unix.fsync fd with Unix.Unix_error _ -> ()); Unix.close fd
  | exception Unix.Unix_error _ -> ()

(** Write [contents] to [path] atomically: temporary file, fsync, rename. *)
let atomic_write path contents =
  mkdir_p (Filename.dirname path);
  let tmp = path ^ ".tmp" in
  let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC; Unix.O_CLOEXEC ] 0o600 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let b = Bytes.unsafe_of_string contents in
      let rec go off =
        if off < Bytes.length b then go (off + Unix.write fd b off (Bytes.length b - off))
      in
      go 0;
      Unix.fsync fd);
  Unix.rename tmp path;
  fsync_dir (Filename.dirname path)

exception Locked of string

(** Take the data directory's lock: one server process per directory. *)
let lock t =
  mkdir_p t.root;
  let fd = Unix.openfile (path t "lock") [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_CLOEXEC ] 0o600 in
  match Unix.lockf fd Unix.F_TLOCK 0 with
  | () -> t.lock_fd <- Some fd
  | exception Unix.Unix_error _ ->
      Unix.close fd;
      raise (Locked (Printf.sprintf "%s is in use by another coalesce process" t.root))

let unlock t =
  match t.lock_fd with
  | Some fd ->
      Unix.close fd;
      t.lock_fd <- None
  | None -> ()

(** Random bytes from the kernel. *)
let random_bytes n =
  In_channel.with_open_bin "/dev/urandom" (fun ic ->
      match In_channel.really_input_string ic n with
      | Some s -> s
      | None -> failwith "short read from /dev/urandom")

let hex s = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

(** Random identifier over the task-id alphabet. *)
let random_id n =
  let alphabet = "0123456789abcdefghjkmnpqrstvwxyz" in
  String.map (fun c -> alphabet.[Char.code c mod 32]) (random_bytes n)
