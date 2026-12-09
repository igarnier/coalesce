let failed path what = Error (Printf.sprintf "%s: %s" path what)
let reason e = Unix.error_message e

(* A directory, possibly through a link: [Ok true]; nothing there: [Ok false]. *)
let is_dir path =
  match Unix.stat path with
  | { Unix.st_kind = S_DIR; _ } -> Ok true
  | _ -> failed path "exists and is not a directory"
  | exception Unix.Unix_error (ENOENT, _, _) -> (
      match Unix.lstat path with
      | _ -> failed path "a link to nothing"
      | exception Unix.Unix_error (ENOENT, _, _) -> Ok false
      | exception Unix.Unix_error (e, _, _) -> failed path (reason e))
  | exception Unix.Unix_error (e, _, _) -> failed path (reason e)

let rec make path =
  match is_dir path with
  | Error _ as e -> e
  | Ok true -> Ok ()
  | Ok false -> (
      let parent = Filename.dirname path in
      match if parent = path then Ok () else make parent with
      | Error _ as e -> e
      | Ok () -> (
          match Unix.mkdir path 0o700 with
          | () -> Ok ()
          | exception Unix.Unix_error (EEXIST, _, _) -> (
              match is_dir path with Ok true -> Ok () | Ok false -> failed path "vanished as it was made" | Error _ as e -> e)
          | exception Unix.Unix_error (e, _, _) -> failed path (reason e)))
