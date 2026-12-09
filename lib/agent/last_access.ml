open Coalesce_core

type t = { me : Handle.t; server : string; project : string }

let suffix = ".access"
let digest token = Digestif.SHA256.(to_hex (digest_string token))

let write ~log ~state_file ~token t =
  let json =
    `Assoc
      [
        ("principal", `String (Handle.to_string t.me));
        ("server", `String t.server);
        ("project", `String t.project);
        ("token_sha256", `String (digest token));
      ]
  in
  let file = state_file ^ suffix in
  let tmp = file ^ ".tmp" in
  try
    (match Coalesce_fsutil.Dirs.make (Filename.dirname file) with Ok () -> () | Error e -> raise (Sys_error e));
    Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o600 tmp (fun oc -> Out_channel.output_string oc (Yojson.Safe.to_string json));
    Sys.rename tmp file
  with Sys_error e -> log ("saving who this host is: " ^ e ^ ": if its access is gone when it is next started, it can't stop its sandboxes")

let read file =
  match Yojson.Safe.from_file file with
  | exception (Sys_error e | Yojson.Json_error e) -> Error e
  | `Assoc l -> (
      let s k = match List.assoc_opt k l with Some (`String s) -> Some s | _ -> None in
      match (Option.map Handle.of_string (s "principal"), s "server", s "project", s "token_sha256") with
      | Some (Ok me), Some server, Some project, Some token -> Ok (token, { me; server; project })
      | _ -> Error "not as this host writes it")
  | _ -> Error "not an object"

let remove ~log ~state_file ~token =
  let file = state_file ^ suffix in
  if Sys.file_exists file then
    match read file with
    | Ok (d, _) when d <> digest token -> ()
    | Ok _ -> ( try Sys.remove file with Sys_error e -> log ("removing " ^ file ^ ": " ^ e))
    | Error e -> log (Printf.sprintf "%s: %s" file e)

let find ~log ~dir ~token ~project =
  let files = match Sys.readdir dir with a -> Array.to_list a | exception Sys_error _ -> [] in
  List.find_map
    (fun f ->
      if not (Filename.check_suffix f suffix) then None
      else
        let file = Filename.concat dir f in
        match read file with
        | Error e ->
            log (Printf.sprintf "%s: %s" file e);
            None
        | Ok (d, t) -> if d = digest token && t.project = project then Some (Filename.chop_suffix file suffix, t) else None)
    (List.sort compare files)
