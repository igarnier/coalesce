(* CLI configuration (SPEC §10.1): flags, then environment variables, then
   the config file written by [coalesce login]. *)

type t = { server : string option; token : string option; project : string option }

let path () =
  match Sys.getenv_opt "COALESCE_CONFIG" with
  | Some p -> p
  | None ->
      let base =
        match Sys.getenv_opt "XDG_CONFIG_HOME" with
        | Some d when d <> "" -> d
        | _ -> Filename.concat (Option.value (Sys.getenv_opt "HOME") ~default:".") ".config"
      in
      Filename.concat (Filename.concat base "coalesce") "config.toml"

let load_file () =
  match In_channel.with_open_bin (path ()) In_channel.input_all with
  | exception Sys_error _ -> { server = None; token = None; project = None }
  | s -> (
      match Otoml.Parser.from_string_result s with
      | Ok t ->
          let get k = match Otoml.find_opt t Otoml.get_string [ k ] with Some v -> Some v | None -> None in
          { server = get "server"; token = get "token"; project = get "project" }
      | Error e -> failwith (Printf.sprintf "%s: %s" (path ()) e))

let save c =
  (* A link (a dotfiles manager's) is written through, as before: its
     target is replaced, not the link. *)
  let p = match Unix.realpath (path ()) with r -> r | exception Unix.Unix_error _ -> path () in
  let rec mkdir d =
    if not (Sys.file_exists d) then begin
      mkdir (Filename.dirname d);
      Sys.mkdir d 0o700
    end
  in
  let dir = Filename.dirname p in
  mkdir dir;
  (* TOML strings (xwsxs2c6): OCaml's %S wrote a non-ASCII byte as \ddd,
     which TOML cannot read, so the CLI could not read its own file back. *)
  let line k = function
    | Some v -> Printf.sprintf "%s = %s\n" k (Coalesce_format.Toml_out.string v)
    | None -> ""
  in
  let contents = line "server" c.server ^ line "token" c.token ^ line "project" c.project in
  (* It holds the token: written private and whole. A new file of the
     directory's, created exclusively with mode 600 (temp_file), written and
     synced, then renamed over the old one: never readable by others (an
     existing file's wider mode is not kept), never left truncated by a
     crash mid-write. *)
  let tmp = Filename.temp_file ~temp_dir:dir "config" ".tmp" in
  (* Removed on any failure, the rename's included: it holds the token. *)
  match
    Out_channel.with_open_gen [ Open_wronly; Open_binary ] 0o600 tmp (fun oc ->
        Out_channel.output_string oc contents;
        Out_channel.flush oc;
        Unix.fsync (Unix.descr_of_out_channel oc));
    Unix.rename tmp p
  with
  | () -> ()
  | exception e ->
      (try Sys.remove tmp with Sys_error _ -> ());
      raise e

let resolve ~server ~token ~project =
  let file = lazy (load_file ()) in
  let pick flag env field =
    match flag with
    | Some v -> Some v
    | None -> (
        match Sys.getenv_opt env with
        | Some v when v <> "" -> Some v
        | _ -> field (Lazy.force file))
  in
  {
    server = pick server "COALESCE_SERVER" (fun c -> c.server);
    token = pick token "COALESCE_TOKEN" (fun c -> c.token);
    project = pick project "COALESCE_PROJECT" (fun c -> c.project);
  }
