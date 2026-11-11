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
  let p = path () in
  let rec mkdir d =
    if not (Sys.file_exists d) then begin
      mkdir (Filename.dirname d);
      Sys.mkdir d 0o700
    end
  in
  mkdir (Filename.dirname p);
  let line k = function
    | Some v -> Printf.sprintf "%s = %S\n" k v
    | None -> ""
  in
  let contents = line "server" c.server ^ line "token" c.token ^ line "project" c.project in
  Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o600 p (fun oc ->
      Out_channel.output_string oc contents)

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
