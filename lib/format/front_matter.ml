(* Files made of TOML front matter between "+++" lines, then a markdown body
   (SPEC §7). *)

let delimiter = "+++"

let split src =
  let src = String.concat "" (String.split_on_char '\r' src) in
  let lines = String.split_on_char '\n' src in
  match lines with
  | first :: rest when String.trim first = delimiter ->
      let rec go acc = function
        | [] -> Error "missing closing \"+++\" line"
        | l :: body when String.trim l = delimiter ->
            Ok (String.concat "\n" (List.rev acc), String.concat "\n" body)
        | l :: tl -> go (l :: acc) tl
      in
      go [] rest
  | _ -> Error "file must start with a \"+++\" line"

let join ~toml ~body =
  let body = Coalesce_core.Text.normalize_body body in
  if body = "" then Printf.sprintf "%s\n%s%s\n" delimiter toml delimiter
  else Printf.sprintf "%s\n%s%s\n\n%s\n" delimiter toml delimiter body
