(* An artifact's path (ydc9why4). See artifact_path.mli. *)

type t = string

let max_segment = 255
let max_length = 1024
let segments t = String.split_on_char '/' t
let to_string t = t
let equal = String.equal

let stored s =
  if s = "" then Error "an empty path"
  else if String.contains s '\000' || String.contains s '\n' then Error "a NUL or a newline in the path"
  else if List.exists (fun seg -> seg = "" || seg = "." || seg = "..") (segments s) then
    Error "an empty, '.' or '..' segment"
  else Ok s

(* Any character Shown escapes, in valid UTF-8 (else [true]). *)
let has_escaped s =
  let rec go i =
    if i >= String.length s then false
    else
      let d = String.get_utf_8_uchar s i in
      if not (Uchar.utf_decode_is_valid d) then true
      else Shown.escaped (Uchar.utf_decode_uchar d) || go (i + Uchar.utf_decode_length d)
  in
  go 0

let starts_with_git seg = String.length seg >= 4 && String.lowercase_ascii (String.sub seg 0 4) = ".git"

let strict s =
  match stored s with
  | Error e -> Error e
  | Ok _ ->
      let segs = segments s in
      if String.length s > max_length then Error (Printf.sprintf "longer than %d bytes" max_length)
      else if not (String.is_valid_utf_8 s) then Error "not valid UTF-8"
      else if has_escaped s then Error "a control or invisible character"
      else if String.contains s '\\' then Error "a backslash"
      else
        match
          List.find_map
            (fun seg ->
              if String.length seg > max_segment then Some (Printf.sprintf "a segment longer than %d bytes" max_segment)
              else if starts_with_git seg then Some "a segment beginning with .git"
              else if String.lowercase_ascii seg = "git~1" then Some "a segment git~1 (.git's short name on NTFS)"
              else if seg.[String.length seg - 1] = '.' then Some "a segment ending in a dot"
              else if String.trim seg <> seg then Some "a segment with leading or trailing blanks"
              else None)
            segs
        with
        | Some e -> Error e
        | None -> Ok s

module Fresh = struct
  type nonrec t = t

  let of_string = strict
  let to_path t = t
  let to_string t = t
end

let decode_segment s =
  let b = Buffer.create (String.length s) in
  let hex c = match c with '0' .. '9' -> Some (Char.code c - 48) | 'a' .. 'f' -> Some (Char.code c - 87) | 'A' .. 'F' -> Some (Char.code c - 55) | _ -> None in
  let rec go i =
    if i >= String.length s then Ok (Buffer.contents b)
    else if s.[i] = '%' then
      if i + 2 >= String.length s then Error "a malformed escape"
      else
        match (hex s.[i + 1], hex s.[i + 2]) with
        | Some h, Some l ->
            let c = Char.chr ((h * 16) + l) in
            if c = '/' then Error "an encoded '/' in a segment"
            else (
              Buffer.add_char b c;
              go (i + 3))
        | _ -> Error "a malformed escape"
    else (
      Buffer.add_char b s.[i];
      go (i + 1))
  in
  go 0
