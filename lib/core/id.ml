type t = string

let length = 8

(* Crockford base32, lowercase: no i, l, o, u. *)
let alphabet = "0123456789abcdefghjkmnpqrstvwxyz"
let is_id_char c = String.contains alphabet c

let of_string s =
  if String.length s <> length then
    Error (Printf.sprintf "invalid task id %S: expected %d characters" s length)
  else if not (String.for_all is_id_char s) then
    Error
      (Printf.sprintf "invalid task id %S: expected lowercase Crockford base32" s)
  else Ok s

let of_string_exn s =
  match of_string s with Ok t -> t | Error e -> invalid_arg e

let to_string t = t

let generate st =
  String.init length (fun _ -> alphabet.[Random.State.int st (String.length alphabet)])

let is_valid_prefix p =
  p <> "" && String.length p <= length && String.for_all is_id_char p

let has_prefix ~prefix t = String.starts_with ~prefix t
let compare = String.compare
let equal = String.equal
let pp = Format.pp_print_string

module Set = Set.Make (String)
module Map = Map.Make (String)

let resolve_prefix ~mem ids prefix =
  match of_string prefix with
  | Ok id when mem id -> Ok id
  | _ -> (
      if not (is_valid_prefix prefix) then Error `Not_found
      else
        match List.of_seq (Seq.filter (has_prefix ~prefix) ids) with
        | [] -> Error `Not_found
        | [ id ] -> Ok id
        | l -> Error (`Ambiguous l))
