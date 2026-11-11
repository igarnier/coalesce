type t = string

let is_handle_char = function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false

let of_string s =
  let n = String.length s in
  if n < 2 || n > 32 then
    Error (Printf.sprintf "invalid handle %S: expected 2 to 32 characters" s)
  else if not (Text.is_lower s.[0]) then
    Error (Printf.sprintf "invalid handle %S: must start with a lowercase letter" s)
  else if not (String.for_all is_handle_char s) then
    Error
      (Printf.sprintf "invalid handle %S: only lowercase letters, digits and '-'" s)
  else Ok s

let of_string_exn s =
  match of_string s with Ok t -> t | Error e -> invalid_arg e

let to_string t = t
let compare = String.compare
let equal = String.equal
let pp = Format.pp_print_string

module Set = Set.Make (String)
module Map = Map.Make (String)
