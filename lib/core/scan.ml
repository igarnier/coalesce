(* Scanning helpers for the parsers of handles, dates and timestamps:
   private to the library (dune's private_modules). *)

let is_digit = function '0' .. '9' -> true | _ -> false
let is_lower = function 'a' .. 'z' -> true | _ -> false

let all_digits s off n =
  off + n <= String.length s
  &&
  let ok = ref true in
  for i = off to off + n - 1 do
    if not (is_digit s.[i]) then ok := false
  done;
  !ok

let int_at s off n = int_of_string (String.sub s off n)
