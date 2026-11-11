let utf8_length s =
  let len = String.length s in
  let rec go i n =
    if i >= len then Some n
    else
      let d = String.get_utf_8_uchar s i in
      if Uchar.utf_decode_is_valid d then go (i + Uchar.utf_decode_length d) (n + 1)
      else None
  in
  go 0 0

let is_valid_utf8 s = Option.is_some (utf8_length s)
let is_blank s = String.trim s = ""
let is_single_line s = not (String.contains s '\n' || String.contains s '\r')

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
