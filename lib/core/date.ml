type t = string

let is_leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let days_in_month ~year ~month =
  match month with
  | 2 -> if is_leap year then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

let valid_ymd ~year ~month ~day =
  year >= 1 && month >= 1 && month <= 12 && day >= 1
  && day <= days_in_month ~year ~month

let of_string s =
  let open Text in
  if
    String.length s = 10
    && s.[4] = '-' && s.[7] = '-'
    && all_digits s 0 4 && all_digits s 5 2 && all_digits s 8 2
    && valid_ymd ~year:(int_at s 0 4) ~month:(int_at s 5 2) ~day:(int_at s 8 2)
  then Ok s
  else Error (Printf.sprintf "invalid date %S: expected YYYY-MM-DD" s)

let of_string_exn s =
  match of_string s with Ok t -> t | Error e -> invalid_arg e

let to_string t = t
let compare = String.compare
let equal = String.equal
let pp = Format.pp_print_string
