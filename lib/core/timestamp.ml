type t = string

let error s = Error (Printf.sprintf "invalid timestamp %S: expected YYYY-MM-DDTHH:MM:SSZ" s)

let of_string s =
  let open Scan in
  if
    String.length s = 20
    && s.[4] = '-' && s.[7] = '-' && s.[10] = 'T' && s.[13] = ':' && s.[16] = ':'
    && s.[19] = 'Z'
    && all_digits s 0 4 && all_digits s 5 2 && all_digits s 8 2
    && all_digits s 11 2 && all_digits s 14 2 && all_digits s 17 2
  then
    let month = int_at s 5 2 and day = int_at s 8 2 in
    let hour = int_at s 11 2 and minute = int_at s 14 2 and second = int_at s 17 2 in
    if
      Date.valid_ymd ~year:(int_at s 0 4) ~month ~day
      && hour < 24 && minute < 60 && second <= 60
    then Ok s
    else error s
  else error s

let of_string_exn s =
  match of_string s with Ok t -> t | Error e -> invalid_arg e

let make ~year ~month ~day ~hour ~minute ~second =
  of_string
    (Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" year month day hour minute second)

(* The one conversion of a time in seconds since the epoch (the caller's
   clock: Unix.gettimeofday) to a timestamp, UTC, to the second
   (xmtg3j0s: the store and the sessions each had theirs). *)
let of_unix_seconds f =
  match Ptime.of_float_s f with
  | None -> invalid_arg (Printf.sprintf "Timestamp.of_unix_seconds: %f" f)
  | Some p ->
      let (year, month, day), ((hour, minute, second), _) = Ptime.to_date_time p in
      Result.get_ok (make ~year ~month ~day ~hour ~minute ~second:(min second 59))

let to_string t = t

(* Back to seconds since the epoch, for a duration (a notice's deadline). *)
let to_unix_seconds t =
  let i = int_of_string in
  match
    Ptime.of_date_time
      ( (i (String.sub t 0 4), i (String.sub t 5 2), i (String.sub t 8 2)),
        ((i (String.sub t 11 2), i (String.sub t 14 2), min 59 (i (String.sub t 17 2))), 0) )
  with
  | Some p -> Ptime.to_float_s p
  | None -> invalid_arg ("Timestamp.to_unix_seconds: " ^ t)
let compare = String.compare
let equal = String.equal
let pp = Format.pp_print_string
