(* See log_text.mli. The same function as abscind's (experiments 4d1aa70,
   agent/libs/log_text). *)

let refused u =
  let c = Uchar.to_int u in
  c < 0x20 || c = 0x7f
  || (c >= 0x80 && c <= 0x9f)
  || c = 0x2028 || c = 0x2029
  || (c >= 0x202a && c <= 0x202e)
  || (c >= 0x2066 && c <= 0x2069)

(* [s] from 0 up to [stop], escaped into [b]; the offset reached, which is
   [stop] unless the character there would cross it (then that character
   is left out whole). *)
let add b s ~stop =
  let rec go i =
    if i >= stop then i
    else
      let d = String.get_utf_8_uchar s i in
      let n = Uchar.utf_decode_length d in
      if not (Uchar.utf_decode_is_valid d) then (
        Printf.bprintf b "\\x%02x" (Char.code s.[i]);
        go (i + 1))
      else if i + n > stop then i
      else
        let u = Uchar.utf_decode_uchar d in
        let c = Uchar.to_int u in
        if refused u then if c < 0x80 then Printf.bprintf b "\\x%02x" c else Printf.bprintf b "\\u{%04x}" c
        else Buffer.add_string b (String.sub s i n);
        go (i + n)
  in
  go 0

(* [s] up to [stop] as it is, the offset reached: [stop], unless a
   character there would cross it (then left out whole). *)
let cut s ~stop =
  let rec go i =
    if i >= stop then i
    else
      let d = String.get_utf_8_uchar s i in
      let n = if Uchar.utf_decode_is_valid d then Uchar.utf_decode_length d else 1 in
      if i + n > stop then i else go (i + n)
  in
  go 0

let bounded ?(max = 200) s =
  let n = String.length s in
  if n <= max then s
  else
    let reached = cut s ~stop:max in
    String.sub s 0 reached ^ Printf.sprintf "... (%d bytes)" n

let escape s =
  let b = Buffer.create (String.length s) in
  ignore (add b s ~stop:(String.length s));
  Buffer.contents b

let shown ?(max = 200) s =
  let n = String.length s in
  let b = Buffer.create (min n max + 16) in
  let reached = add b s ~stop:(min n max) in
  if reached < n then Printf.bprintf b "... (%d bytes)" n;
  Buffer.contents b

let sink_max = 4000
let sink ~prefix msg = prerr_endline (prefix ^ shown ~max:sink_max msg)
