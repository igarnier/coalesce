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

let is_blank_line l = String.trim l = ""


(** Canonical form of multi-line text (descriptions, entry bodies, reasons):
    carriage returns are removed, leading and trailing blank lines are dropped, and the
    last line loses its trailing whitespace. Indentation is kept. This is
    what the store format can represent exactly (SPEC §7). *)
let normalize_body s =
  let s = String.concat "" (String.split_on_char '\r' s) in
  let lines = String.split_on_char '\n' s in
  let rec drop_blank = function l :: rest when is_blank_line l -> drop_blank rest | ls -> ls in
  let lines = List.rev (drop_blank (List.rev (drop_blank lines))) in
  match List.rev lines with
  | [] -> ""
  | last :: rest ->
      let n = ref (String.length last) in
      while !n > 0 && (last.[!n - 1] = ' ' || last.[!n - 1] = '\t') do decr n done;
      String.concat "\n" (List.rev (String.sub last 0 !n :: rest))

(** Canonical form of one-line text (titles). *)
let normalize_line s = String.trim s

let cut ~max ~marker s =
  if String.length s <= max then s
  else
    let rec start i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then start (i - 1) else i in
    String.sub s 0 (start max) ^ marker
