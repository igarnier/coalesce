(* Untrusted text, made safe to show (n230e9a9). See shown.mli. *)

type t = string

(* Default_Ignorable_Code_Point (Unicode 15.1, DerivedCoreProperties). *)
let default_ignorable =
  [
    (0x00AD, 0x00AD);
    (0x034F, 0x034F);
    (0x061C, 0x061C);
    (0x115F, 0x1160);
    (0x17B4, 0x17B5);
    (0x180B, 0x180F);
    (0x200B, 0x200F);
    (0x202A, 0x202E);
    (0x2060, 0x206F);
    (0x3164, 0x3164);
    (0xFE00, 0xFE0F);
    (0xFEFF, 0xFEFF);
    (0xFFA0, 0xFFA0);
    (0xFFF0, 0xFFF8);
    (0x1BCA0, 0x1BCA3);
    (0x1D173, 0x1D17A);
    (0xE0000, 0xE0FFF);
  ]

(* Line breaks other than newline, beyond the controls; and the format
   characters (Cf) that are not default-ignorable yet draw nothing: the
   interlinear annotation controls (made to carry text not shown inline)
   and the Egyptian hieroglyph format controls. The visible Cf characters
   (the Arabic number signs, U+0600–0605, 06DD, 070F, 08E2, 110BD, 110CD)
   stay. *)
let breaks = [ (0x2028, 0x2029) ]
let invisible_format = [ (0xFFF9, 0xFFFB); (0x13430, 0x1343F) ]
let escaped_ranges = default_ignorable @ breaks @ invisible_format

let in_ranges c = List.exists (fun (lo, hi) -> c >= lo && c <= hi)

let escaped u =
  let c = Uchar.to_int u in
  c < 0x20 || c = 0x7F || (c >= 0x80 && c <= 0x9F) || in_ranges c escaped_ranges

let escape ~keep s =
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s then begin
      let d = String.get_utf_8_uchar s i in
      let n = Uchar.utf_decode_length d in
      if not (Uchar.utf_decode_is_valid d) then begin
        Buffer.add_string b (Printf.sprintf "⟨x%02X⟩" (Char.code s.[i]));
        go (i + 1)
      end
      else begin
        let u = Uchar.utf_decode_uchar d in
        let c = Uchar.to_int u in
        if escaped u && not (keep c) then Buffer.add_string b (Printf.sprintf "⟨U+%04X⟩" c)
        else Buffer.add_string b (String.sub s i n);
        go (i + n)
      end
    end
  in
  go 0;
  Buffer.contents b

let inline s = escape ~keep:(fun _ -> false) s

(* In a JSON text, the characters [inline] escapes become \u escapes (as
   UTF-16 surrogate pairs past U+FFFF): the same JSON value, nothing a
   terminal acts on. Outside strings a JSON text is ASCII without
   controls; a byte that is not UTF-8 becomes U+FFFD. *)
let json s =
  let b = Buffer.create (String.length s) in
  let u16 c = Buffer.add_string b (Printf.sprintf "\\u%04x" c) in
  let rec go i =
    if i < String.length s then begin
      let d = String.get_utf_8_uchar s i in
      let n = Uchar.utf_decode_length d in
      if not (Uchar.utf_decode_is_valid d) then (u16 0xFFFD; go (i + 1))
      else begin
        let u = Uchar.utf_decode_uchar d in
        let c = Uchar.to_int u in
        (if c >= 0x20 && escaped u then
           if c > 0xFFFF then (
             let c' = c - 0x10000 in
             u16 (0xD800 lor (c' lsr 10));
             u16 (0xDC00 lor (c' land 0x3FF)))
           else u16 c
         else Buffer.add_string b (String.sub s i n));
        go (i + n)
      end
    end
  in
  go 0;
  Buffer.contents b
let block s = escape ~keep:(fun c -> c = 0x0A || c = 0x09) s

(* What is ordinary in people's text, kept in a body shown to people (the
   web UI, which isolates it): joiners (emoji sequences; Persian and Indic
   scripts), bidi marks and controls (Arabic, Hebrew; isolated, they
   cannot reach past the body), the zero-width space (word breaks in Thai,
   Khmer), the emoji presentation selectors. *)
let ordinary c =
  c = 0x200B || c = 0x200C || c = 0x200D || c = 0x200E || c = 0x200F || c = 0x061C
  || (c >= 0x202A && c <= 0x202E)
  || (c >= 0x2066 && c <= 0x2069)
  || c = 0xFE0E || c = 0xFE0F

let for_people s = escape ~keep:(fun c -> c = 0x0A || c = 0x09 || ordinary c) s

let framed s =
  String.split_on_char '\n' (block s) |> List.map (fun l -> "│ " ^ l) |> String.concat "\n"

let literal s = s
let ( ^ ) = Stdlib.( ^ )
let concat = String.concat
let empty = ""
let to_string s = s
