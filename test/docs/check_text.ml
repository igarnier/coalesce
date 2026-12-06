(* check_text SPEC.md PAGE.html: the page has the whole text of SPEC.md, in
   order (r2t39tx7). Both without their markup and spaces, character by
   character. The markup is removed here by a few substitutions, on purpose
   not by the converter's code (docs/spec_page): with the same parser, the two
   would agree on its mistakes. *)

let read path = In_channel.with_open_bin path In_channel.input_all
let sub re by s = Str.global_replace (Str.regexp re) by s

(* A piece of [s] at each [a], alternately outside and inside. *)
let pieces a s = Str.split_delim (Str.regexp_string a) s

(* Code between runs of two backticks or more, as between single ones. *)
let single s =
  Str.full_split (Str.regexp "``+") s
  |> List.fold_left
       (fun (opened, out) p ->
         match (p, opened) with
         | Str.Delim d, None -> (Some d, "`" :: out)
         | Str.Delim d, Some d' when d = d' -> (None, "`" :: out)
         | Str.Text t, None -> (None, t :: out)
         | (Str.Delim t | Str.Text t), Some _ -> (opened, sub "`" "\001" t :: out))
       (None, [])
  |> fun (_, out) -> String.concat "" (List.rev out)

(* The text of SPEC.md, each character that is not a space with its line. *)
let spec_text s =
  let code = ref false in
  let lines =
    List.map
      (fun l ->
        if String.starts_with ~prefix:"```" (String.trim l) then begin
          code := not !code;
          ""
        end
        else if !code then (* as it is, hidden from what follows *)
          String.map (function '`' -> '\001' | '*' -> '\002' | '\\' -> '\003' | c -> c) l
        else
          let l = String.trim l in
          if Str.string_match (Str.regexp "\\(---+\\||[-| ]+\\)$") l 0 && Str.match_end () = String.length l then ""
          else
            let l = if String.starts_with ~prefix:"#" l then sub "^#+ " "" l else sub "^\\(- \\|[0-9]+\\. \\)+" "" l in
            if String.starts_with ~prefix:"|" l then sub "\004" "|" (sub "|" " " (sub "\\\\|" "\004" l)) else l)
      (String.split_on_char '\n' s)
  in
  let text =
    List.mapi
      (fun i p ->
        if i mod 2 = 1 then String.map (function '*' -> '\002' | '\\' -> '\003' | c -> c) p
        else
          let p = sub "\\\\\\*" "\002" p in
          let p = sub " \\* " " \002 " p in
          sub "\\\\\\([^a-zA-Z0-9 \n]\\)" "\\1" (sub "\\*" "" p))
      (pieces "`" (single (sub "\\([ (]\\)\\\\`" "\\1\001" (String.concat "\n" lines))))
    |> String.concat ""
  in
  let line = ref 1 and out = ref [] in
  String.iter
    (function
      | '\n' -> incr line
      | ' ' -> ()
      | c -> out := ((match c with '\001' -> '`' | '\002' -> '*' | '\003' -> '\\' | c -> c), !line) :: !out)
    text;
  Array.of_list (List.rev !out)

(* The page's: its title with the paragraphs before the first section, and its
   content, not its navigation. *)
let page_text s =
  let from a s = match Str.bounded_split_delim (Str.regexp_string a) s 2 with [ _; r ] -> r | _ -> failwith ("no " ^ a ^ " in the page") in
  let upto a s = List.hd (Str.bounded_split_delim (Str.regexp_string a) s 2) in
  let title = upto "</header>" (from "<h1" s) and content = from "<div class=\"odoc-content\"" s in
  let styled = pieces "<style" ("<h1" ^ title ^ "<div" ^ content) in
  String.concat "" (List.mapi (fun i p -> if i = 0 then p else from "</style>" p) styled)
  |> sub "<[^>]*>" "" |> sub "&lt;" "<" |> sub "&gt;" ">" |> sub "&quot;" "\"" |> sub "&#39;\\|&apos;" "'" |> sub "&nbsp;\\|&#160;" " "
  |> sub "&amp;" "&" |> sub "[ \n]+" ""

let () =
  let spec = spec_text (read Sys.argv.(1)) and page = page_text (read Sys.argv.(2)) in
  let n = Array.length spec and m = String.length page in
  if n = 0 then failwith "no text";
  let rec same i = if i < n && i < m && fst spec.(i) = page.[i] then same (i + 1) else i in
  let i = same 0 in
  if i < n || i < m then begin
    let from = max 0 (i - 30) in
    Printf.eprintf "SPEC.md:%d: its text and the page's differ from here (docs/spec_page)\n  SPEC.md: %s\n  page:    %s\n"
      (snd spec.(min i (n - 1)))
      (String.init (min 70 (n - from)) (fun k -> fst spec.(from + k)))
      (String.sub page from (min 70 (m - from)));
    exit 1
  end
