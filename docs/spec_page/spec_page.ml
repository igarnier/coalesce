(* SPEC.md as an odoc page (r2t39tx7), so that the documentation links to its
   sections, and there is one SPEC.

   spec_page page FILE: the page, on stdout. Never fails for what FILE holds
   (a build needs the page, also one of the binary alone): what is not
   understood is shown as it is.
   spec_page check FILE: what is not understood, with its line; exit 1 if
   there is any. Run with the tests, also without odoc.

   It knows the markdown SPEC.md uses: headings, paragraphs, lists, tables,
   fenced code, rules (left out), **strong**, *emphasis*, `code`, backslash
   escapes. Anything else that is markdown (links, HTML, quotes, _emphasis_,
   …) is not understood, rather than shown wrongly.

   Labels: §10.4 is {!page-spec.s10_4}; a heading with no number has its
   section's and its words, as s10_4_sandboxes. A § in the text is a link to
   its section, unless it is another document's: after a task's id or an RFC's
   number, or following such a one in a list. *)

let problems = ref []
let problem line fmt = Printf.ksprintf (fun what -> problems := (line, what) :: !problems) fmt
let starts p s = String.starts_with ~prefix:p s
let is_digit c = c >= '0' && c <= '9'
let is_lower c = c >= 'a' && c <= 'z'
let is_alnum c = is_digit c || is_lower c || (c >= 'A' && c <= 'Z')

(* A letter of another alphabet is one byte or more over 127. *)
let is_word c = is_alnum c || Char.code c > 127
let is_space c = c = ' ' || c = '\n'
let drop n s = String.sub s n (String.length s - n)

(* From [i], the first index at which [f] no longer holds. *)
let rec skip f s i = if i < String.length s && f s.[i] then skip f s (i + 1) else i
let indent s = skip (( = ) ' ') s 0
let blank s = String.trim s = ""

(* A section's number at [i] ("10.4"), and where it ends. *)
let number s i =
  let rec go j =
    let k = skip is_digit s j in
    if k + 1 < String.length s && s.[k] = '.' && is_digit s.[k + 1] then go (k + 1) else k
  in
  let j = go i in
  if j = i || not (is_digit s.[i]) then None else Some (String.sub s i (j - i), j)

let label_of n = "s" ^ String.map (function '.' -> '_' | c -> c) n

(* ---------- A heading's level, text and label ---------- *)

let heading s =
  let d = skip (( = ) '#') s 0 in
  if d > 0 && d <= 6 && d < String.length s && s.[d] = ' ' then Some (d, String.trim (drop d s)) else None

let slug s =
  String.split_on_char ' ' (String.map (fun c -> if is_alnum c then Char.lowercase_ascii c else ' ') s)
  |> List.filter (( <> ) "") |> String.concat "_"

(* The sections FILE has, by their numbers: read first, since the text refers
   forward. *)
let sections : (string, unit) Hashtbl.t = Hashtbl.create 64

(* ---------- Text ---------- *)

let escape b c =
  (match c with '\\' | '{' | '}' | '[' | ']' | '@' -> Buffer.add_char b '\\' | _ -> ());
  Buffer.add_char b c

(* Whether what comes before index [i] says that the § there is another
   document's. A word that may be a task's id or not is [`Unclear]: 8
   characters of the ids' alphabet, none a digit (one id in twenty). *)
let foreign s i =
  let rec back j = if j > 0 && is_space s.[j - 1] then back (j - 1) else j in
  let word j =
    let rec go k = if k > 0 && is_alnum s.[k - 1] then go (k - 1) else k in
    let k = go j in
    (String.sub s k (j - k), k)
  in
  let is_id w =
    String.length w = 8
    && String.for_all (fun c -> is_digit c || (is_lower c && not (String.contains "ilou" c))) w
  in
  let w, k = word (back i) in
  if is_id w then if String.exists is_digit w then `Yes else `Unclear w
  else if w <> "" && String.for_all is_digit w && fst (word (back k)) = "RFC" then `Yes
  else `No

(* [s], of line [line] on, as odoc's markup. *)
let rec inline ~line s =
  let n = String.length s in
  let b = Buffer.create (n * 2) in
  let line_at i =
    let l = ref line in
    String.iteri (fun j c -> if j < i && c = '\n' then incr l) s;
    !l
  in
  let at i p = i + String.length p <= n && String.sub s i (String.length p) = p in
  (* The end of the code span opened by the [k] backticks before [i]. *)
  let rec code_end k i =
    match String.index_from_opt s i '`' with
    | None -> None
    | Some j ->
        let e = skip (( = ) '`') s j in
        if e - j = k then Some j else if e >= n then None else code_end k e
  in
  (* The closing [p] (one * or two) from [i], outside code; not a part of a
     longer run, nor after a space. *)
  let rec closing p i =
    if i >= n then None
    else
      match s.[i] with
      | '\\' -> closing p (i + 2)
      | '`' -> (
          let e = skip (( = ) '`') s i in
          match if e >= n then None else code_end (e - i) e with Some j -> closing p (j + (e - i)) | None -> closing p e)
      | '*' ->
          let e = skip (( = ) '*') s i in
          if e - i = String.length p && not (is_space s.[i - 1]) then Some i else closing p e
      | _ -> closing p (i + 1)
  in
  (* [other]: the last § was another document's, and only a list's "," or
     "and" since. *)
  let rec go ~other i =
    if i < n then
      let literal () =
        escape b s.[i];
        go ~other:(other && (is_space s.[i] || s.[i] = ',')) (i + 1)
      in
      let unknown what =
        problem (line_at i) "%s" what;
        literal ()
      in
      match s.[i] with
      | '\\' when i + 1 < n && not (is_word s.[i + 1] || is_space s.[i + 1]) ->
          escape b s.[i + 1];
          go ~other:false (i + 2)
      | '\\' when i + 1 < n && s.[i + 1] = '\n' -> unknown "a line break made with a backslash"
      | '`' -> (
          let e = skip (( = ) '`') s i in
          match if e >= n then None else code_end (e - i) e with
          | None ->
              problem (line_at i) "code that is not closed (a backtick by itself is written \\`)";
              literal ()
          | Some j ->
              let c = String.map (function '\n' -> ' ' | c -> c) (String.sub s e (j - e)) in
              let l = String.length c in
              let c = if l > 2 && c.[0] = ' ' && c.[l - 1] = ' ' then String.sub c 1 (l - 2) else c in
              if String.ends_with ~suffix:"\\" c then problem (line_at i) "code ending with a backslash, which escapes the end of odoc's";
              Buffer.add_char b '[';
              String.iter
                (fun c ->
                  if c = '[' || c = ']' then Buffer.add_char b '\\';
                  Buffer.add_char b c)
                c;
              Buffer.add_char b ']';
              go ~other:false (j + (e - i)))
      | '*' -> (
          let e = skip (( = ) '*') s i in
          let opens = e < n && not (is_space s.[e]) in
          let p = String.sub s i (e - i) in
          match if opens && e - i <= 2 then closing p e else None with
          | Some j when i = 0 || not (is_word s.[i - 1]) ->
              Buffer.add_string b (if e - i = 2 then "{b " else "{i ");
              Buffer.add_string b (inline ~line:(line_at e) (String.sub s e (j - e)));
              Buffer.add_char b '}';
              go ~other:false (j + (e - i))
          | _ when (not opens) && (i = 0 || is_space s.[i - 1]) -> literal ()
          | _ -> unknown "a * that opens or closes nothing (by itself it is written \\*)")
      | '_' when (i = 0 || not (is_word s.[i - 1])) && i + 1 < n && is_word s.[i + 1] ->
          (* Emphasis if another closes it at a word's end. *)
          let rec closes j =
            match String.index_from_opt s j '_' with
            | Some k -> (is_word s.[k - 1] && (k + 1 >= n || not (is_word s.[k + 1] || s.[k + 1] = '_'))) || (k + 1 < n && closes (k + 1))
            | None -> false
          in
          if closes (i + 1) then unknown "emphasis written with _ (use *, or code)" else literal ()
      | ']' when at i "](" || at i "][" -> unknown "a link"
      | '<' when i + 1 < n && (is_alnum s.[i + 1] || s.[i + 1] = '/' || s.[i + 1] = '!') -> unknown "HTML, or a link in <> (in code, if it is neither)"
      | '&' when (let j = skip (fun c -> is_alnum c || c = '#') s (i + 1) in j > i + 1 && j < n && s.[j] = ';') -> unknown "an HTML entity"
      | '~' when at i "~~" -> unknown "struck text (~~)"
      | ' ' when at i "  \n" -> unknown "a line break made with spaces"
      | 'a' when other && at i "and" && i + 3 < n && is_space s.[i + 3] ->
          Buffer.add_string b "and";
          go ~other (i + 3)
      | '\xC2' when at i "§" -> (
          match number s (skip is_space s (i + 2)) with
          | None -> unknown "a § with no number"
          | Some (num, e) ->
              let mine =
                (not other)
                &&
                match foreign s i with
                | `Yes -> false
                | `No -> true
                | `Unclear w ->
                    problem (line_at i) "§%s after %s: SPEC's, or that task's? (put a word between them, or leave the § out)" num w;
                    false
              in
              if mine && Hashtbl.mem sections num then Printf.bprintf b "{{!%s}§%s}" (label_of num) num
              else begin
                if mine then problem (line_at i) "§%s: no such section" num;
                Buffer.add_string b (String.sub s i (e - i))
              end;
              go ~other:(not mine) e)
      | _ -> literal ()
  in
  go ~other:false 0;
  Buffer.contents b

(* ---------- Blocks: lines with their numbers, what indents them removed ---------- *)

type item = { numbered : int option; width : int }

let item s =
  let after i = if i < String.length s && s.[i] = ' ' && not (blank (drop i s)) then Some (skip (( = ) ' ') s i) else None in
  if s = "" then None
  else if s.[0] = '-' then Option.map (fun width -> { numbered = None; width }) (after 1)
  else
    let d = skip is_digit s 0 in
    if d > 0 && d < 10 && d < String.length s && s.[d] = '.' then
      Option.map (fun width -> { numbered = Some (int_of_string (String.sub s 0 d)); width }) (after (d + 1))
    else None

let is_rule s = String.length s >= 3 && String.for_all (( = ) '-') s

(* Whether [s] ends the paragraph before it. *)
let interrupts s =
  blank s || heading s <> None || starts "```" s || starts "|" s || is_rule s
  || match item s with Some { numbered = None | Some 1; _ } -> true | _ -> false

(* What begins a block that is not known, if [s] does. *)
let unknown_block s =
  let d = skip is_digit s 0 in
  if starts ">" s then Some "a quote"
  else if starts "* " s || starts "+ " s then Some "a list written with * or + (use -)"
  else if d > 0 && d < 10 && d + 1 < String.length s && s.[d] = ')' && s.[d + 1] = ' ' then Some "a list numbered with ) (use .)"
  else if starts "~~~" s then Some "code fenced with ~~~ (use ```)"
  else None

(* A table's row in its cells: at each | but an escaped one, which is a | even
   in code. *)
let cells ~line s =
  let s = String.trim s in
  let n = String.length s in
  if n < 2 || s.[n - 1] <> '|' || s.[n - 2] = '\\' then problem line "a table's row that does not end with |";
  let b = Buffer.create 80 in
  let rec go i acc =
    if i >= n then List.rev (if blank (Buffer.contents b) then acc else Buffer.contents b :: acc)
    else if s.[i] = '\\' && i + 1 < n && s.[i + 1] = '|' then begin
      Buffer.add_char b '|';
      go (i + 2) acc
    end
    else if s.[i] = '|' then begin
      let c = Buffer.contents b in
      Buffer.clear b;
      go (i + 1) (c :: acc)
    end
    else begin
      Buffer.add_char b s.[i];
      go (i + 1) acc
    end
  in
  List.map String.trim (go 1 [])

let verbatim ~line lines =
  let s = String.concat "\n" lines in
  let rec holds i = i + 1 < String.length s && ((s.[i] = 'v' && s.[i + 1] = '}') || holds (i + 1)) in
  if holds 0 then problem line "code holding v}, which ends odoc's";
  Printf.sprintf "{v\n%s\nv}" s

let labels : (string, int) Hashtbl.t = Hashtbl.create 64
let section = ref ""

let show_heading ~line d text =
  let label =
    match number text 0 with
    | Some (n, _) ->
        section := label_of n;
        label_of n
    | None -> if !section = "" then slug text else !section ^ "_" ^ slug text
  in
  (match Hashtbl.find_opt labels label with
  | Some l when d > 1 -> problem line "the same label as line %d's heading: %s" l label
  | _ -> Hashtbl.replace labels label line);
  if d = 1 then Printf.sprintf "{0 %s}" (inline ~line text) else Printf.sprintf "{%d:%s %s}" (d - 1) label (inline ~line text)

let rec split_while f acc = function x :: l when f x -> split_while f (x :: acc) l | l -> (List.rev acc, l)

let rec blocks ~top lines =
  match lines with
  | [] -> []
  | (_, s) :: rest when blank s || is_rule s -> blocks ~top rest
  | (line, s) :: rest -> (
      let unknown what =
        problem line "%s" what;
        verbatim ~line [ s ] :: blocks ~top rest
      in
      match (heading s, item s) with
      | Some _, _ when not top -> unknown "a heading in a list"
      | Some (d, text), _ ->
          let h = show_heading ~line d text in
          h :: blocks ~top rest
      | None, _ when starts "```" s -> (
          let code, rest = split_while (fun (_, s) -> not (starts "```" s)) [] rest in
          let v = verbatim ~line (List.map snd code) in
          match rest with
          | _ :: rest -> v :: blocks ~top rest
          | [] ->
              problem line "code that is not closed";
              [ v ])
      | None, _ when starts "|" s ->
          let rows, rest = split_while (fun (_, s) -> starts "|" s) [] lines in
          let t = table rows in
          t :: blocks ~top rest
      | None, Some i -> list ~top ~line i lines
      | None, None ->
          let what = if starts " " s then Some "a line indented for nothing above it" else unknown_block s in
          if what <> None then unknown (Option.get what)
          else
            let more, rest = split_while (fun (_, s) -> not (interrupts s)) [] rest in
            List.iter
              (fun (l, s) ->
                let s = String.trim s in
                if s <> "" && String.for_all (( = ) '=') s then problem l "a heading underlined with =";
                Option.iter (fun what -> problem l "%s, or a wrapped line that begins like one" what) (unknown_block s))
              more;
            let p = inline ~line (String.concat "\n" (s :: List.map (fun (_, s) -> drop (indent s) s) more)) in
            p :: blocks ~top rest)

and table = function
  | (line, head) :: (_, sep) :: body
    when sep <> "" && String.for_all (fun c -> c = '|' || c = '-' || c = ' ') sep && String.contains sep '-' ->
      let columns = List.length (cells ~line head) in
      let row kind (line, s) =
        let cs = cells ~line s in
        if List.length cs <> columns then problem line "a row of %d cells in a table of %d columns (a | in a cell is written \\|)" (List.length cs) columns;
        " {tr " ^ String.concat " " (List.map (fun c -> Printf.sprintf "{%s %s}" kind (inline ~line c)) cs) ^ "}"
      in
      let head = row "th" (line, head) in
      let body = List.map (row "td") body in
      Printf.sprintf "{table\n%s\n}" (String.concat "\n" (head :: body))
  | ((line, _) :: _) as rows ->
      problem line "a table with no |---| below its first row";
      verbatim ~line (List.map snd rows)
  | [] -> ""

(* The list whose first item is at the head of [lines]: an item's are those
   indented to its text, with the blank ones between. *)
and list ~top ~line first lines =
  let same i = Option.is_none i.numbered = Option.is_none first.numbered in
  let rec items k acc = function
    | (line, s) :: rest when (match item s with Some i -> same i | None -> false) ->
        let i = Option.get (item s) in
        (match i.numbered with Some n when n <> k -> problem line "item %d of its list, numbered %d" k n | _ -> ());
        let rec body acc = function
          | (l, s) :: rest when (not (blank s)) && indent s >= i.width -> body ((l, drop i.width s) :: acc) rest
          | ((_, s) :: _) as lines when blank s -> (
              let blanks, rest = split_while (fun (_, s) -> blank s) [] lines in
              match rest with
              | (_, s) :: _ when indent s >= i.width -> body (List.rev_append (List.map (fun (l, _) -> (l, "")) blanks) acc) rest
              | _ -> (List.rev acc, lines))
          | ((l, s) :: rest) as lines ->
              if item s <> None || interrupts s then (List.rev acc, lines)
              else begin
                problem l "a line of a list's item that is not indented to its text (by %d)" i.width;
                body ((l, drop (indent s) s) :: acc) rest
              end
          | [] -> (List.rev acc, [])
        in
        let own, rest = body [ (line, drop i.width s) ] rest in
        let shown = "{li " ^ String.concat "\n\n" (blocks ~top:false own) ^ "}" in
        (* Blank lines between two items of the same list. *)
        let next = snd (split_while (fun (_, s) -> blank s) [] rest) in
        let rest = match next with (_, s) :: _ when (match item s with Some i -> same i | None -> false) -> next | _ -> rest in
        items (k + 1) (shown :: acc) rest
    | rest -> (List.rev acc, rest)
  in
  ignore line;
  let shown, rest = items 1 [] lines in
  let l = Printf.sprintf "{%s\n%s\n}" (if first.numbered = None then "ul" else "ol") (String.concat "\n" shown) in
  l :: blocks ~top rest

(* Under odoc's own style sheet: the text as wide as the window (a grid's
   column is else as wide as its widest table), a wide table or code scrolling
   by itself, and long code in the text broken. *)
let style =
  "{%html:<style>.odoc-content{min-width:0}.odoc-table{display:block}.odoc-table,.odoc-content pre{overflow-x:auto}.odoc-content \
   :not(pre)>code{overflow-wrap:break-word;white-space:normal}</style>%}"

let page file =
  let lines = List.mapi (fun i s -> (i + 1, s)) (String.split_on_char '\n' (In_channel.with_open_bin file In_channel.input_all)) in
  let outside = ref true in
  List.iter
    (fun (_, s) ->
      if starts "```" s then outside := not !outside;
      match heading s with
      | Some (_, text) when !outside -> Option.iter (fun (n, _) -> Hashtbl.replace sections n ()) (number text 0)
      | _ -> ())
    lines;
  match blocks ~top:true lines with
  | title :: rest when starts "{0 " title -> String.concat "\n\n" (title :: style :: rest) ^ "\n"
  | all ->
      problem 1 "a first line that is not the title (# …)";
      String.concat "\n\n" (("{0 " ^ Filename.basename file ^ "}") :: style :: all) ^ "\n"

let () =
  match Sys.argv with
  | [| _; "page"; file |] -> print_string (page file)
  | [| _; "check"; file |] ->
      ignore (page file);
      let l = List.sort_uniq compare !problems in
      List.iter (fun (line, what) -> Printf.eprintf "%s:%d: %s\n" (Filename.basename file) line what) l;
      if l <> [] then exit 1
  | _ ->
      prerr_endline "usage: spec_page (page|check) FILE";
      exit 2
