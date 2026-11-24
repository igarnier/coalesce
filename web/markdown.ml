(* A small, safe subset of markdown for entry bodies, descriptions and
   acceptance criteria (SPEC §10.2):

   - blocks: paragraphs (blank-line separated; single newlines are line
     breaks), headings (#…), bullet lists (dash or star), numbered lists (1.),
     fenced code blocks (```), quotes (>), tables (GitHub's: a header row,
     a delimiter row of dashes with optional colons for alignment, body
     rows; cells split on unescaped pipes outside `code`);
   - inline: `code`, **bold**, *italic* or _italic_, [text](url), bare
     http(s) URLs; the rest goes through [text] (task-id links).

   Never raw HTML: every character of the source ends up in a text node, and
   links only go to http(s) URLs or to the page's own #routes. Pure. *)

(* ---------- Inline ---------- *)

let safe_href u =
  String.starts_with ~prefix:"https://" u || String.starts_with ~prefix:"http://" u || String.starts_with ~prefix:"#/" u

(* An external link whose text is not its own address shows where it goes
   (n230e9a9): its host, after the text, so that "docs" cannot hide
   evil.example. *)
(* The host the browser connects to: the authority without its userinfo
   (everything up to its last '@') and its port. *)
let host_of url =
  let rest = match String.index_opt url ':' with Some i -> String.sub url (i + 3) (String.length url - i - 3) | None -> url in
  let stop = List.fold_left (fun n c -> match String.index_opt rest c with Some i -> min n i | None -> n) (String.length rest) [ '/'; '?'; '#' ] in
  let authority = String.sub rest 0 stop in
  let host = match String.rindex_opt authority '@' with Some i -> String.sub authority (i + 1) (String.length authority - i - 1) | None -> authority in
  match String.rindex_opt host ':' with Some i when not (String.contains host ']') || i > String.rindex host ']' -> String.sub host 0 i | _ -> host

let where_to ~label url =
  let bare u = List.fold_left (fun u p -> if String.starts_with ~prefix:p u then String.sub u (String.length p) (String.length u - String.length p) else u) u [ "https://"; "http://" ] in
  if String.equal (String.trim label) url || String.equal (bare (String.trim label)) (bare url) then []
  (* In an element of its own, isolated and left to right, so that nothing
     before it (a label's text) reorders it. *)
  else [ Dom.elt "bdi" ~a:[ Dom.class_ "link-host"; Dom.attr "dir" "ltr" ] [ Dom.line (" (" ^ host_of url ^ ")") ] ]

let external_link href children =
  Dom.elt "a" ~a:[ Dom.attr "href" href; Dom.attr "rel" "noopener noreferrer"; Dom.attr "target" "_blank" ] children

(* Plain text with bare URLs as links, and [text] for the rest. *)
let with_urls ~text s =
  (* Each plain segment escaped (Dom.people), after parsing, whatever
     [text] makes of it (it links task ids). *)
  let text x = text (Dom.people x) in
  let n = String.length s in
  let find_url from =
    let rec go i =
      if i >= n then None
      else if
        (String.length s - i >= 8 && String.sub s i 8 = "https://")
        || (String.length s - i >= 7 && String.sub s i 7 = "http://")
      then
        if i = 0 || not (match s.[i - 1] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false) then Some i
        else go (i + 1)
      else go (i + 1)
    in
    go from
  in
  let rec go acc from =
    match find_url from with
    | None -> List.rev (List.rev_append (text (String.sub s from (n - from))) acc)
    | Some i ->
        let j = ref i in
        while !j < n && not (match s.[!j] with ' ' | '\t' | '\n' | '<' | '>' | '"' -> true | _ -> false) do incr j done;
        (* Trailing punctuation belongs to the sentence. *)
        while !j > i && (match s.[!j - 1] with '.' | ',' | ';' | ':' | '!' | '?' | ')' | ']' | '\'' -> true | _ -> false) do
          decr j
        done;
        let url = String.sub s i (!j - i) in
        let before = text (String.sub s from (i - from)) in
        go (external_link url [ Dom.text url ] :: List.rev_append before acc) !j
  in
  if n = 0 then [] else go [] 0

(* The first index >= [from] where [delim] occurs in [s]. *)
let find s from delim =
  let n = String.length s and d = String.length delim in
  let rec go i = if i + d > n then None else if String.sub s i d = delim then Some i else go (i + 1) in
  go from

(* [find] for one text, in O(log n) a query: each delimiter's positions are
   listed once (O(n)), then searched. Otherwise every unmatched delimiter
   scanned to the end of the text, and a long entry of them (anyone who may
   post can write one) froze the task page for whoever opened it: quadratic
   (s958jbcb). *)
let finder s =
  let n = String.length s in
  let positions = Hashtbl.create 4 in
  let occurrences delim =
    match Hashtbl.find_opt positions delim with
    | Some a -> a
    | None ->
        let d = String.length delim in
        let l = ref [] in
        for i = n - d downto 0 do
          if String.unsafe_get s i = delim.[0] && String.sub s i d = delim then l := i :: !l
        done;
        let a = Array.of_list !l in
        Hashtbl.replace positions delim a;
        a
  in
  fun from delim ->
    let a = occurrences delim in
    (* The first position >= from. *)
    let rec search lo hi = if lo >= hi then lo else let mid = (lo + hi) / 2 in if a.(mid) < from then search (mid + 1) hi else search lo mid in
    let k = search 0 (Array.length a) in
    if k < Array.length a then Some a.(k) else None

let is_space c = c = ' ' || c = '\t' || c = '\n'

(* Where a bare URL starting at [i] ends (as [with_urls] reads it, before
   trailing punctuation), when one starts there. *)
let bare_url_end s i =
  let n = String.length s in
  let starts p = n - i >= String.length p && String.sub s i (String.length p) = p in
  if (starts "https://" || starts "http://")
     && (i = 0 || not (match s.[i - 1] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false))
  then begin
    let j = ref i in
    while !j < n && not (match s.[!j] with ' ' | '\t' | '\n' | '<' | '>' | '"' -> true | _ -> false) do incr j done;
    (* A run of * or _ at its very end closes emphasis around it: inside
       the URL they are its own, at its end they are markup. *)
    while !j > i && (match s.[!j - 1] with '*' | '_' -> true | _ -> false) do decr j done;
    Some !j
  end
  else None

let rec inline ~text s =
  let n = String.length s in
  let find_in = finder s in
  let find _ from delim = find_in from delim in
  let buf = Buffer.create n in
  let out = ref [] in
  let flush () =
    if Buffer.length buf > 0 then begin
      out := List.rev_append (with_urls ~text (Buffer.contents buf)) !out;
      Buffer.clear buf
    end
  in
  let emit node =
    flush ();
    out := node :: !out
  in
  let rec go i =
    if i >= n then ()
    else
      match s.[i] with
      (* A bare URL is taken whole: its _ and * are not emphasis
         (84jyqfmf §5). *)
      | 'h' when Option.is_some (bare_url_end s i) ->
          let j = Option.get (bare_url_end s i) in
          Buffer.add_string buf (String.sub s i (j - i));
          go j
      | '`' -> (
          match find s (i + 1) "`" with
          | Some j when j > i + 1 ->
              emit (Dom.elt "code" [ Dom.text (String.sub s (i + 1) (j - i - 1)) ]);
              go (j + 1)
          | _ ->
              Buffer.add_char buf '`';
              go (i + 1))
      | '*' when i + 1 < n && s.[i + 1] = '*' -> (
          match find s (i + 2) "**" with
          | Some j when j > i + 2 && not (is_space s.[i + 2]) ->
              emit (Dom.elt "strong" (inline_nodes ~text (String.sub s (i + 2) (j - i - 2))));
              go (j + 2)
          | _ ->
              Buffer.add_string buf "**";
              go (i + 2))
      | ('*' | '_') as c
        when i + 1 < n
             && (not (is_space s.[i + 1]))
             && (c = '*' || i = 0 || not (match s.[i - 1] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false))
        -> (
          match find s (i + 1) (String.make 1 c) with
          | Some j
            when j > i + 1
                 && (not (is_space s.[j - 1]))
                 && (c = '*' || j + 1 >= n || not (match s.[j + 1] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false))
            ->
              emit (Dom.elt "em" (inline_nodes ~text (String.sub s (i + 1) (j - i - 1))));
              go (j + 1)
          | _ ->
              Buffer.add_char buf c;
              go (i + 1))
      | '[' -> (
          match find s (i + 1) "](" with
          | Some j when (match find s i "\n" with Some k -> k > j | None -> true) -> (
              match find s (j + 2) ")" with
              | Some k ->
                  let label = String.sub s (i + 1) (j - i - 1) and url = String.sub s (j + 2) (k - j - 2) in
                  if safe_href url && not (String.exists is_space url) then begin
                    emit
                      (* A link's label is a one-line value (no override in it
                         reaches what follows). *)
                      (if String.starts_with ~prefix:"#" url then Dom.elt "a" ~a:[ Dom.attr "href" url ] [ Dom.line label ]
                       else external_link url (Dom.line label :: where_to ~label url));
                    go (k + 1)
                  end
                  else begin
                    Buffer.add_char buf '[';
                    go (i + 1)
                  end
              | None ->
                  Buffer.add_char buf '[';
                  go (i + 1))
          | _ ->
              Buffer.add_char buf '[';
              go (i + 1))
      | '\n' ->
          emit (Dom.elt "br" []);
          go (i + 1)
      | c ->
          Buffer.add_char buf c;
          go (i + 1)
  in
  go 0;
  flush ();
  List.rev !out

and inline_nodes ~text s = inline ~text s

(* ---------- Blocks ---------- *)

type block =
  | Para of string list
  | Heading of int * string
  | Code of string list
  | List of bool * string list list  (** ordered?, items (their lines) *)
  | Quote of string list
  | Table of [ `Left | `Center | `Right | `None ] list * string list * string list list
      (** alignments, header cells, body rows *)

let leading_spaces l =
  let n = String.length l in
  let rec go i = if i < n && l.[i] = ' ' then go (i + 1) else i in
  go 0

let trim_left l = String.sub l (leading_spaces l) (String.length l - leading_spaces l)
let is_blank l = String.trim l = ""

(* A list item's marker: Some (ordered, rest of the line). *)
let item l =
  let t = trim_left l in
  let n = String.length t in
  if n >= 2 && (t.[0] = '-' || t.[0] = '*' || t.[0] = '+') && t.[1] = ' ' then Some (false, String.sub t 2 (n - 2))
  else
    let rec digits i = if i < n && t.[i] >= '0' && t.[i] <= '9' then digits (i + 1) else i in
    let d = digits 0 in
    if d > 0 && d < 4 && d + 1 < n && (t.[d] = '.' || t.[d] = ')') && t.[d + 1] = ' ' then
      Some (true, String.sub t (d + 2) (n - d - 2))
    else None

let heading l =
  let n = String.length l in
  let rec hashes i = if i < n && l.[i] = '#' then hashes (i + 1) else i in
  let h = hashes 0 in
  if h >= 1 && h <= 6 && h < n && l.[h] = ' ' then Some (h, String.trim (String.sub l h (n - h))) else None

let is_fence l = String.starts_with ~prefix:"```" (trim_left l)

let quote_line l =
  let t = trim_left l in
  if String.starts_with ~prefix:">" t then
    Some (String.sub t 1 (String.length t - 1) |> fun s -> if String.starts_with ~prefix:" " s then String.sub s 1 (String.length s - 1) else s)
  else None

(* A table row's cells: outer pipes dropped, split on pipes that are
   neither escaped (\|) nor inside `code`. *)
let cells l =
  let t = String.trim l in
  if not (String.contains t '|') then None
  else
    let b = Buffer.create 32 and out = ref [] and code = ref false in
    let n = String.length t in
    let i = ref 0 in
    while !i < n do
      (match t.[!i] with
      | '\\' when !i + 1 < n && t.[!i + 1] = '|' ->
          Buffer.add_char b '|';
          incr i
      | '`' ->
          code := not !code;
          Buffer.add_char b '`'
      | '|' when not !code ->
          out := String.trim (Buffer.contents b) :: !out;
          Buffer.clear b
      | c -> Buffer.add_char b c);
      incr i
    done;
    out := String.trim (Buffer.contents b) :: !out;
    let l = List.rev !out in
    (* A leading or trailing pipe leaves an empty cell at that end. *)
    let l = match l with "" :: rest when String.starts_with ~prefix:"|" t -> rest | l -> l in
    let l = match List.rev l with "" :: rest when String.ends_with ~suffix:"|" t -> List.rev rest | _ -> l in
    Some l

(* The delimiter row under a table's header: its columns' alignments. *)
let delimiter l =
  match cells l with
  | Some cs when cs <> [] ->
      let align c =
        let n = String.length c in
        if n = 0 then None
        else
          let left = c.[0] = ':' and right = c.[n - 1] = ':' in
          let body = String.sub c (if left then 1 else 0) (n - (if left then 1 else 0) - if right && n > 1 then 1 else 0) in
          if body <> "" && String.for_all (( = ) '-') body then
            Some (match (left, right) with true, true -> `Center | true, false -> `Left | false, true -> `Right | _ -> `None)
          else None
      in
      let aligns = List.map align cs in
      if List.for_all Option.is_some aligns then Some (List.map Option.get aligns) else None
  | _ -> None

let table_start = function
  | h :: d :: _ -> (
      match (cells h, delimiter d) with Some hs, Some aligns -> List.length hs = List.length aligns | _ -> false)
  | _ -> false

let starts_block l = item l <> None || heading l <> None || is_fence l || quote_line l <> None

let rec blocks acc = function
  | [] -> List.rev acc
  | l :: rest when is_blank l -> blocks acc rest
  | l :: rest when is_fence l ->
      let rec code lines = function
        | [] -> (List.rev lines, [])
        | x :: xs when is_fence x -> (List.rev lines, xs)
        | x :: xs -> code (x :: lines) xs
      in
      let lines, rest = code [] rest in
      blocks (Code lines :: acc) rest
  | (h :: d :: rest) as lines when table_start lines ->
      let header = Option.get (cells h) and aligns = Option.get (delimiter d) in
      let width = List.length aligns in
      (* Body rows: as many cells as the header (missing ones empty, extra
         ones dropped). *)
      let fit row = List.filteri (fun i _ -> i < width) (row @ List.init (max 0 (width - List.length row)) (fun _ -> "")) in
      let rec take rows = function
        | x :: xs when (not (is_blank x)) && String.contains x '|' && not (starts_block x) -> (
            match cells x with Some cs -> take (fit cs :: rows) xs | None -> (List.rev rows, x :: xs))
        | xs -> (List.rev rows, xs)
      in
      let body, rest = take [] rest in
      blocks (Table (aligns, header, body) :: acc) rest
  | l :: rest when heading l <> None ->
      let h, t = Option.get (heading l) in
      blocks (Heading (h, t) :: acc) rest
  | l :: _ as lines when quote_line l <> None ->
      let rec take q = function
        | x :: xs when quote_line x <> None -> take (Option.get (quote_line x) :: q) xs
        | xs -> (List.rev q, xs)
      in
      let q, rest = take [] lines in
      blocks (Quote q :: acc) rest
  | l :: _ as lines when item l <> None ->
      let ordered, _ = Option.get (item l) in
      (* Items of the same kind; an indented line continues the item. *)
      let rec take items cur = function
        | x :: xs when (match item x with Some (o, _) -> o = ordered | None -> false) ->
            let _, t = Option.get (item x) in
            take (match cur with [] -> items | c -> List.rev c :: items) [ t ] xs
        | x :: xs when (not (is_blank x)) && cur <> [] && leading_spaces x >= 2 && item x = None ->
            take items (trim_left x :: cur) xs
        | x :: xs when (not (is_blank x)) && cur <> [] && leading_spaces x >= 2 ->
            (* A nested item: kept as a line of the current item. *)
            take items (trim_left x :: cur) xs
        | xs -> ((match cur with [] -> items | c -> List.rev c :: items) |> List.rev, xs)
      in
      let items, rest = take [] [] lines in
      blocks (List (ordered, items) :: acc) rest
  | lines ->
      let rec take p = function
        | x :: xs when (not (is_blank x)) && (p = [] || not (starts_block x || table_start (x :: xs))) -> take (x :: p) xs
        | xs -> (List.rev p, xs)
      in
      let p, rest = take [] lines in
      blocks (Para p :: acc) rest

(** [s] rendered, plain text segments going through [text]. *)
let render ~text s =
  let lines = String.split_on_char '\n' (String.concat "" (String.split_on_char '\r' s)) in
  let inl ls = inline ~text (String.concat "\n" ls) in
  List.map
    (function
      | Para ls -> Dom.elt "p" (inl ls)
      | Heading (h, t) -> Dom.elt (Printf.sprintf "h%d" (min 6 (h + 3))) ~a:[ Dom.class_ "md-h" ] (inl [ t ])
      | Code ls -> Dom.elt "pre" [ Dom.elt "code" [ Dom.text (String.concat "\n" ls) ] ]
      | Quote ls -> Dom.elt "blockquote" (inl ls)
      | List (ordered, items) ->
          Dom.elt (if ordered then "ol" else "ul") (List.map (fun it -> Dom.elt "li" (inl it)) items)
      | Table (aligns, header, body) ->
          let cell tag align c =
            let a = match align with `Left -> [ Dom.style "text-align" "left" ] | `Center -> [ Dom.style "text-align" "center" ] | `Right -> [ Dom.style "text-align" "right" ] | `None -> [] in
            Dom.elt tag ~a (inl [ c ])
          in
          let row tag cs = Dom.elt "tr" (List.map2 (cell tag) aligns cs) in
          Dom.div ~a:[ Dom.class_ "md-table" ]
            [
              Dom.elt "table"
                [ Dom.elt "thead" [ row "th" header ]; Dom.elt "tbody" (List.map (row "td") body) ];
            ])
    (blocks [] lines)
