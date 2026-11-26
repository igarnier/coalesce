(** Log entries (SPEC §5.1). *)

type kind = Note | Decision | Handoff | Message | Question

let kind_to_string = function
  | Note -> "note"
  | Decision -> "decision"
  | Handoff -> "handoff"
  | Message -> "message"
  | Question -> "question"

let kind_of_string = function
  | "note" -> Ok Note
  | "decision" -> Ok Decision
  | "handoff" -> Ok Handoff
  | "message" -> Ok Message
  | "question" -> Ok Question
  | s -> Error (Printf.sprintf "invalid entry kind %S" s)

type target = Task of Id.t | Project

type t = {
  author : Handle.t;
  at : Timestamp.t;
  kind : kind;
  body : string;
  choices : string list;  (** a question's suggested answers (SPEC §5.1); [] otherwise *)
  resolves : bool;  (** closes the task's open question (SPEC §5.1) *)
  via_host : bool;
      (** written by the agent host as itself (its own client), not by its
          agent through the tools it serves (SPEC §5.1): set only by the
          server, from the host's marked write *)
}

let max_choices = 10
let max_choice_length = 100

(** A question may suggest up to [max_choices] distinct answers, each one
    non-empty line; other kinds none. *)
let check_choices kind choices =
  match (kind, choices) with
  | _, [] -> Ok ()
  | Question, l when List.length l > max_choices -> Error (Printf.sprintf "at most %d choices" max_choices)
  | Question, l ->
      if List.exists (fun c -> String.trim c = "" || String.contains c '\n' || String.length c > max_choice_length) l then
        Error (Printf.sprintf "each choice must be one non-empty line of at most %d bytes" max_choice_length)
      else if List.length (List.sort_uniq compare l) <> List.length l then Error "choices must be distinct"
      else Ok ()
  | _, _ :: _ -> Error "only questions have choices"

(* Characters that, right before '@', mean this is not a mention (e-mail
   addresses, paths, package names). *)
let is_word_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' | '-' | '@' | '/' -> true
  | _ -> false

(* The leading spaces of [l] (a tab counts as four). *)
let indent l =
  let n = String.length l in
  let rec go i w = if i < n && l.[i] = ' ' then go (i + 1) (w + 1) else if i < n && l.[i] = '\t' then go (i + 1) (w + 4) else w in
  go 0 0

(* A fence line (``` or ~~~, at most three spaces in): its character and
   length. *)
let fence l =
  if indent l > 3 then None
  else
    let t = String.trim l in
    let n = String.length t in
    if n >= 3 && (t.[0] = '`' || t.[0] = '~') then (
      let c = t.[0] in
      let k = ref 0 in
      while !k < n && t.[!k] = c do incr k done;
      if !k >= 3 && not (c = '`' && String.contains (String.sub t !k (n - !k)) '`') then Some (c, !k) else None)
    else None

(* Mentions in a paragraph's text, outside code spans: a run of n backticks
   opens a span closed by the next run of exactly n (CommonMark); an
   unmatched run is literal. *)
let line_mentions l acc =
  let n = String.length l in
  let run i = let j = ref i in while !j < n && l.[!j] = '`' do incr j done; !j - i in
  (* The end of the span opened by a run of [k] at [i], if it closes. *)
  let rec close i k =
    if i >= n then None
    else if l.[i] = '`' then
      let r = run i in
      if r = k then Some (i + r) else close (i + r) k
    else close (i + 1) k
  in
  let rec scan i acc =
    if i >= n then acc
    else
      match l.[i] with
      | '`' -> (
          let k = run i in
          match close (i + k) k with Some j -> scan j acc | None -> scan (i + k) acc)
      | '@' when i = 0 || not (is_word_char l.[i - 1]) ->
          let j = ref (i + 1) in
          while !j < n && Handle.is_handle_char l.[!j] do incr j done;
          (* A trailing '-' is punctuation, not part of the handle. *)
          let k = ref !j in
          while !k > i + 1 && l.[!k - 1] = '-' do decr k done;
          let acc =
            match Handle.of_string (String.sub l (i + 1) (!k - i - 1)) with
            | Ok h when !j >= n || l.[!j] <> '/' -> Handle.Set.add h acc
            | _ -> acc
          in
          scan !j acc
      | _ -> scan (i + 1) acc
  in
  scan 0 acc

(* A ceiling only, for anything that makes an entry: the server's own
   bound, a setting within it, is applied where it writes (Sizes.body,
   vebfwbj9). *)
let max_body = 96 * 1024

let make ~author ~at ~kind ?(choices = []) ?(resolves = false) ?(via_host = false) body =
  let body = Text.normalize_body body in
  if body = "" then Error "empty entry"
  else if String.length body > max_body then Error "the entry: longer than 96 KiB (put longer text in an artifact)"
  else if not (Text.is_valid_utf8 body && List.for_all Text.is_valid_utf8 choices) then Error "the entry is not valid UTF-8"
  else
    match check_choices kind choices with
    | Error e -> Error e
    | Ok () -> Ok { author; at; kind; body; choices; resolves; via_host }

let stored ?(via_host = false) ~author ~at ~kind ~choices ~resolves body =
  { author; at; kind; body = Text.normalize_body body; choices; resolves; via_host }

let author_shown e = Handle.to_string e.author ^ if e.via_host then " (its agent host)" else ""

(** Handles mentioned as [@handle] in a markdown body, outside code: code
    spans (backtick runs), fenced code blocks (``` or ~~~) and indented
    code blocks (four spaces, not continuing a paragraph). Code spans
    may cross the lines of a paragraph. *)
let mentions body =
  (* [para]: the lines of the paragraph being read, latest first; code
     spans may cross its lines. *)
  let flush para acc = if para = [] then acc else line_mentions (String.concat "\n" (List.rev para)) acc in
  let rec go lines ~fenced ~para acc =
    match lines with
    | [] -> flush para acc
    | l :: rest -> (
        match fenced with
        | Some (c, k) ->
            let closes = match fence l with Some (c', k') -> c' = c && k' >= k && String.trim l = String.make k' c | None -> false in
            go rest ~fenced:(if closes then None else fenced) ~para:[] acc
        | None ->
            if String.trim l = "" then go rest ~fenced:None ~para:[] (flush para acc)
            else if para = [] && indent l >= 4 then go rest ~fenced:None ~para:[] acc
            else (
              match fence l with
              | Some f -> go rest ~fenced:(Some f) ~para:[] (flush para acc)
              | None -> go rest ~fenced:None ~para:(l :: para) acc))
  in
  go (String.split_on_char '\n' body) ~fenced:None ~para:[] Handle.Set.empty

(* ---------- An entry's key in its log ---------- *)

module Key = struct
  (* "<time>-<suffix>": the entry file's name without ".md" (SPEC §7),
     e.g. "20261111T153700Z-4k2q". *)
  type t = string

  let alphabet = Id.alphabet
  let suffix_length = 4

  let valid s =
    String.length s = 16 + 1 + suffix_length
    && s.[8] = 'T' && s.[15] = 'Z' && s.[16] = '-'
    && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub s 0 8)
    && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub s 9 6)
    && String.for_all (String.contains alphabet) (String.sub s 17 suffix_length)

  let of_string s = if valid s then Ok s else Error (Printf.sprintf "%S is not an entry key (<time>-<suffix>)" s)
  let to_string k = k
  let equal = String.equal
  let compare = String.compare

  let of_filename f =
    if String.ends_with ~suffix:".md" f then Result.to_option (of_string (String.sub f 0 (String.length f - 3))) else None

  let filename k = k ^ ".md"

  let space = 32 * 32 * 32 * 32
  let decode_suffix s = String.fold_left (fun acc c -> (acc * 32) + Option.get (String.index_opt alphabet c)) 0 s
  let encode_suffix v = String.init suffix_length (fun i -> alphabet.[(v lsr (5 * (suffix_length - 1 - i))) land 31])

  (* "2026-11-11T15:37:00Z" -> "20261111T153700Z" *)
  let compact ts = String.to_seq (Timestamp.to_string ts) |> Seq.filter (fun c -> c <> '-' && c <> ':') |> String.of_seq
  let at_matches k at = String.equal (String.sub k 0 16) (compact at)

  (* Keys sort in posting order: greater than the suffix of any key of the
     same second already there; otherwise random, so that entries made on
     different branches do not collide. *)
  let fresh ~existing ~at rs =
    let ts = compact at in
    let same_second = List.filter (fun k -> String.starts_with ~prefix:(ts ^ "-") k) existing in
    let v =
      match List.map (fun k -> decode_suffix (String.sub k 17 suffix_length)) same_second with
      | [] -> Random.State.int rs (32 * 32 * 32)
      | vs -> List.fold_left max 0 vs + 1 + Random.State.int rs (32 * 32)
    in
    if v >= space then failwith "too many entries in the same second";
    ts ^ "-" ^ encode_suffix v
end

type logged = { key : Key.t; entry : t }
