(* See mentions.mli. *)

open Coalesce_core
module V1 = Coalesce_api.V1

(* A UTF-8 character's length at [i], and its UTF-16 units: 2 for one past
   the BMP (4 bytes), else 1; an invalid byte steps one, as one unit. *)
let step s i =
  let d = String.get_utf_8_uchar s i in
  if Uchar.utf_decode_is_valid d then
    let n = Uchar.utf_decode_length d in
    (n, if n = 4 then 2 else 1)
  else (1, 1)

let utf16_to_byte s u =
  let n = String.length s in
  let rec go i k = if i >= n || k >= u then i else let b, w = step s i in go (i + b) (k + w) in
  go 0 0

let byte_to_utf16 s b =
  let n = min b (String.length s) in
  let rec go i k = if i >= n then k else let d, w = step s i in go (i + d) (k + w) in
  go 0 0

type token = { start : int; caret : int; prefix : string }

let typing = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' -> true | _ -> false

(* A handle core reads as a mention wherever a token may stand, and that no
   text holds by chance. *)
let probe = Handle.of_string_exn "zq-mention-probe"

let replace ~text t with_ = String.sub text 0 t.start ^ with_ ^ String.sub text t.caret (String.length text - t.caret)

let token ~text ~caret =
  let caret = max 0 (min caret (String.length text)) in
  let rec back i = if i > 0 && typing text.[i - 1] then back (i - 1) else i in
  let i = back caret in
  if i = 0 || text.[i - 1] <> '@' then None
  else
    let t = { start = i - 1; caret; prefix = String.lowercase_ascii (String.sub text i (caret - i)) } in
    (* Core decides: a mention there, with the probe in the token's place. *)
    if Handle.Set.mem probe (Entry.mentions (replace ~text t ("@" ^ Handle.to_string probe ^ " "))) then Some t else None

let matches members ~prefix =
  List.filter (fun h -> String.starts_with ~prefix (Handle.to_string h)) members
  |> List.sort Handle.compare
  |> List.filteri (fun i _ -> i < 8)

let insert ~text t h =
  let ins = "@" ^ Handle.to_string h ^ " " in
  (replace ~text t ins, t.start + String.length ins)

type state = { caret : int; members : Handle.t list option; loading : bool }

let init = { caret = 0; members = None; loading = false }
let caret s = s.caret

let notified (members : V1.Member.t list) (principals : V1.Principal.t list) =
  List.filter_map
    (fun (m : V1.Member.t) ->
      let disabled = match List.find_opt (fun (p : V1.Principal.t) -> Handle.equal p.handle m.handle) principals with Some p -> p.disabled | None -> false in
      if V1.Member.works ~role:m.role ~disabled then Some m.handle else None)
    members
  |> List.sort Handle.compare

let typed s ~text ~caret_utf16 =
  let caret = utf16_to_byte text caret_utf16 in
  let s = { s with caret } in
  match (token ~text ~caret, s.members, s.loading) with
  | Some _, None, false -> ({ s with loading = true }, true)
  | _ -> (s, false)

let loaded s members = { s with members = Some members; loading = false }
let reset s = { s with caret = 0 }

let view s ~text ~pick =
  match (token ~text ~caret:s.caret, s.members) with
  | Some t, Some members -> (
      match matches members ~prefix:t.prefix with
      | [] -> Dom.text ""
      | l ->
          Dom.div
            ~a:[ Dom.class_ "mention-suggestions" ]
            (List.map
               (fun h ->
                 Dom.elt "button"
                   ~a:[ Dom.type_button; Dom.class_ "mention"; Dom.onclick (fun _ -> pick h) ]
                   [ Dom.text ("@" ^ Handle.to_string h) ])
               l))
  | _ -> Dom.text ""

(* A target without [selectionStart] (an input of another type, a DOM
   without it): the caret at the end of the text. *)
let decoder f =
  Dom.Decoder.(
    app
      (map (fun text caret -> Some (f text (match caret with Some c -> c | None -> byte_to_utf16 text (String.length text)))) (field "target.value" string))
      (try_ (field "target.selectionStart" int)))
