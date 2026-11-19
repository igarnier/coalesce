(* .../entries/<ts>-<rand>.md (SPEC §5.1, §7). *)

open Coalesce_core

let print (e : Entry.t) =
  let open Toml_out in
  let b = create () in
  str b "author" (Handle.to_string e.author);
  raw b "at" (Timestamp.to_string e.at);
  str b "kind" (Entry.kind_to_string e.kind);
  str_list b "choices" e.choices;
  if e.resolves then raw b "resolves" "true";
  Front_matter.join ~toml:(contents b) ~body:e.body

let parse src =
  match Front_matter.split src with
  | Error e -> Error e
  | Ok (toml, body) -> (
      let open Toml_in in
      match
        let t = table "entry" (parse toml) in
        let author = req t "author" handle in
        let at = req t "at" timestamp in
        let kind = req t "kind" (fun k v -> check k (Entry.kind_of_string (string_value k v))) in
        let choices = list t "choices" string_value in
        let resolves =
          Option.value ~default:false
            (opt t "resolves" (fun k -> function Otoml.TomlBoolean b -> b | _ -> Toml_in.fail "%s: expected a boolean" k))
        in
        finish t;
        { Entry.author; at; kind; body = Text.normalize_body body; choices; resolves }
      with
      | e -> Ok e
      | exception Toml_in.Error e -> Error e)

(* "2026-11-11T15:37:00Z" -> "20261111T153700Z" *)
let compact ts =
  String.to_seq (Timestamp.to_string ts)
  |> Seq.filter (fun c -> c <> '-' && c <> ':')
  |> String.of_seq

let rand_length = 4
let alphabet = "0123456789abcdefghjkmnpqrstvwxyz"
let space = 32 * 32 * 32 * 32

let decode_suffix s =
  String.fold_left (fun acc c -> (acc * 32) + Option.get (String.index_opt alphabet c)) 0 s

let encode_suffix v =
  String.init rand_length (fun i -> alphabet.[(v lsr (5 * (rand_length - 1 - i))) land 31])

(** The suffix of an entry file name. *)
let suffix name = String.sub name 17 rand_length

let is_filename s =
  String.length s = 16 + 1 + rand_length + 3
  && String.ends_with ~suffix:".md" s
  && s.[8] = 'T' && s.[15] = 'Z' && s.[16] = '-'
  && String.for_all (String.contains alphabet) (suffix s)

(** File name for an entry: [<ts>-<suffix>.md]. Filenames must sort in
    posting order (SPEC §5.1), so [existing] (the names already in the
    entries directory) constrains the suffix to be greater than the
    suffixes of entries from the same second. It is otherwise random, so
    that entries created on different branches do not collide. *)
let filename ?(existing = []) (e : Entry.t) (rs : Random.State.t) =
  let ts = compact e.at in
  let same_second =
    List.filter (fun n -> is_filename n && String.starts_with ~prefix:(ts ^ "-") n) existing
  in
  let v =
    match List.map (fun n -> decode_suffix (suffix n)) same_second with
    | [] -> Random.State.int rs (32 * 32 * 32)
    | vs -> List.fold_left max 0 vs + 1 + Random.State.int rs (32 * 32)
  in
  if v >= space then failwith "too many entries in the same second";
  Printf.sprintf "%s-%s.md" ts (encode_suffix v)


