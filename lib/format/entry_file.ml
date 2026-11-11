(* .../entries/<ts>-<rand>.md (SPEC §5.1, §7). *)

open Coalesce_core

let print (e : Entry.t) =
  let open Toml_out in
  let b = create () in
  str b "author" (Handle.to_string e.author);
  raw b "at" (Timestamp.to_string e.at);
  str b "kind" (Entry.kind_to_string e.kind);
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
        finish t;
        { Entry.author; at; kind; body = Text.normalize_body body }
      with
      | e -> Ok e
      | exception Toml_in.Error e -> Error e)

(* "2026-11-11T15:37:00Z" -> "20261111T153700Z" *)
let compact ts =
  String.to_seq (Timestamp.to_string ts)
  |> Seq.filter (fun c -> c <> '-' && c <> ':')
  |> String.of_seq

let rand_length = 4

(** File name for an entry. [rand] disambiguates entries posted in the same
    second; filenames sort chronologically. *)
let filename (e : Entry.t) (rs : Random.State.t) =
  let alphabet = "0123456789abcdefghjkmnpqrstvwxyz" in
  let rand = String.init rand_length (fun _ -> alphabet.[Random.State.int rs 32]) in
  Printf.sprintf "%s-%s.md" (compact e.at) rand

let is_filename s =
  String.length s = 16 + 1 + rand_length + 3
  && String.ends_with ~suffix:".md" s
  && s.[8] = 'T' && s.[15] = 'Z' && s.[16] = '-'
