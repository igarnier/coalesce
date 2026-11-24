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
  if e.via_host then raw b "via_host" "true";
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
        let flag key =
          Option.value ~default:false
            (opt t key (fun k -> function Otoml.TomlBoolean b -> b | _ -> Toml_in.fail "%s: expected a boolean" k))
        in
        let resolves = flag "resolves" and via_host = flag "via_host" in
        finish t;
        Entry.stored ~via_host ~author ~at ~kind ~choices ~resolves body
      with
      | e -> Ok e
      | exception Toml_in.Error e -> Error e)

