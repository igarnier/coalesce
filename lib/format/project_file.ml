(* coalesce.toml at the store root (SPEC §7). *)

let format_version = 1

type t = { id : string; name : string }

(* Project ids follow the same rule as handles: [a-z][a-z0-9-]{1,31}. *)
let valid_id s = Result.is_ok (Coalesce_core.Handle.of_string s)

let print p =
  let open Toml_out in
  let b = create () in
  raw b "format_version" (string_of_int format_version);
  str b "id" p.id;
  str b "name" p.name;
  contents b

let parse src =
  let open Toml_in in
  match
    let t = table "coalesce.toml" (parse src) in
    let version =
      req t "format_version" (fun k -> function
        | TomlInteger n -> n
        | v -> fail "%s must be an integer, not %s" k (type_name v))
    in
    if version <> format_version then
      fail "unsupported format_version %d (this version of coalesce reads %d)" version
        format_version;
    let id = string t "id" in
    if not (valid_id id) then fail "id: invalid project id %S" id;
    let name = string t "name" in
    finish t;
    { id; name }
  with
  | p -> Ok p
  | exception Toml_in.Error e -> Error e
