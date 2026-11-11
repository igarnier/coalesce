(* Decoding TOML tables into store records, with precise error messages.
   Unknown keys are errors: they are most likely typos in a hand edit. *)

open Coalesce_core

exception Error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

let type_name : Otoml.t -> string = function
  | TomlString _ -> "a string"
  | TomlInteger _ -> "an integer"
  | TomlFloat _ -> "a float"
  | TomlBoolean _ -> "a boolean"
  | TomlOffsetDateTime _ -> "a date-time"
  | TomlLocalDateTime _ -> "a local date-time"
  | TomlLocalDate _ -> "a date"
  | TomlLocalTime _ -> "a time"
  | TomlArray _ -> "an array"
  | TomlTable _ | TomlInlineTable _ -> "a table"
  | TomlTableArray _ -> "an array of tables"

let parse src =
  match Otoml.Parser.from_string_result src with
  | Ok (TomlTable kvs) -> kvs
  | Ok _ -> fail "front matter must be a TOML table"
  | Error msg -> fail "invalid TOML: %s" (String.trim msg)

(* A table being decoded: lookups mark keys as used; [finish] rejects the
   rest. *)
type table = { what : string; kvs : (string * Otoml.t) list; mutable used : string list }

let table what kvs = { what; kvs; used = [] }

let find t k =
  t.used <- k :: t.used;
  List.assoc_opt k t.kvs

let finish t =
  List.iter
    (fun (k, _) -> if not (List.mem k t.used) then fail "%s: unknown key %S" t.what k)
    t.kvs

let check k = function Ok x -> x | Error msg -> fail "%s: %s" k msg

let string_value k : Otoml.t -> string = function
  | TomlString s -> s
  | v -> fail "%s must be a string, not %s" k (type_name v)

let opt t k f = Option.map (f k) (find t k)

let req t k f =
  match find t k with Some v -> f k v | None -> fail "%s: missing required key %S" t.what k

let string t k = req t k string_value
let string_opt t k = opt t k string_value

let list t k f =
  match find t k with
  | None -> []
  | Some (TomlArray l) -> List.map (f k) l
  | Some v -> fail "%s must be an array, not %s" k (type_name v)

let task_id k v = check k (Id.of_string (string_value k v))
let handle k v = check k (Handle.of_string (string_value k v))

(* Accept any TOML representation of a UTC instant at second precision, and
   normalize it: "2026-11-11T15:37:00Z", "2026-11-11 15:37:00z", or a string.
   Offsets other than Z are rejected rather than converted. *)
let timestamp k (v : Otoml.t) =
  let s =
    match v with
    | TomlOffsetDateTime s | TomlString s -> s
    | v -> fail "%s must be a date-time, not %s" k (type_name v)
  in
  let s = String.mapi (fun i c -> if i = 10 && (c = ' ' || c = 't') then 'T' else c) s in
  let s =
    if String.length s > 0 && s.[String.length s - 1] = 'z' then
      String.sub s 0 (String.length s - 1) ^ "Z"
    else s
  in
  (* Drop fractional seconds. *)
  let s =
    if String.length s > 20 && s.[19] = '.' && s.[String.length s - 1] = 'Z' then
      String.sub s 0 19 ^ "Z"
    else s
  in
  match Timestamp.of_string s with
  | Ok t -> t
  | Error _ -> fail "%s: expected a UTC date-time like 2026-11-11T15:37:00Z, got %S" k s

let date k (v : Otoml.t) =
  match v with
  | TomlLocalDate s | TomlString s -> check k (Date.of_string s)
  | v -> fail "%s must be a date, not %s" k (type_name v)

let sub_table k (v : Otoml.t) =
  match v with
  | TomlTable kvs | TomlInlineTable kvs -> kvs
  | v -> fail "%s must be a table, not %s" k (type_name v)

let table_list t k =
  match find t k with
  | None -> []
  | Some (TomlTableArray l) | Some (TomlArray l) -> List.map (sub_table k) l
  | Some v -> fail "%s must be an array of tables, not %s" k (type_name v)
