(* JSON helpers: building objects with optional fields, and decoding with
   precise error messages. Unknown fields are ignored when decoding (SPEC
   §9.2: clients must ignore unknown fields). *)

open Coalesce_core

type t = Yojson.Safe.t

exception Error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

(* ---------- Encoding ---------- *)

let obj fields : t = `Assoc (List.filter_map Fun.id fields)
let ( @: ) k v = Some (k, v)
let opt k f = function None -> None | Some x -> Some (k, f x)
let nonempty k f = function [] -> None | l -> Some (k, `List (List.map f l))
let string s : t = `String s
let bool b : t = `Bool b
let int n : t = `Int n
let list f l : t = `List (List.map f l)
let id i = string (Id.to_string i)
let handle h = string (Handle.to_string h)
let timestamp ts = string (Timestamp.to_string ts)
let date d = string (Date.to_string d)
let ids s = list id (Id.Set.elements s)
let to_string (j : t) = Yojson.Safe.to_string j
let to_pretty_string (j : t) = Yojson.Safe.pretty_to_string j

(* ---------- Decoding ---------- *)

let assoc what : t -> (string * t) list = function
  | `Assoc l -> l
  | _ -> fail "%s: expected an object" what

(** Field presence, distinguishing absent from null (for patches). *)
let presence k (j : t) =
  match List.assoc_opt k (assoc "value" j) with
  | None -> `Absent
  | Some `Null -> `Null
  | Some v -> `Value v

let member k j = match presence k j with `Value v -> Some v | `Absent | `Null -> None
let field k = function `Assoc l -> List.assoc_opt k l | _ -> None

let in_field k f v = try f v with Error e -> fail "%s: %s" k e

let req k f j =
  match member k j with Some v -> in_field k f v | None -> fail "missing field %S" k

let opt_field k f j = Option.map (in_field k f) (member k j)
let default k f d j = Option.value (opt_field k f j) ~default:d

let get_string : t -> string = function `String s -> s | _ -> fail "expected a string"
let get_bool : t -> bool = function `Bool b -> b | _ -> fail "expected a boolean"
let get_int : t -> int = function `Int n -> n | _ -> fail "expected an integer"

let get_list f : t -> 'a list = function
  | `List l -> List.mapi (fun i v -> in_field (Printf.sprintf "[%d]" i) f v) l
  | _ -> fail "expected an array"

let of_result = function Ok x -> x | Error e -> raise (Error e)
let get_id j = of_result (Id.of_string (get_string j))
let get_handle j = of_result (Handle.of_string (get_string j))
let get_timestamp j = of_result (Timestamp.of_string (get_string j))
let get_date j = of_result (Date.of_string (get_string j))
let list_field k f j = default k (get_list f) [] j

(** Run a decoder on a JSON string. *)
let decode f s =
  match f (Yojson.Safe.from_string s) with
  | x -> Ok x
  | exception Error e -> Error e
  | exception Yojson.Json_error e -> Error ("invalid JSON: " ^ e)

let decode_json f j = match f j with x -> Ok x | exception Error e -> Error e
