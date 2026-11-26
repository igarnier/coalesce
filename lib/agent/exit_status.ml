(* How a sandbox's agent ended: one type for a record's exitStatus and an
   attach's exit frame. See exit_status.mli. *)

type t = Code of int | Signal of string | Unknown of string

let of_json = function
  | `Int n -> Some (Code n)
  | `Assoc [ ("exitCode", `Int n) ] -> Some (Code n)
  | `Assoc [ ("signal", `String s) ] -> Some (Signal s)
  | `Assoc [ ("signal", `Int n) ] -> Some (Signal (string_of_int n))
  | `Null -> None
  | j -> Some (Unknown (Yojson.Safe.to_string j))

let to_string = function
  | Code n -> Printf.sprintf "exit status %d" n
  | Signal s -> "signal " ^ s
  | Unknown s -> "exit status " ^ s

(* The signals' numbers on Linux, by name (with or without SIG). *)
let signals =
  [ ("HUP", 1); ("INT", 2); ("QUIT", 3); ("ILL", 4); ("TRAP", 5); ("ABRT", 6); ("BUS", 7); ("FPE", 8); ("KILL", 9);
    ("USR1", 10); ("SEGV", 11); ("USR2", 12); ("PIPE", 13); ("ALRM", 14); ("TERM", 15); ("XCPU", 24); ("XFSZ", 25) ]

let exit_code = function
  | Code n -> n
  | Signal s -> (
      let name = if String.starts_with ~prefix:"SIG" s then String.sub s 3 (String.length s - 3) else s in
      match (List.assoc_opt name signals, int_of_string_opt s) with
      | Some n, _ | None, Some n -> 128 + n
      | None, None -> 1)
  | Unknown _ -> 1
