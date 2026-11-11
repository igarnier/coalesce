(* Canonical TOML printing (SPEC §7): fixed key order, sets sorted, one array
   element per line, LF line endings. Only the shapes the store uses. *)

let hex4 c = Printf.sprintf "\\u%04X" (Char.code c)

(* Escape for a basic string. In multi-line mode, newlines and tabs stay
   literal. *)
let escape ~multiline s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' when multiline -> Buffer.add_char b '\n'
      | '\t' when multiline -> Buffer.add_char b '\t'
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | '\b' -> Buffer.add_string b "\\b"
      | '\012' -> Buffer.add_string b "\\f"
      | c when Char.code c < 0x20 || Char.code c = 0x7f -> Buffer.add_string b (hex4 c)
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

(* Multi-line strings are printed as such for readability, unless a line
   would read as the front-matter delimiter. *)
let string s =
  let lines = String.split_on_char '\n' s in
  if List.length lines > 1 && not (List.exists (fun l -> String.trim l = "+++") lines) then
    "\"\"\"\n" ^ escape ~multiline:true s ^ "\"\"\""
  else "\"" ^ escape ~multiline:false s ^ "\""

let is_bare_key_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
  | _ -> false

let key k = if k <> "" && String.for_all is_bare_key_char k then k else string k

type t = Buffer.t

let create () = Buffer.create 512
let contents = Buffer.contents
let raw b k v = Printf.bprintf b "%s = %s\n" (key k) v
let str b k v = raw b k (string v)
let str_opt b k = Option.iter (str b k)

let str_list b k = function
  | [] -> ()
  | l ->
      Printf.bprintf b "%s = [\n" (key k);
      List.iter (fun v -> Printf.bprintf b "  %s,\n" (string v)) l;
      Buffer.add_string b "]\n"

let section b name = Printf.bprintf b "\n[%s]\n" name
let array_section b name = Printf.bprintf b "\n[[%s]]\n" name
