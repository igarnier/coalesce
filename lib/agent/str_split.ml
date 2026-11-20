(* Small string helpers for the agent host. *)

(** The text after the first line that is exactly "---", if any. *)
let after_rule s =
  let lines = String.split_on_char '\n' s in
  let rec go = function
    | [] -> None
    | l :: rest when String.trim l = "---" -> Some (String.trim (String.concat "\n" rest))
    | _ :: rest -> go rest
  in
  go lines

(** Replace every occurrence of [sub] (non-empty) in [s] by [by]. *)
let replace_all s ~sub ~by =
  let b = Buffer.create (String.length s) in
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i > n - m then Buffer.add_string b (String.sub s i (n - i))
    else if String.sub s i m = sub then (Buffer.add_string b by; go (i + m))
    else (Buffer.add_char b s.[i]; go (i + 1))
  in
  if m = 0 then s else (go 0; Buffer.contents b)

(** [text] with the variant [keep] of each <!-- local --> / <!-- sandbox -->
    ... <!-- end --> block kept, the other dropped (markers removed). *)
let variant ~keep text =
  let lines = String.split_on_char '\n' text in
  let rec go acc mode = function
    | [] -> List.rev acc
    | l :: rest -> (
        match String.trim l with
        | "<!-- local -->" -> go acc (Some "local") rest
        | "<!-- sandbox -->" -> go acc (Some "sandbox") rest
        | "<!-- end -->" -> go acc None rest
        | _ -> (
            match mode with
            | Some m when m <> keep -> go acc mode rest
            | _ -> go (l :: acc) mode rest))
  in
  String.concat "\n" (go [] None lines)
