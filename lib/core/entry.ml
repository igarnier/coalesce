(** Log entries (SPEC §5.1). *)

type kind = Note | Decision | Handoff | Message | Question

let kind_to_string = function
  | Note -> "note"
  | Decision -> "decision"
  | Handoff -> "handoff"
  | Message -> "message"
  | Question -> "question"

let kind_of_string = function
  | "note" -> Ok Note
  | "decision" -> Ok Decision
  | "handoff" -> Ok Handoff
  | "message" -> Ok Message
  | "question" -> Ok Question
  | s -> Error (Printf.sprintf "invalid entry kind %S" s)

type target = Task of Id.t | Project

type t = {
  author : Handle.t;
  at : Timestamp.t;
  kind : kind;
  body : string;
  choices : string list;  (** a question's suggested answers (SPEC §5.1); [] otherwise *)
  resolves : bool;  (** closes the task's open question (SPEC §5.1) *)
}

let max_choices = 10
let max_choice_length = 100

(** A question may suggest up to [max_choices] distinct answers, each one
    non-empty line; other kinds none. *)
let check_choices kind choices =
  match (kind, choices) with
  | _, [] -> Ok ()
  | Question, l when List.length l > max_choices -> Error (Printf.sprintf "at most %d choices" max_choices)
  | Question, l ->
      if List.exists (fun c -> String.trim c = "" || String.contains c '\n' || String.length c > max_choice_length) l then
        Error (Printf.sprintf "each choice must be one non-empty line of at most %d bytes" max_choice_length)
      else if List.length (List.sort_uniq compare l) <> List.length l then Error "choices must be distinct"
      else Ok ()
  | _, _ :: _ -> Error "only questions have choices"

(* Characters that, right before '@', mean this is not a mention (e-mail
   addresses, paths, package names). *)
let is_word_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' | '-' | '@' | '/' -> true
  | _ -> false

(** Handles mentioned as [@handle] in a markdown body, outside code spans and
    code blocks (backtick-delimited). *)
let mentions body =
  let n = String.length body in
  let rec scan i in_code acc =
    if i >= n then acc
    else
      match body.[i] with
      | '`' -> scan (i + 1) (not in_code) acc
      | '@' when (not in_code) && (i = 0 || not (is_word_char body.[i - 1])) ->
          let j = ref (i + 1) in
          while !j < n && Handle.is_handle_char body.[!j] do incr j done;
          (* A trailing '-' is punctuation, not part of the handle. *)
          let k = ref !j in
          while !k > i + 1 && body.[!k - 1] = '-' do decr k done;
          let acc =
            match Handle.of_string (String.sub body (i + 1) (!k - i - 1)) with
            | Ok h when !j >= n || body.[!j] <> '/' -> Handle.Set.add h acc
            | _ -> acc
          in
          scan !j in_code acc
      | _ -> scan (i + 1) in_code acc
  in
  scan 0 false Handle.Set.empty
