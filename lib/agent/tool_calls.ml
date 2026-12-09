type json = Yojson.Safe.t

type what =
  | Command of string
  | Title of string
  | Input of { title : string option; input : string }
  | Input_too_long of { title : string }
  | Too_long of { call : string }
  | Not_said of { call : string }

let brief = function
  | Command s | Title s | Input { title = Some s; _ } | Input { title = None; input = s } -> s
  | Input_too_long { title } -> title ^ " (its input too long to show)"
  | Too_long { call } -> "too long to show (tool call " ^ call ^ ")"
  | Not_said { call } -> "not said (tool call " ^ call ^ ")"

let max_calls = 64
let max_text = 16 * 1024
let max_id = 256

type title = No_title | Titled of string | Title_too_long

(* The input as one value, the command derived from it: an update's new input
   never leaves the old one's command. *)
type input = No_input | Command_in of string | Json of string | Too_long_in of { command : bool }

type start = { kind : string option; tool_name : string option; effect_kind : string option }

(* [start]: as its [tool_call] said it, while nothing has changed it since;
   none for a call an update started. *)
type call = { title : title; input : input; start : start option }

(* By session and id, the latest news first. *)
type t = { mutable calls : ((string * string) * call) list }

let create () = { calls = [] }

(* [null] is none, and so is any field of what is not an object: the agent's
   messages are read as they come. *)
let member k j = match Coalesce_api.J.field k j with Some `Null -> None | v -> v
let text k j = match member k j with Some (`String s) when String.trim s <> "" -> Some s | _ -> None

let title_of j =
  match text "title" j with None -> No_title | Some s when String.length s > max_text -> Title_too_long | Some s -> Titled s

let input_of = function
  | `Null | `Assoc [] -> No_input
  | j -> (
      let command = text "command" j in
      let shown = match command with Some c -> c | None -> Yojson.Safe.pretty_to_string j in
      if String.length shown > max_text then Too_long_in { command = command <> None }
      else match command with Some c -> Command_in c | None -> Json shown)

let nothing = { title = No_title; input = No_input; start = None }

(* A value of the start: whole, or none if longer than any of ours. *)
let short = function Some s when String.length s <= max_id -> Some s | _ -> None
let meta k u = short (Option.bind (member "_meta" u) (text k))
let start_of u = { kind = short (text "kind" u); tool_name = meta "tool_name" u; effect_kind = meta "effect_kind" u }

(* The start, unless [u] gives one of its fields another value: a field [u]
   does not have changes nothing. *)
let still start u =
  match start with
  | None -> None
  | Some s ->
      let m = Option.value (member "_meta" u) ~default:`Null in
      let n = start_of u in
      if
        (member "kind" u <> None && n.kind <> s.kind)
        || (member "tool_name" m <> None && n.tool_name <> s.tool_name)
        || (member "effect_kind" m <> None && n.effect_kind <> s.effect_kind)
      then None
      else Some s

(* [u]'s fields over [before]'s. *)
let merge before u =
  {
    title = (if member "title" u = None then before.title else title_of u);
    input = (match member "rawInput" u with None -> before.input | Some j -> input_of j);
    start = still before.start u;
  }

let note t ~session u =
  let kind = text "sessionUpdate" u in
  match (kind, text "toolCallId" u) with
  | Some ("tool_call" | "tool_call_update"), Some id when String.length id <= max_id && String.length session <= max_id ->
      let key = (session, id) in
      let before =
        match List.assoc_opt key t.calls with
        | Some c when kind = Some "tool_call_update" -> c
        (* Said again: its title and input anew, but its start only as an
           update would leave it, never one it had not. *)
        | Some c -> { nothing with start = c.start }
        | None when kind = Some "tool_call" -> { nothing with start = Some (start_of u) }
        | _ -> nothing
      in
      let others = List.remove_assoc key t.calls in
      t.calls <-
        (match text "status" u with
        | Some ("completed" | "failed") -> others
        | _ -> (key, merge before u) :: List.filteri (fun i _ -> i < max_calls - 1) others)
  | _ -> ()

let known t ~session call = Option.value (List.assoc_opt (session, call) t.calls) ~default:nothing

let started t ~session request =
  let request = Option.value request ~default:`Null in
  match text "toolCallId" request with
  | None -> None
  (* The request's [toolCall] is an update too: it may change the start. *)
  | Some call -> (merge (known t ~session call) request).start

let what t ~session request =
  let request = Option.value request ~default:`Null in
  let call = Option.value (text "toolCallId" request) ~default:"" in
  match (Option.bind (member "rawInput" request) (text "command"), text "title" request) with
  | Some c, _ -> Command c
  | None, Some s -> Title s
  | None, None -> (
      (* The request's [toolCall] is an update too (ACP): an input of its own
         counts. *)
      let { title; input; _ } = merge (known t ~session call) request in
      match (input, title) with
      | Command_in c, _ -> Command c
      (* Not its title either, which may have the command's beginning. *)
      | Too_long_in { command = true }, _ | _, Title_too_long -> Too_long { call }
      | Json input, Titled s -> Input { title = Some s; input }
      | Json input, No_title -> Input { title = None; input }
      | Too_long_in { command = false }, Titled title -> Input_too_long { title }
      | Too_long_in { command = false }, No_title -> Too_long { call }
      | No_input, Titled s -> Title s
      | No_input, No_title -> Not_said { call })
