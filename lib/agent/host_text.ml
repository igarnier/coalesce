(* The texts the agent host gives its agents (SPEC §10.4): the protocol at
   the start of a session, a notification as a prompt, a permission
   request as a question. Pure. *)

open Coalesce_core
open Coalesce_api
open V1

(* The protocol text's helpers (were Str_split, used only here). *)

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

(** The agent protocol (docs/agent-protocol.md), below its "---" line, with
    its placeholders filled. *)
let protocol ~sandboxes ~project ~(me : Principal.t) task =
  let text = Protocol_text.text in
  let body =
    match after_rule text with Some b -> b | None -> text
  in
  let body = variant ~keep:(if sandboxes then "sandbox" else "local") body in
  let sponsor = match me.sponsor with Some s -> Handle.to_string s | None -> "your sponsor" in
  List.fold_left
    (fun s (k, v) -> replace_all s ~sub:("{{" ^ k ^ "}}") ~by:v)
    body
    [ ("TASK", Id.to_string task); ("PROJECT", project); ("ME", Handle.to_string me.handle); ("SPONSOR", sponsor) ]

(* A notification as a prompt: its message (which names titles) escaped,
   the entry it is about quoted framed (Shown), so that nothing in it
   passes for the host's own words. *)
let describe ~latest_entry (n : Notification.t) =
  let field k = List.assoc_opt k n.fields in
  let quote =
    let open Event.Name in
    match (n.kind, field "task", field "author") with
    (* Kinds about an entry: the entry quoted. *)
    | Known (Message_posted | Mentioned | Replied | Closed | Asked), Some task, Some author -> (
        match Option.bind (Result.to_option (Id.of_string task)) (fun task -> latest_entry task author) with
        | Some (e : Entry.t) ->
            Shown.concat Shown.empty
              [
                Shown.literal (Printf.sprintf "\n\n%s wrote (%s):\n\n" (Entry.author_shown e) (Entry.kind_to_string e.kind));
                Shown.framed e.body;
              ]
        | None -> Shown.empty)
    | Known (Task_edited | Review_task_changed), Some task, _ ->
        Shown.concat Shown.empty [ Shown.literal "\n\nRe-read it with the context tool (task "; Shown.inline task; Shown.literal ")." ]
    (* Every kind named (rgt4g15b): the message alone for these, and for
       the above without their task or author. *)
    | ( Known
          ( Message_posted | Mentioned | Replied | Closed | Asked | Task_edited | Prereq_done | Prereq_cancelled
          | Prereq_reopened | Task_ready | Task_done | Task_cancelled | Owner_changed | Review_task_changed | Review_requested ),
        _,
        _ )
    | Unknown _, _, _ ->
        Shown.empty
  in
  Shown.concat Shown.empty [ Shown.literal "[coalesce] "; Shown.inline n.message; quote ]

(** Choice labels for permission options (SPEC §5.1 limits): the option's
    name on one line, cut to fit (at a UTF-8 character boundary, with "…"),
    numbered when two would collide; at most [Entry.max_choices]. *)
let choice_labels (options : Acp.option_ list) =
  let max = Entry.max_choice_length in
  let one_line s = String.trim (String.map (function '\n' | '\r' | '\t' -> ' ' | c -> c) s) in
  let cut s n =
    if String.length s <= n then s
    else
      (* Back up to the start of a UTF-8 character. *)
      let rec start i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then start (i - 1) else i in
      String.sub s 0 (start (n - 3)) ^ "…"
  in
  let used = Hashtbl.create 8 in
  List.filteri (fun i _ -> i < Entry.max_choices) options
  |> List.mapi (fun i (o : Acp.option_) ->
         let base = match one_line o.name with "" -> "Option " ^ string_of_int (i + 1) | n -> n in
         let label = cut base max in
         let label =
           if Hashtbl.mem used label then cut base (max - 5) ^ Printf.sprintf " (%d)" (i + 1) else label
         in
         Hashtbl.replace used label ();
         (label, o))

(** [s] as a fenced code block: a fence of backticks longer than any run
    of backticks in [s] (at least three). *)
let code_block s =
  let longest = ref 0 and cur = ref 0 in
  String.iter (fun c -> if c = '`' then (incr cur; longest := max !longest !cur) else cur := 0) s;
  let fence = String.make (max 3 (!longest + 1)) '`' in
  fence ^ "\n" ^ s ^ "\n" ^ fence


(** How an agent reopens sessions, for the host's log. *)
let reopening (info : Acp.agent_info) =
  if info.resume_session then "sessions resumed" else if info.load_session then "sessions loaded" else "no reopening"

(** How sessions reach the coalesce tools, for the host's log. *)
let describe_mode = function
  | `Acp -> "over ACP"
  | `Http base -> "at " ^ base
  | `None -> "unavailable: the agent supports neither MCP over ACP nor HTTP"
