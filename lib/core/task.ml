(** Stored task records (SPEC §3.1, §3.2). *)

module String_set = Set.Make (String)
module String_map = Map.Make (String)

(** Stored status. Leaves use [Todo | In_progress | In_review | Done |
    Cancelled]; internal tasks use [Open | Cancelled] (invariant I5).
    [In_review]: submitted, waiting on its reviewers (SPEC §3.2). *)
type status = Todo | In_progress | In_review | Done | Cancelled | Open

let status_to_string = function
  | Todo -> "todo"
  | In_progress -> "in_progress"
  | In_review -> "in_review"
  | Done -> "done"
  | Cancelled -> "cancelled"
  | Open -> "open"

let status_of_string = function
  | "todo" -> Ok Todo
  | "in_progress" -> Ok In_progress
  | "in_review" -> Ok In_review
  | "done" -> Ok Done
  | "cancelled" -> Ok Cancelled
  | "open" -> Ok Open
  | s -> Error (Printf.sprintf "invalid status %S" s)

let is_closed_status = function Done | Cancelled -> true | Todo | In_progress | In_review | Open -> false

type priority = P0 | P1 | P2 | P3

let default_priority = P2

let priority_to_string = function P0 -> "p0" | P1 -> "p1" | P2 -> "p2" | P3 -> "p3"

let priority_of_string = function
  | "p0" -> Ok P0
  | "p1" -> Ok P1
  | "p2" -> Ok P2
  | "p3" -> Ok P3
  | s -> Error (Printf.sprintf "invalid priority %S: expected p0..p3" s)

type link_rel = Commit | Pr | Issue | File | Url | Other

let link_rel_to_string = function
  | Commit -> "commit"
  | Pr -> "pr"
  | Issue -> "issue"
  | File -> "file"
  | Url -> "url"
  | Other -> "other"

let link_rel_index = function Commit -> 0 | Pr -> 1 | Issue -> 2 | File -> 3 | Url -> 4 | Other -> 5
let link_rels = [ Commit; Pr; Issue; File; Url; Other ]

let link_rel_of_string = function
  | "commit" -> Ok Commit
  | "pr" -> Ok Pr
  | "issue" -> Ok Issue
  | "file" -> Ok File
  | "url" -> Ok Url
  | "other" -> Ok Other
  | s -> Error (Printf.sprintf "invalid link rel %S" s)

type link = { rel : link_rel; target : string }
type closure = { at : Timestamp.t; by : Handle.t }

(** Whose turn it is in an open discussion: those it waits on ([On]), or
    its asker ([By]). *)
type turn = On | By

(** An open question on the task (SPEC §5.1), the start of a discussion:
    [by] asked it at [since], of [on], offering [choices]. Replies pass the
    [turn] between [on] and [by] until the question is closed. *)
type waiting = {
  on : Handle.Set.t;
  by : Handle.t;
  since : Timestamp.t;  (** the question's time: its entry's (the time in [entry]) *)
  entry : Entry.Key.t;  (** the question's entry in the task's log (its identity), asked at [since] *)
  turn : turn;
  choices : string list;
}

(** The principals whose turn it is. *)
let waiting_for w = match w.turn with On -> w.on | By -> Handle.Set.singleton w.by

(** A reviewer's verdict in the current round (SPEC §3.2, review). *)
type verdict = { reviewer : Handle.t; approve : bool; at : Timestamp.t }

module Stored = struct
  type forced = { over : Id.Set.t; reason : string }

  let forced ~over ~reason = if Id.Set.is_empty over || Text.is_blank reason then None else Some { over; reason }

  type reason = Plain | Note of string | Forced of forced

  type t =
    | Todo
    | In_progress
    | Open
    | In_review of { reason : reason }
    | Done of { closure : closure; reason : reason }
    | Cancelled of { closure : closure; reason : string; via : Id.t option; over : Id.Set.t }

  let status : t -> status = function
    | Todo -> Todo
    | In_progress -> In_progress
    | Open -> Open
    | In_review _ -> In_review
    | Done _ -> Done
    | Cancelled _ -> Cancelled
end

let equal_verdict a b = Handle.equal a.reviewer b.reviewer && a.approve = b.approve && Timestamp.equal a.at b.at

let turn_to_string = function On -> "on" | By -> "by"
let turn_of_string = function "on" -> Ok On | "by" -> Ok By | s -> Error (Printf.sprintf "invalid turn %S" s)

type t = {
  id : Id.t;
  title : string;
  description : string;
  owner : Handle.t;
  parent : Id.t option;
  depends_on : Id.Set.t;
  state : Stored.t;  (** its status, and what the status carries (fn442ta6) *)
  priority : priority;
  labels : String_set.t;
  due : Date.t option;
  links : link list;
  acceptance : string option;
  watchers : Handle.Set.t;
  fields : string String_map.t;
  created_at : Timestamp.t;
  created_by : Handle.t;
  waiting : waiting option;
  reviewers : Handle.Set.t;  (** with reviewers, done once they all approve *)
  verdicts : verdict list;  (** of the current round: one per reviewer at most *)
  round : int;  (** submissions for review so far *)
  hosted : Hosted.t;  (** the agent host's own state ({!Hosted}): written by [Op.Host] alone *)
}

(** The reviewers whose approval it needs: never its owner (SPEC §3.2), who
    does not review its own work, even when listed (e.g. the project's
    reviewers, copied to a task one of them owns). *)
let effective_reviewers t = Handle.Set.remove t.owner t.reviewers
let status t = Stored.status t.state

let closed t = match t.state with Stored.Done { closure; _ } | Cancelled { closure; _ } -> Some closure | _ -> None

let close_reason t =
  match t.state with
  | Stored.In_review { reason; _ } | Done { reason; _ } -> (
      match reason with Plain -> None | Note s -> Some s | Forced f -> Some f.reason)
  | Cancelled { reason; _ } -> Some reason
  | Todo | In_progress | Open -> None

let cancelled_via t = match t.state with Stored.Cancelled { via; _ } -> via | _ -> None

let forced_over t =
  match t.state with
  | Stored.In_review { reason = Forced f } | Done { reason = Forced f; _ } -> f.over
  | Cancelled { over; _ } -> over
  | _ -> Id.Set.empty

type flat_error =
  | Misplaced of { field : string; reason : string }
  | Closure_mismatch
  | Missing_close_reason
  | Cancelled_via_not_cancelled of Id.t

(* Exactly Validate's per-task rules on these fields as they were before
   the type (I1's two, I7, I8, I10), all of those that apply: so a flat
   record Validate accepted decodes, and one it refused is refused for the
   same reasons. *)
let state_of_flat ~status ~closed ~close_reason ~cancelled_via ~forced_over =
  let forced = not (Id.Set.is_empty forced_over) in
  let errors =
    (match status with
    | In_review | Done | Cancelled -> []
    | _ when forced -> [ Misplaced { field = "forced_over"; reason = "only on a task in review, done or cancelled" } ]
    | _ when Option.is_some close_reason ->
        [ Misplaced { field = "close_reason"; reason = "only on a task in review, done or cancelled" } ]
    | _ -> [])
    (* A forced record's reason, blank: Validate's I1 text check before the
       type, now the forced constructor's (Stored.forced). *)
    @ (match close_reason with
      | Some r when forced && Text.is_blank r -> [ Misplaced { field = "close_reason"; reason = "must not be empty when present" } ]
      | _ -> [])
    @ (match cancelled_via with Some via when status <> Cancelled -> [ Cancelled_via_not_cancelled via ] | _ -> [])
    @ (if is_closed_status status <> Option.is_some closed then [ Closure_mismatch ] else [])
    @ if (status = Cancelled || forced) && Option.is_none close_reason then [ Missing_close_reason ] else []
  in
  if errors <> [] then Error errors
  else
    let reason () : Stored.reason =
      match close_reason with
      | Some reason when forced -> (
          match Stored.forced ~over:forced_over ~reason with Some f -> Forced f | None -> assert false (* checked above *))
      | Some s -> Note s
      | None -> Plain
    in
    Ok
      (match (status, closed, close_reason) with
      | Todo, _, _ -> Stored.Todo
      | In_progress, _, _ -> In_progress
      | Open, _, _ -> Open
      | In_review, _, _ -> In_review { reason = reason () }
      | Done, Some closure, _ -> Done { closure; reason = reason () }
      | Cancelled, Some closure, Some reason -> Cancelled { closure; reason; via = cancelled_via; over = forced_over }
      | (Done | Cancelled), _, _ -> assert false (* I7 and I8 checked above *))

(** The agent host's state between its runs (SPEC §10.4, 84jyqfmf §3.1):
    fields under the reserved prefix [host.], written only by the task's
    owner (its host acts as it), dropped when the owner changes or the task
    leaves done ({!dropped_by}), never by a push. *)
module Host = struct
  let prefix = "host."
  let is_key k = String.starts_with ~prefix k
  let pr = "host.pr"  (** the task's pull request: its merge closes the task *)
  let pr_outcome = "host.pr_outcome"
  let export = "host.export"
  let export_round = "host.export_round"
  let acp_session = "host.acp.session"
  let sandbox = "host.sandbox"
  let sandbox_problems = "host.sandbox.problems"
  let workspace = "host.workspace"  (** the root whose sandbox holds the task's work (twfe5hap) *)
  let earlier_work = "host.earlier_work"  (** the earlier work's head its agent was told of (76bc52rg) *)
  let export_pending = "host.export_pending"  (** a push not done yet, tried again (t56b6ag3) *)

  (** The names before the prefix (renamed once in the live stores at the
      upgrade, 2026-11-23): only the agent's edit tool still refuses them,
      for sessions that learned them earlier. Elsewhere they are ordinary
      field names. *)
  let legacy =
    [
      ("pr", pr);
      ("pr_outcome", pr_outcome);
      ("export", export);
      ("export_round", export_round);
      ("acp.session", acp_session);
      ("sandbox", sandbox);
      ("sandbox.problems", sandbox_problems);
    ]

  (** What an agent may write only through its host's marked client
      (vsvf20m2), and its tools never: the host's fields, and their names
      from before the prefix. The one predicate for the server's rule and
      the tools' refusal. *)
  let reserved k = is_key k || List.mem_assoc k legacy

  (** The user's fields only. *)
  let drop fields = String_map.filter (fun k _ -> not (is_key k)) fields

  let only fields = String_map.filter (fun k _ -> is_key k) fields

  (* What says the task's work was pushed, and what became of its pull
     request: true of the work as it was when done, so not after it leaves
     done (22he4gt9). *)
  let export_state = [ export; export_round; export_pending; pr; pr_outcome ]

  (* "since=<time> stage=sandbox" or "since=<time> stage=mirror
     head=<sha> [round=<n>]", then " told" once said: one line a person
     can read on the board, parsed strictly. *)
  module Export_pending = struct
    type stage = Sandbox | Mirror of { head : string; round : int option }
    type t = { since : Timestamp.t; stage : stage; told : bool }

    let is_hex s = s <> "" && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s

    let to_string t =
      String.concat " "
        (("since=" ^ Timestamp.to_string t.since)
         ::
         (match t.stage with
         | Sandbox -> [ "stage=sandbox" ]
         | Mirror { head; round } ->
             [ "stage=mirror"; "head=" ^ head ] @ match round with Some n -> [ "round=" ^ string_of_int n ] | None -> [])
        @ if t.told then [ "told" ] else [])

    let of_string s =
      let value prefix w = if String.starts_with ~prefix w then Some (String.sub w (String.length prefix) (String.length w - String.length prefix)) else None in
      let words = String.split_on_char ' ' s in
      let told, words =
        match List.rev words with "told" :: rest -> (true, List.rev rest) | _ -> (false, words)
      in
      let since w = Option.bind (value "since=" w) (fun t -> Result.to_option (Timestamp.of_string t)) in
      let head w = Option.bind (value "head=" w) (fun h -> if String.length h >= 12 && is_hex h then Some h else None) in
      let round w =
        Option.bind (value "round=" w) (fun r -> match int_of_string_opt r with Some n when n >= 0 && string_of_int n = r -> Some n | _ -> None)
      in
      match words with
      | [ s; "stage=sandbox" ] -> Option.map (fun since -> { since; stage = Sandbox; told }) (since s)
      | [ s; "stage=mirror"; h ] -> (
          match (since s, head h) with Some since, Some head -> Some { since; stage = Mirror { head; round = None }; told } | _ -> None)
      | [ s; "stage=mirror"; h; r ] -> (
          match (since s, head h, round r) with
          | Some since, Some head, Some n -> Some { since; stage = Mirror { head; round = Some n }; told }
          | _ -> None)
      | _ -> None

    let get fields = Option.bind (String_map.find_opt export_pending fields) of_string
  end

  let has_export_state fields = List.exists (fun k -> String_map.mem k fields) export_state

  type transition = Owner_change | No_longer_done

  let dropped_by transition fields =
    match transition with
    | Owner_change -> drop fields
    | No_longer_done -> String_map.filter (fun k _ -> not (List.mem k (earlier_work :: export_state))) fields
end

(** Waits for its pull request's merge to be done (SPEC §3.2). *)
let awaits_merge t = String_map.mem Host.pr t.fields

(** Every reviewer approves in the current round. *)
let approved t =
  let rs = effective_reviewers t in
  (not (Handle.Set.is_empty rs))
  && Handle.Set.for_all (fun h -> List.exists (fun v -> Handle.equal v.reviewer h && v.approve) t.verdicts) rs

(** The reviewers who have no verdict in the current round. *)
let awaiting_review t =
  if status t <> In_review then Handle.Set.empty
  else Handle.Set.filter (fun h -> not (List.exists (fun v -> Handle.equal v.reviewer h) t.verdicts)) (effective_reviewers t)

let make ~id ~title ~description ~owner ~created_at ~created_by ?parent
    ?(depends_on = Id.Set.empty) ?(state = Stored.Todo) ?(priority = default_priority)
    ?(labels = String_set.empty) ?due ?(links = []) ?acceptance
    ?(watchers = Handle.Set.empty) ?(fields = String_map.empty) ?waiting
    ?(reviewers = Handle.Set.empty) ?(verdicts = []) ?(round = 0) ?(hosted = Hosted.empty) () =
  {
    id; title; description; owner; parent; depends_on; state; priority; labels;
    due; links; acceptance; watchers; fields; created_at; created_by; waiting;
    reviewers; verdicts; round; hosted;
  }

let is_label_char = function
  | 'a' .. 'z' | '0' .. '9' | ':' | '/' | '.' | '_' | '-' -> true
  | _ -> false

let is_valid_label s = s <> "" && String.for_all is_label_char s

let is_field_key_char = function
  | 'a' .. 'z' | '0' .. '9' | '_' | '.' | '-' -> true
  | _ -> false

let is_valid_field_key s = s <> "" && String.for_all is_field_key_char s
let max_title_length = 200

let equal_link (a : link) (b : link) = a.rel = b.rel && String.equal a.target b.target

let equal_closure a b =
  match (a, b) with
  | None, None -> true
  | Some (a : closure), Some (b : closure) -> Timestamp.equal a.at b.at && Handle.equal a.by b.by
  | _ -> false

let equal_waiting a b =
  match (a, b) with
  | None, None -> true
  | Some a, Some b ->
      Handle.Set.equal a.on b.on && Handle.equal a.by b.by && Timestamp.equal a.since b.since
      && Entry.Key.equal a.entry b.entry && a.turn = b.turn && a.choices = b.choices
  | _ -> false

let equal (a : t) (b : t) =
  Id.equal a.id b.id && String.equal a.title b.title
  && String.equal a.description b.description
  && Handle.equal a.owner b.owner
  && Option.equal Id.equal a.parent b.parent
  && Id.Set.equal a.depends_on b.depends_on
  && status a = status b && a.priority = b.priority
  && String_set.equal a.labels b.labels
  && Option.equal Date.equal a.due b.due
  && List.equal equal_link a.links b.links
  && Option.equal String.equal a.acceptance b.acceptance
  && Handle.Set.equal a.watchers b.watchers
  && String_map.equal String.equal a.fields b.fields
  && Timestamp.equal a.created_at b.created_at
  && Handle.equal a.created_by b.created_by
  && equal_closure (closed a) (closed b)
  && Option.equal String.equal (close_reason a) (close_reason b)
  && Option.equal Id.equal (cancelled_via a) (cancelled_via b)
  && Id.Set.equal (forced_over a) (forced_over b)
  && equal_waiting a.waiting b.waiting
  && Handle.Set.equal a.reviewers b.reviewers
  && List.equal equal_verdict a.verdicts b.verdicts
  && a.round = b.round
  && Hosted.equal a.hosted b.hosted
