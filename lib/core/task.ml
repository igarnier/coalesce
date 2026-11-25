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
  status : status;
  priority : priority;
  labels : String_set.t;
  due : Date.t option;
  links : link list;
  acceptance : string option;
  watchers : Handle.Set.t;
  fields : string String_map.t;
  created_at : Timestamp.t;
  created_by : Handle.t;
  closed : closure option;  (** [closed_at] / [closed_by] *)
  close_reason : string option;
  cancelled_via : Id.t option;
  forced_over : Id.Set.t;
  waiting : waiting option;
  reviewers : Handle.Set.t;  (** with reviewers, done once they all approve *)
  verdicts : verdict list;  (** of the current round: one per reviewer at most *)
  round : int;  (** submissions for review so far *)
}

(** The reviewers whose approval it needs: never its owner (SPEC §3.2), who
    does not review its own work, even when listed (e.g. the project's
    reviewers, copied to a task one of them owns). *)
let effective_reviewers t = Handle.Set.remove t.owner t.reviewers
let status t = t.status
let closed t = t.closed
let close_reason t = t.close_reason
let cancelled_via t = t.cancelled_via
let forced_over t = t.forced_over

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
  let export_state = [ export; export_round; pr; pr_outcome ]

  let has_export_state fields = List.exists (fun k -> String_map.mem k fields) export_state

  type transition = Owner_change | No_longer_done

  let dropped_by transition fields =
    match transition with
    | Owner_change -> drop fields
    | No_longer_done -> String_map.filter (fun k _ -> not (List.mem k export_state)) fields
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
  if t.status <> In_review then Handle.Set.empty
  else Handle.Set.filter (fun h -> not (List.exists (fun v -> Handle.equal v.reviewer h) t.verdicts)) (effective_reviewers t)

let make ~id ~title ~description ~owner ~created_at ~created_by ?parent
    ?(depends_on = Id.Set.empty) ?(status = Todo) ?(priority = default_priority)
    ?(labels = String_set.empty) ?due ?(links = []) ?acceptance
    ?(watchers = Handle.Set.empty) ?(fields = String_map.empty) ?closed
    ?close_reason ?cancelled_via ?(forced_over = Id.Set.empty) ?waiting
    ?(reviewers = Handle.Set.empty) ?(verdicts = []) ?(round = 0) () =
  {
    id; title; description; owner; parent; depends_on; status; priority; labels;
    due; links; acceptance; watchers; fields; created_at; created_by; closed;
    close_reason; cancelled_via; forced_over; waiting; reviewers; verdicts; round;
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
  && a.status = b.status && a.priority = b.priority
  && String_set.equal a.labels b.labels
  && Option.equal Date.equal a.due b.due
  && List.equal equal_link a.links b.links
  && Option.equal String.equal a.acceptance b.acceptance
  && Handle.Set.equal a.watchers b.watchers
  && String_map.equal String.equal a.fields b.fields
  && Timestamp.equal a.created_at b.created_at
  && Handle.equal a.created_by b.created_by
  && equal_closure a.closed b.closed
  && Option.equal String.equal a.close_reason b.close_reason
  && Option.equal Id.equal a.cancelled_via b.cancelled_via
  && Id.Set.equal a.forced_over b.forced_over
  && equal_waiting a.waiting b.waiting
  && Handle.Set.equal a.reviewers b.reviewers
  && List.equal equal_verdict a.verdicts b.verdicts
  && a.round = b.round
