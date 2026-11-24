(* What the agent host does with a notification (SPEC §10.4, the table of
   notifications): decided from data only, carried out by the host. *)

open Coalesce_core

type facts = {
  kind : string;
  task : Id.t option;
  author : string option;  (** the notification's [author] field *)
  owner : string option;  (** its [owner] field (owner_changed) *)
  me : string;  (** the host's principal *)
  is_answer : bool;  (** the entry that answered a reply or closing already delivered *)
  awaiting_permission : bool;  (** the task's own session waits on a permission's answer *)
  answered : bool;  (** the author's answer to that permission, delivered already *)
  has_session : bool;  (** the task has a session of its own *)
  session_for : bool Lazy.t;
      (** a session works on the task or on one of its ancestors (lazy: it
          may read the ancestors from the server, only for the rows that
          ask) *)
  resumable : bool Lazy.t;  (** an earlier session of this principal owns it, or a task above it *)
  owes_answer : bool Lazy.t;
      (** {!Owed.owes_answer}: a task not its own whose question waits on
          this principal, no review of it covering it, and no recorded
          session of its own above it *)
}

type action =
  | Ack  (** nothing to do *)
  | Answer_permission  (** the author's latest entry to the waiting permission *)
  | Ack_answered  (** the message that answered a permission: forgotten, acknowledged *)
  | Start_review
  | Start_if_ready  (** assigned to this principal: started once ready (or in progress) *)
  | Start
  | Stop of string  (** the task's session, told why *)
  | Tell  (** to the session working on it or above *)
  | Resume  (** the session of an earlier run that owns it, resumed with it *)
  | Start_answer  (** a short session answering the question it owes there *)

let decide f =
  match (f.kind, f.task) with
  | _, None -> Ack
  | ("message_posted" | "mentioned"), Some _ when f.is_answer -> Ack
  | ("replied" | "closed"), Some _ when f.awaiting_permission -> Answer_permission
  | "message_posted", Some _ when f.author <> None && f.answered -> Ack_answered
  | "review_requested", Some _ -> Start_review
  | "owner_changed", Some _ when f.owner = Some f.me -> if f.has_session then Ack else Start_if_ready
  | "owner_changed", Some id ->
      if f.has_session then
        Stop (Printf.sprintf "%s was reassigned to %s" (Id.to_string id) (Option.value f.owner ~default:"someone else"))
      else Ack
  | "task_cancelled", Some id ->
      if f.has_session then Stop (Id.to_string id ^ " was cancelled") else if Lazy.force f.session_for then Tell else Ack
  | "task_ready", Some _ when (not f.has_session) && not (Lazy.force f.session_for) -> Start
  (* Whoever has the context answers: a session on it or above, else an
     earlier one owning it; only otherwise a visit, if it owes an answer
     there. *)
  | _, Some _ ->
      if Lazy.force f.session_for then Tell
      else if Lazy.force f.resumable then Resume
      else if Lazy.force f.owes_answer then Start_answer
      else Ack
