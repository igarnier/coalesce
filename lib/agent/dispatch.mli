(** What the agent host does with a notification (SPEC §10.4, the table
    of notifications): decided from data only, carried out by the host. *)

open Coalesce_core

type facts = {
  kind : Coalesce_api.V1.Notification.kind;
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

(** The row of the table for these facts. *)
val decide : facts -> action
