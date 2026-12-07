(** What the agent host does with a notification (SPEC §10.4, the table
    of notifications): decided from data only, carried out by the host. *)

open Coalesce_core

(** Who has the context of a task: its own session, registered; a visit's, on
    the task itself only (42dfjdsj); one being opened, not there yet
    (416jscq6); nobody. *)
type who = Session | Visit | Opening | Nobody

type facts = {
  kind : Coalesce_api.V1.Notification.kind;
  task : Id.t option;
  owner : string option;  (** its [owner] field (owner_changed) *)
  me : string;  (** the host's principal *)
  is_answer : bool;  (** the entry that answered a reply or closing already delivered *)
  awaiting_permission : bool;  (** the task's own session waits on a permission's answer *)
  here : who;  (** on the task itself *)
  rightful : bool Lazy.t;
      (** [here] is the session the board names for the task, this
          principal's ({!Starts.rightful}; false if not read): not one about
          to end *)
  nearest : who Lazy.t;
      (** on the task or on the nearest of its ancestors that has one (lazy:
          it may read the ancestors from the server, only for the rows that
          ask) *)
  resumable : bool Lazy.t;  (** an earlier session of this principal owns it, or a task above it *)
  owes_answer : bool Lazy.t;
      (** {!Owed.owes_answer}: a task not its own whose question waits on
          this principal, no review of it covering it, and no recorded
          session of its own above it *)
}

type action =
  | Ack  (** nothing to do *)
  | Answer_permission  (** the entry it names, to the waiting permission *)
  | Start_review
  | Start_if_ready  (** assigned to this principal: started once ready (or in progress) *)
  | Start
  | Stop of string  (** the task's session, told why *)
  | Tell  (** to the session working on it or above *)
  | Resume  (** the session of an earlier run that owns it, resumed with it *)
  | Later
      (** held, decided again: it is for a session being opened, or would start
          one where another is about to end *)
  | Start_answer  (** a short session answering the question it owes there *)

(** The row of the table for these facts. *)
val decide : facts -> action
