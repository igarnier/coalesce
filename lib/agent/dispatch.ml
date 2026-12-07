(* What the agent host does with a notification (SPEC §10.4, the table of
   notifications): decided from data only, carried out by the host. *)

open Coalesce_core

type who = Session | Visit | Opening | Nobody

type facts = {
  kind : Coalesce_api.V1.Notification.kind;
  task : Id.t option;
  owner : string option;  (** its [owner] field (owner_changed) *)
  me : string;  (** the host's principal *)
  is_answer : bool;  (** the entry that answered a reply or closing already delivered *)
  awaiting_permission : bool;  (** the task's own session waits on a permission's answer *)
  here : who;  (** on the task itself *)
  rightful : bool Lazy.t;  (** [here] is the session the board names for the task, this principal's *)
  nearest : who Lazy.t;  (** on it or on the nearest of its ancestors that has one *)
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

(* Every kind is named (rgt4g15b): a new one does not compile until it is
   said what the host does with it. *)
let decide f =
  let open Event.Name in
  match (f.kind, f.task) with
  | _, None -> Ack
  (* A kind from a newer server (the host logs it once): its message still
     means something to a session that has the context, so it is told, or
     the earlier session owning the task resumed with it; but nothing is
     started for a kind the host does not know (no answer visit). *)
  | Coalesce_api.V1.Notification.Unknown _, Some _ ->
      (match Lazy.force f.nearest with
      | Session | Visit -> Tell
      | Opening -> Later
      | Nobody -> if Lazy.force f.resumable then Resume else Ack)
  | Known (Message_posted | Mentioned), Some _ when f.is_answer -> Ack
  | Known (Replied | Closed), Some _ when f.awaiting_permission -> Answer_permission
  | Known Review_requested, Some _ -> Start_review
  (* What it reviews against changed: told to a review session on it; a
     later one reads the task afresh. *)
  | Known Review_task_changed, Some _ -> (
      match Lazy.force f.nearest with Session | Visit -> Tell | Opening -> Later | Nobody -> Ack)
  (* One being opened is no session yet, it may fail: the start is turned
     away, and held. *)
  | Known Owner_changed, Some _ when f.owner = Some f.me -> (
      match f.here with
      (* Told to stop, or a visit's: the task is started once it has ended
         (42dfjdsj). *)
      | Session -> if Lazy.force f.rightful then Ack else Later
      | Visit -> Later
      | Opening | Nobody -> Start_if_ready)
  | Known Owner_changed, Some id -> (
      match f.here with
      | Session | Visit -> Stop (Printf.sprintf "%s was reassigned to %s" (Id.to_string id) (Option.value f.owner ~default:"someone else"))
      | Opening -> Later
      | Nobody -> Ack)
  | Known Task_cancelled, Some id -> (
      match f.here with
      | Session | Visit -> Stop (Id.to_string id ^ " was cancelled")
      | Opening -> Later
      | Nobody -> ( match Lazy.force f.nearest with Session | Visit -> Tell | Opening -> Later | Nobody -> Ack))
  | Known Task_ready, Some _ when Lazy.force f.nearest = Nobody -> Start
  (* The visit will not start it. *)
  | Known Task_ready, Some _ when f.here = Visit -> Later
  (* The rest, news about a task: whoever has the context answers: a
     session on it or above, else an earlier one owning it; only otherwise
     a visit, if it owes an answer there. *)
  | ( Known
        ( Task_ready | Prereq_done | Prereq_cancelled | Prereq_reopened | Task_done | Task_edited | Replied | Closed
        | Message_posted | Mentioned | Asked ),
      Some _ ) ->
      (match Lazy.force f.nearest with
      | Session | Visit -> Tell
      | Opening -> Later
      | Nobody ->
          if Lazy.force f.resumable then Resume
          else if Lazy.force f.owes_answer then Start_answer
          else Ack)
