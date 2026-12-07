(** Events (SPEC §6), computed by diffing the derived state of two
    consecutive revisions, never inside operation handlers. *)

type kind =
  | Prereq_done of { prereq : Id.t; dependent : Id.t }
  | Prereq_cancelled of { prereq : Id.t; dependent : Id.t }
  | Prereq_reopened of { prereq : Id.t; dependent : Id.t }
  | Task_ready of Id.t
  | Task_done of { task : Id.t; owner : Handle.t }
  | Task_cancelled of { task : Id.t; via : Id.t option }
  | Task_edited of { task : Id.t; fields : string list }
  | Replied of { task : Id.t; by : Handle.t option; entry : Entry.Key.t option }
      (** [by] replied to the open question on [task]: the turn is back with its asker, the question
          is still open. [entry]: the last one [by] added on [task] in that revision; [None] if it
          added none *)
  | Closed of { task : Id.t; by : Handle.t option; choice : string option; entry : Entry.Key.t option }
      (** [by] closed the question on [task], picking [choice] if it was one of its choices. [entry]:
          of those [by] added on [task] in that revision, the last that closes the question, else
          (closed by the task's end) the last; [None] if it added none *)
  | Owner_changed of { task : Id.t; previous : Handle.t option; owner : Handle.t }
  | Message_posted of { target : Entry.target; author : Handle.t; entry : Entry.Key.t }
  | Mentioned of { target : Entry.target; author : Handle.t; entry : Entry.Key.t }
  | Asked of { task : Id.t; author : Handle.t; entry : Entry.Key.t }
      (** a question on [task] waits on the recipient, who neither follows
          the task nor was mentioned (e.g. routed to the project's admins) *)
  | Review_task_changed of { task : Id.t; fields : string list }
      (** what [task]'s reviewers review against changed: its description
          or acceptance (qcx8sb59) *)
  | Review_requested of { task : Id.t; round : int }
      (** Your review of [task] is asked, round [round]: it was submitted
          (all its reviewers), or you were added as its reviewer while it is
          in review. A verdict comes with a message in the same revision,
          which tells the owner. *)

type t = { kind : kind; recipients : Handle.Set.t }

(** The kinds without their payload (rgt4g15b): what a notification says
    of its event. *)
module Name : sig
  type t =
    | Prereq_done
    | Prereq_cancelled
    | Prereq_reopened
    | Task_ready
    | Task_done
    | Task_cancelled
    | Task_edited
    | Replied
    | Closed
    | Owner_changed
    | Message_posted
    | Mentioned
    | Asked
    | Review_task_changed
    | Review_requested

  val all : t list

  (** Its name in the API (["prereq_done"], …). *)
  val to_string : t -> string

  val of_string : string -> t option
end

val name_of_kind : kind -> Name.t

(** Its name in the API (["prereq_done"], …). *)
val kind_name : kind -> string

val pp_kind : Format.formatter -> kind -> unit
val pp : Format.formatter -> t -> unit

(** Events for the transition from [before] to [after], with the
    [entries] the revision added. [actor] is the principal who made the
    change (the commit author), if known; it receives none of its own
    events, except [task_ready] (SPEC §6.2: a task of its own it made
    ready). [sponsor h] is the sponsor of [h] when [h] is an agent: it also
    receives [task_done] for the agent's tasks (SPEC §6.2). Core knows no
    principals; the server provides it. *)
val diff :
  ?sponsor:(Handle.t -> Handle.t option) ->
  ?entries:(Entry.target * Entry.logged) list ->
  actor:Handle.t option ->
  State.t ->
  State.t ->
  t list

(** Events caused by posting an entry; [st] must be the state {i after} the
    entry's revision (a question's [waiting] is read from it). Only messages
    and questions notify:
    - [mentioned] to the principals it mentions;
    - [message_posted] to the task's owner and watchers, and its ancestors'
      watchers, unless mentioned (on the project log, to no one but an
      agent author's sponsor);
    - [asked] to those a question waits on who neither follow the task nor
      were mentioned (e.g. routed to the project's admins).
    A message by an agent also notifies its sponsor ([sponsor], as for
    [diff]), on a task or on the project log, unless the sponsor is
    mentioned (SPEC §6.2). *)
val of_entry : ?sponsor:(Handle.t -> Handle.t option) -> State.t -> Entry.target -> Entry.logged -> t list
