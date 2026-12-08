(** The agent host's agents in sandboxes (SPEC §10.4, Sessions in
    sandboxes): one link per workstream, to the agent of its sandbox,
    attached on demand in the background; the project's code seeded into
    the sandbox and kept up to date. Over an explicit context: what the
    host does with a link's sessions are its functions, so that a fake
    control plane and relay can drive it without a host. *)

open Coalesce_core
open Coalesce_api
open V1

type ctx = {
  control : Control_plane.control;
  connect : log:(string -> unit) -> state:Attach.State.t -> Attach.config -> (Attach.t, Attach.ending) result;
      (** a channel to a sandbox's agent through its relay ({!Attach.connect}) *)
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  sw : Eio.Switch.t;
  epochs : Epoch.generator;  (** the run's: each attach takes its own *)
  me : Handle.t;
  server : string option;  (** the server's identity: whose sandboxes are ours (Control_plane.Owned) *)
  project : string;
  tasks : unit -> (Task_view.t Id.Map.t, string) result;
      (** the project's tasks, read now. What decides a sandbox's code reads
          them once, and not read is not "none" (rtfvdnq5) *)
  views : unit -> Task_view.t Id.Map.t;  (** the same, none if not read *)
  may_be_in_turn : Id.t -> bool;  (** the reconciler's question (no suspension mid-turn) *)
  code : unit -> Code.t option;  (** the project's mirror, if it has code *)
  expects_push : Task_view.t -> bool;  (** a host will push the task's round ({!Push_expected}) *)
  open_acp : task:Id.t -> conn:string -> epoch:Epoch.t -> send:(Yojson.Safe.t -> unit) -> receive:(unit -> Yojson.Safe.t option) -> on_gone:(unit -> unit) -> Acp.t;
      (** the ACP client over a new channel, with the host's callbacks; its
          request ids carry the attach's [epoch], so that a late answer to
          an earlier attach's request is never taken for this one's *)
  prepare : root:Id.t -> purpose:Sandbox_rules.purpose -> conn:string -> unit;
      (** before a channel's first message: the tools of the workstream's
          sessions registered (a relay replays their calls at once), an
          earlier run's turns over if [conn] is another agent *)
  on_link_end : root:Id.t -> ended:Sessions.ending -> Sessions.link -> string -> unit;
      (** the link is over (already marked so and forgotten), how, and why:
          what becomes of its sessions *)
  on_no_agent : root:Id.t -> purpose:Sandbox_rules.purpose -> unit;
      (** an attach found the sandbox's agent exited, or not there: no link
          was made, so no {!on_link_end} says so *)
  held_wait : float * float;
      (** after an attach held by its seed, the wait before the next: the
          first and the longest ({!Seed_hold.create}) *)
  on_attached : unit -> unit;  (** an agent became reachable *)
  log : string -> unit;
}

type t

val create : ctx -> t

(** The live link of the task's workstream, if any; otherwise [None], and
    an attach started in the background (one at a time per workstream):
    waiting for its sandbox to run if it should, connecting, the code
    seeded; {!ctx.on_attached} once reachable. Its code not given, it is not
    handed out, and the next attaches are further and further apart
    ({!Seed_hold}). *)
val link_for : t -> Id.t -> Sessions.link option

(** What is known of the code in a sandbox of [root]'s, [r] its record as
    read now (53fz0s4n). One that does not run has its hold forgotten, and
    its wait: nobody is trying to use it, and it is tried at once when it
    runs again. *)
val code_in : t -> root:Id.t -> Control_plane.record -> Seed_hold.known

(** The task's link asked for again (an attach that failed, a link lost), in
    the background as {!link_for}: if there is none, none is being attached,
    and its sandbox runs now. *)
val relink : t -> Id.t -> unit

(** What became of [prompt], a prompt's id as JSON, sent to the task's agent on
    [channel] by an attach that has ended: read now from the control plane
    ({!Control_plane.val-activity}), on the task's live link, if it is on that
    channel.
    - [`In_turn]: the agent has it, and has not answered.
    - [`Never_comes]: the agent does not have it, and everything the relay gave
      a seq to by then was handled here ({!Attach.handled}): its response was
      received before, or it never arrived (0pfknnrn). One read is enough.
    - [`Not_idle]: it cannot be told (no such link, its connection down or
      reopened, a failed read, messages still to be handled, a sandbox that has
      exited).

    With an image that does not name the prompts, what is said is the agent's,
    for all its sessions: [`In_turn], in a turn of any; [`Idle n], nothing of it
    runs, read on the connection [n] ({!Attach.connection}); [`Not_idle] also
    if something else runs. *)
val idle : t -> Id.t -> prompt:string -> channel:string -> [ `Never_comes | `Idle of int | `In_turn | `Not_idle ]

(** What [task]'s sandbox is for, as [me] sees the views: its own work
    ([Work]: a task of its own, or one it cannot see); for another's task,
    the visit owed there now ([Review] of its round, [Answer]), or [None]. Not whether
    it should run. A live link is handed out for it by this alone. *)
val purpose_in : expects_push:(Task_view.t -> bool) -> me:Handle.t -> Task_view.t Id.Map.t -> Id.t -> Sandbox_rules.purpose option

(** The base branch moving: the live links' sandboxes' copies brought up
    to date (only their upstream refs; the agent's work is never
    touched). *)
val follow_main : t -> unit

(** Before each prompt of a session of the workstream [root]'s own work
    (ckp0nwm0): [Ok ()] once every branch owed to its sandbox (a member's
    or a prerequisite's pushed work, as the seed's) is there at the
    mirror's head, brought in now if not; else [Error], why (an import
    refused, its git state unreadable, the mirror's fetch failed), for the
    prompt to be held. [Ok ()] with no code, or no live link of [root].

    What is owed is the mirror's. The board only decides a fetch first: a
    member or prerequisite recorded pushed by a host ([At_forge]) at a
    head the mirror's branch lacks. A fetch that answered decides (a
    branch gone from the forge, merged or deleted, is not owed); a (task,
    head) it still lacked is recorded, and only that pair is not fetched
    for again in this run (a new round's head fetches again); a task gone
    from the views is forgotten, so the record is bounded by the tasks. A
    fetch that failed is an [Error], as is one not tried because the last
    failed ({!Code.fetch}'s backoff, the mirror's, so every workstream's).

    A sandbox's code is changed by one fiber at a time: this, and the
    attach's and the follow's seeds, under one lock per sandbox. *)
val owed_in : t -> Id.t -> (unit, string) result
