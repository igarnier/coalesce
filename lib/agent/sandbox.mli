(** The reconciler of a principal's sandboxes (SPEC §10.4, Sandboxes):
    it makes the control plane ({!Control_plane}) match what the rules
    ({!Sandbox_rules}) want, pass after pass.

    Its state is its own (w32dh5ga): one is made by {!run}, which keeps it
    for as long as it runs. What it keeps: the settings it runs with
    (followed when they change: [current]), why it creates nothing any
    more (a sandbox came with open egress that the control plane had not
    announced), the visits it serves now, and the kept volumes it found
    collectable (since when). It stops or destroys only this server's
    sandboxes ({!Control_plane.Owned}).

    **Its problems' invariant** (fzjz78pg): every problem of a sandbox
    this host runs is said on one task. A work sandbox's on its
    workstream's carrier (its root if ours, else our first open member in
    task-id order), with its told marks there; a task that carries no more
    has its marks taken back without a "cleared" note (the problem moved,
    it was not fixed), and the new carrier says it once. A visit's on the
    visited task, once per host run and round, in memory (no told mark on
    another's task). *)

open Coalesce_core
open Coalesce_api
open V1
open Control_plane

type config = {
  project : string;
  agent : string;  (** the control plane's agent kind: "claude", "mock" *)
  credentials : string list;  (** variables the control plane supplies as secrets *)
  settings : Ceiling.settings;
      (** under the operator's ceilings (d1pma4vc): the image (the control
          plane's default if none; refused: no sandbox is created), whether
          sandboxes whose egress is not an allow-list are kept, and the hosts
          they may reach besides the model API (abscind's egress.allow) *)
  model : string option;  (** the model sessions start on (the spec's [model]); none or "default": the agent's own *)
  interval : float;  (** seconds between passes without events *)
  collect_volumes : bool;
      (** the agent host destroys the kept volumes it finds collectable;
          without it, it only reports them (xjqryv5a) *)
}

(** What the collector decides for one of this server's kept volumes:
    collected, for a reason (once it has held), or kept, and why. *)
type verdict = Collect of reason | Keep of string

(** The collector's own verdict (the function each pass uses), for a
    listing ([coalesce agent volumes]): no session known, nothing acted
    on, the visits served given; read-only (no memory of earlier passes
    is touched). [Error ()]: a read failed. *)
val listing_verdict :
  client:Coalesce_client.Client.t ->
  project:string ->
  me:Handle.t ->
  reviews:Id.Set.t ->
  answers:Id.Set.t ->
  Coalesce_api.Workstreams.t ->
  record ->
  (verdict, unit) result

(** Kept volumes: not looked at, reported (what would be destroyed, and
    why), or collected. *)
type collect_mode = [ `Off | `Report | `On ]

(** The memory of the kept volumes found collectable: each one's reason,
    and since when it has held. A volume is destroyed only once its reason
    has held [collect_hold] seconds (default 600), over two passes at
    least, and at most 3 a pass. *)
type collecting

val collecting : unit -> collecting

(** The visit sandboxes' problems said, in memory (fzjz78pg): a run keeps
    its own; a caller that runs single passes and wants it kept across
    them (tests) passes one to {!run}. *)
type visit_said

val visit_said : unit -> visit_said

(** The outages of the control plane's [GET /v1/info] (g9sbk5yf), in
    memory, a run's (a caller running single passes passes one to {!run}).
    The invariant: each outage of /v1/info that the host sees is told to
    its sponsor once, at most once an hour, with its end. An outage is a
    streak of passes whose read fails (a 404 is no outage: the control
    plane announces nothing, and each spec's [require] holds); its first
    failure posts a message on the project log (an agent's message there
    reaches its sponsor, §6.2), unless one was posted less than an hour
    before, on {!run}'s clock (a flapping control plane is told once an
    hour at most); a told outage's end posts that it is over.
    Each failing pass creates nothing and is logged. *)
type info_outage

val info_outage : unit -> info_outage

(** Step 3.0's shadow's gate on a destroy: {!Shadow.collect}, closed over
    the host's reads. *)
type gate = {
  collect : root:Id.t -> destroy:(unit -> (unit, string) result) -> Shadow.collected;
  keep : root:Id.t -> turn:int option -> suspended:bool -> Shadow.hold;  (** SH-1: what holds [root]'s sandbox ({!Shadow.keep}) *)
  candidate : root:Id.t -> bool;  (** the last pass found it collectable: tried (else not, and no read) *)
  sweep : unit -> Id.t option;  (** SH-2: the slot whose sandbox is made on its kept volume, to be read *)
}

(** The host's access is gone (SPEC §1.3, pxeh5qns): every sandbox it runs in
    the project is suspended, its turn in progress ended. *)
module Cut_off : sig
  type request

  (** What is left, by id: the sandboxes that may still run (a suspend that
      failed or wasn't answered; by its key, one whose create wasn't answered
      and that never was listed), and those that can't be stopped from here (a
      control plane without suspend, and not ours by their label). Not
      [listed]: the control plane never said which there are. *)
  type left = { listed : bool; may_run : string list; not_ours : string list }

  (** Tried again [every] 5 seconds until nothing may run, [within] 5 minutes. *)
  val create : ?every:float -> ?within:float -> unit -> request

  (** Ask for it, and wait for what it leaves. The {!val:run} it was given to
      ends its pass, whatever that waits for, and reconciles no more. It is
      that [run] which answers: without one, nothing does. *)
  val now : request -> left
end

(** Reconcile until [sw] ends (or once, with [once]; [dry_run]: only say
    what a pass would do). [wake] (capacity 1) lets the caller ask for a
    pass; [busy] and [attached] say which tasks have a session in a turn,
    or open (see {!Sandbox_rules.desired_ws}); [code]: the project has code the host
    pushes (a done task's sandbox stays until its work is exported);
    [ended]: a visit on that task given up by the host (no sandbox for it
    until something new is owed there); [push]: whose rounds a host will
    push (the host's own, shared with its sessions; else one read from
    [client]), refreshed each pass; [current]: the settings now, followed
    when they change. [code_in]: what is known of the code in a sandbox of
    the root's ({!Attach_links.code_in}; by default nothing), and
    [held_said]: how long it cannot be given before it is said as a problem
    of the sandbox (default 10 minutes, 53fz0s4n). [start_waits]: the waits
    after resumes and creates that fail ({!Start_hold.create}, by default
    {!Start_hold.default_waits}); the end of one brings a pass. [cut_off]: once
    asked, everything is suspended, and [run] returns. [start_takes]: how
    long a create or a resume without an answer may go on at the control plane
    (default 10 minutes): so long, a cut-off counts it as one that may run.
    [collecting]: for a caller that runs single passes
    and wants the memory kept across them (tests); a run otherwise keeps
    its own. Marks (model.md's A11; 80f2dfbq, 7b2a; always since B1a): a
    work sandbox that makes a new volume (none under its key) on a root
    with no mark writes
    {!Coalesce_api.Host_needs.first_mark} first (clean at turn 1), through
    [client] marked as the host's; refused, or the root being collected
    or reset, nothing is made that pass. A root with a mark, a recreate,
    the sweep's make and a leftover volume write none. *)
val run :
  ?gate:gate ->
  ?collect:collect_mode ->
  ?collect_hold:float ->
  ?collecting:collecting ->
  ?visit_said:visit_said ->
  ?info_outage:info_outage ->
  ?recreates:Recreate_log.t ->
  ?log:(string -> unit) ->
  ?once:bool ->
  ?dry_run:bool ->
  ?busy:(Id.t -> bool) ->
  ?attached:(Sandbox_rules.slot -> bool) ->
  ?code:(unit -> bool) ->
  ?ended:(Task_view.t -> bool) ->
  ?code_in:(root:Id.t -> record -> Seed_hold.known) ->
  ?held_said:float ->
  ?start_waits:float list ->
  ?push:Push_expected.t ->
  ?wake:unit Eio.Stream.t ->
  ?current:(unit -> config) ->
  ?cut_off:Cut_off.request ->
  ?start_takes:float ->
  sw:Eio.Switch.t ->
  clock:[> float Eio.Time.clock_ty ] Eio.Resource.t ->
  client:Coalesce_client.Client.t ->
  control:control ->
  config ->
  unit

(** For tests only: a pass's pure steps (xcg7qn0k). *)
module For_tests : sig
  (** Whose each sandbox is, a key ours when it is one of [views]' tasks'
      (a workstream's, a review's or an answer's of this principal); with
      the records ours or adoptable. *)
  val classify :
    server:string option ->
    project:string ->
    me:Handle.t ->
    Task_view.t list ->
    record list ->
    [ `Ours of Owned.t | `Adoptable of Owned.Adoptable.t | `Not_ours of record ] list * record list

  (** The tasks a plan acts on. *)
  val acted : Sandbox_rules.action list -> Id.Set.t
end

(** Whether a revision of the project wakes a pass: not this host's own
    writes of its value (O14: op ["host"], by [me]); anything else does
    (another host's, a person's operation, a push). *)
val wakes : me:Coalesce_core.Handle.t -> Coalesce_api.V1.Live.revision -> bool
