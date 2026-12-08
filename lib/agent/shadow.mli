(** The typed comparison (g028244k's model §6; 80f2dfbq): each pass, the
    host's comparison (Host_needs) over every slot in its scope, written to
    the typed value. Its writes, in the world's order: [Occupants] first,
    then the updates, then [Compared] once every update was taken. Since
    B1b it holds and collects the volumes; since B2b-1 its comparisons
    decide every export. The other says are logged, not posted, until B4;
    where the typed rules and today's still disagree, a log line, said
    once. *)

open Coalesce_core

type t

(** [file]: where the sandboxes whose turns are not known are kept (A9's
    second case: after a start whose state file was missing or
    unreadable, each sandbox then running, until it is seen stopped once).
    [state_read]: {!Host_state.read} at this start. *)
val create : file:string option -> state_read:bool -> log:(string -> unit) -> t

(** The sandboxes not compared for now, their turns not known (by key). *)
val unknown_turns : t -> string list

(** A task's pull request, observed at the forge ({!Pr_watch.observe}),
    at the head its typed value names (80f2dfbq, B3). *)
type pr_source = ?gone:bool -> Coalesce_api.V1.Task_view.t -> head:Hosted.head -> Coalesce_api.Host_needs.Pr_obs.t Coalesce_api.Host_needs.seen

(** Not asked: no forge, or a test's. *)
val no_pr : pr_source

(** Merged by a person, at the head the observed pull request was merged
    at, for a task waiting or at the forge: what SH-4's [settled] reads as
    merged. *)
val merged_of : ?gone:bool -> pr:pr_source -> Coalesce_api.V1.Task_view.t -> Hosted.head option

(** Where a pass reads the project's code (80f2dfbq, B1a):
    - [No_repository]: the project's configuration names none (its
      [repository] absent): no task has a branch, at a forge or pending;
    - [Mirror c]: its mirror;
    - [Not_ready why]: a project with one whose mirror is not there, or its
      configuration not read: nothing about the code is known.
    Private: [No_repository] comes only from {!source_of_project}, never
    from a failure. *)
type source = private No_repository | Mirror of Code.t | Not_ready of string

(** From the project's configuration as read ([Error]: [Not_ready]) and,
    when it names a repository, its mirror ([mirror]'s error:
    [Not_ready]). *)
val source_of_project :
  (Coalesce_api.V1.Project_info.t, string) result -> mirror:(Coalesce_api.V1.Project_info.repository -> (Code.t, string) result) -> source

(** A mirror ready ([Mirror]), and a source not known ([Not_ready]). *)
val of_mirror : Code.t -> source

val not_ready : string -> source

(** The mirror, if any. *)
val mirror_of : source -> Code.t option

(** A member's forge observation: its branch at the forge, its pull
    request as [pr] answers once the branch is read (given back too), with
    the head it was merged at, and, for a task waiting at [waiting], where
    that head is (L1), from [code]'s mirror once [fetched]. No repository:
    no branch, the waiting head nowhere (seen). Not known when the source
    is not ready or after a failed fetch. The one host function for it:
    every field the world fills, this fills too. *)
val member_forge :
  code:source ->
  fetched:(unit, string) result ->
  pr:(Hosted.head option Coalesce_api.Host_needs.seen -> Coalesce_api.Host_needs.Pr_obs.t Coalesce_api.Host_needs.seen) ->
  waiting:Hosted.head option ->
  Id.t ->
  Coalesce_api.Host_needs.member_forge * Coalesce_api.Host_needs.Pr_obs.t Coalesce_api.Host_needs.seen

(** A task's observation for its needs (80f2dfbq, B2a; cc15e6d4, item 2):
    the one host function that fills {!Coalesce_api.Host_needs.observed},
    as {!member_forge} fills a member's forge. Its forge branch and
    where its waiting head is are {!member_forge}'s; its pull request today's
    fields'
    ([host.pr], [host.pr_outcome]: merged at the head pushed, closed, open
    while a URL is recorded, else none open), until B3; the repository's
    wait ([forge]) and whether a forge is configured ([has_forge]) the
    caller's. Every field the world model fills, this fills too: the world
    must never test needs with more than the host gives them. [fetched],
    the pass's one fetch, is forced only for a task whose rows read the
    forge (waiting, or at the forge); any other's forge fields are not
    asked, which its rows never read (80f2dfbq, B2b-2c). *)
val observed :
  ?notice_after:float ->
  ?pr:pr_source ->
  code:source ->
  fetched:(unit, string) result Lazy.t ->
  forge:[ `Answering | `Waited_for ] ->
  has_forge:bool ->
  now:Timestamp.t ->
  slot:Coalesce_api.Host_needs.slot_observed ->
  Coalesce_api.V1.Task_view.t ->
  Coalesce_api.Host_needs.observed

(** What SH-1 asks of a sandbox ({!keep}). *)
type hold =
  | Hold  (** kept running, or started again, whatever is wanted otherwise *)
  | As_it_is  (** suspended, not judged yet: neither started again nor removed for this *)
  | Free

(** SH-1's hold (7a): a running sandbox of this host's, on [root] whose
    mark is now at [turn] ([None]: no mark), is kept unless the last
    comparison of this run found the slot releasable at that very turn:
    clean, or nothing of this host's to write, export or mark, only
    another owner's unsettled member left. Before any comparison: kept.
    One that is suspended is started again only once a pass of this run
    found something to read there ({!Coalesce_api.Host_needs.wakes},
    qvrt4rt7), and a way to read it: not while the project's code is not
    ready, nor once three reads of its status failed since its last turn (one
    that finds a turn running has not failed). A new turn, or a host started again, tries again. *)
val keep : t -> root:Id.t -> turn:int option -> suspended:bool -> hold

(** Whether the last pass found [root]'s slot collectable: the collector
    tries only those (and a collecting mark, to finish it), so that a
    volume the typed rules keep costs no read (coalesce-e8 on 958333b).
    {!collect} checks again on its own fresh read before [Collecting]. *)
val candidate : t -> Id.t -> bool

(** SH-2, the sweep: the root whose sandbox should be made, on its kept
    volume, to be read; one at a time. *)
val sweep : t -> Id.t option

(** Ask for a pass now (a turn's end, an export's outcome). *)
val poke : t -> unit

(** Until the next pass is due: [interval], or a poke. *)
val wait : t -> clock:_ Eio.Time.clock -> interval:float -> unit

(** The markless slots of [me]'s scope now, as a pass reads them (A11's
    check: none, but a volume left from before the typed value or made
    outside coalesce; 80f2dfbq, 7b2). *)
val markless :
  ?pr:pr_source ->
  client:Coalesce_client.Client.t ->
  control:Control_plane.control ->
  project:string ->
  me:Handle.t ->
  code:source ->
  fetch:(unit -> (unit, string) result) ->
  unit ->
  (Coalesce_api.Host_needs.markless, string) result

(** What the task rows act through (80f2dfbq, B2b-2a), the host's
    exporter and forge: the repository's backoff (W-4), whether a forge is
    configured (F-2), the clock, W-1's push of the mirror's pending ref (at
    that head only), and W-2's and R-2's posts ([true] once posted; the told
    mark is the pass's write after it). *)
type rows = {
  forge : unit -> [ `Answering | `Waited_for ];
  has_forge : bool;
  now : unit -> Timestamp.t;
  notice_after : float;
  push : Coalesce_api.V1.Task_view.t -> Hosted.head -> unit;
  pull_request : Coalesce_api.V1.Task_view.t -> Hosted.head -> unit;
  say : Coalesce_api.V1.Task_view.t -> pr:Coalesce_api.Host_needs.Pr_obs.t Coalesce_api.Host_needs.seen -> Coalesce_api.Host_needs.saying -> bool;
}

(** Nothing acted on: the forge answering, none configured, no push, no
    post (a test's pass). *)
val no_rows : rows

(** One pass. [busy root]: a turn this run, or an earlier one, still
    awaits in [root]'s sandbox (the host's [may_be_in_turn]).
    [earlier_turn ()]: any earlier run's turn still awaited, for a slot no
    task's rule gives any more. [code]: where the code is read ({!source}:
    with no repository, a running sandbox reads as no branches; not ready,
    nothing compared); [fetch] fetches it, called at most once a pass and only if
    a forge branch is read; failed, every forge branch is not known.
    [export ~root items]: the exports a comparison decided, once its writes
    are taken, each [(task, h, n)] at the head [h] its status read gave and
    the mark's turn [n] (80f2dfbq, B2b-1: the typed rules decide every
    export; the host gives {!Exporter.export_tasks}); the mark stays dirty,
    so the next comparison decides again until the head pushed is
    recorded. [after_status]: a test's hook, called with a slot's root once
    its status is read, before its writes. [refuse]: a test's, a write of
    those updates on that task taken as refused (not sent), as a 429 or a
    5xx would be. Never raises; what fails is logged. *)
val pass :
  ?after_status:(Id.t -> unit) ->
  ?refuse:(Id.t -> Hosted.update list -> bool) ->
  ?changed:(unit -> unit) ->
  ?export:(root:Id.t -> (Coalesce_api.V1.Task_view.t * Hosted.head * int) list -> unit) ->
  ?rows:rows ->
  ?pr:pr_source ->
  t ->
  client:Coalesce_client.Client.t ->
  control:Control_plane.control ->
  project:string ->
  me:Handle.t ->
  code:source ->
  fetch:(unit -> (unit, string) result) ->
  busy:(Id.t -> bool) ->
  earlier_turn:(unit -> bool) ->
  unit

(** {1 The collection's protocol (model 2.3)} *)

type collected = [ `Destroyed | `Kept of string | `Unfinished of string ]

(** The four steps around a work volume's destroy, the typed collector's
    alone since 80f2dfbq's B1b: on fresh reads, [collectable] on the clean
    mark at turn n, then [Collecting n]; a re-read (a fresh listing, views
    and fetch): a sandbox made on the volume, or a member unsettled, gives
    [Not_collected]; an input not known leaves the mark collecting
    ([`Unfinished]); else [destroy ()], then [Collected n]. A collecting
    mark (a stop's) goes straight to the re-read. The volume has no running
    sandbox (one on it gives the collection up), so no busy read is
    needed here. [stop_after]: a test's, returns after that step. *)
val collect :
  ?stop_after:int ->
  ?pr:pr_source ->
  t ->
  client:Coalesce_client.Client.t ->
  control:Control_plane.control ->
  project:string ->
  me:Handle.t ->
  code:source ->
  fetch:(unit -> (unit, string) result) ->
  root:Id.t ->
  destroy:(unit -> (unit, string) result) ->
  collected

(** [Not_collected turn] on [root]: a collecting mark whose volume is in
    use, or that the collector no longer judges (not this server's, its
    root gone). *)
val give_up_collection : client:Coalesce_client.Client.t -> project:string -> root:Id.t -> turn:int -> (unit, string) result
