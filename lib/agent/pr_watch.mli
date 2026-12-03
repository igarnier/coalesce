(** A task's pull request, observed at the forge (80f2dfbq, B3; model
    1.1: [pr] is observed, never owned): the newest change of its branch
    [coalesce/<task>], in any state ({!Coalesce_forge.Forge.t.changes}).

    One read per task, cached for the host's run, so that the reads stay
    bounded:
    - a merge, final, is kept per (task, head): read again only once the
      task's head changes (new work pushed);
    - an open change, a closed one (a person may reopen it, then merge
      it), or none, is read again once [cadence] has passed (a person's
      merge must be seen: SH-4 settles on it, and F-4 must not take a merge
      for a deleted branch);
    - a failed read is not kept: not known this time, read again next time.
    With no forge configured, or no repository: not asked. *)

open Coalesce_core
open Coalesce_api
open V1

type t

(** [cadence]: seconds before an open change, or none, is read again (the
    forge follower's: 2 minutes by default). *)
val create : ?cadence:float -> Workstream.t -> clock:float Eio.Time.clock_ty Eio.Resource.t -> t

(** The task's pull request, at [head] (the head its typed value names:
    a final state is kept for it). [gone]: whether its branch was just
    read gone at the forge ([true]) or there ([false]); absent, not read.
    From the first read gone on, an open change, a closed one or none kept
    from before is read again, once (F-4 decides on a read made after the
    branch was seen gone: 03c21c6, coalesce-e8's point 1); a read after it
    is kept as usual, within [cadence]. Seen there again, that ends. *)
val observe : ?gone:bool -> t -> Task_view.t -> head:Hosted.head -> Host_needs.Pr_obs.t Host_needs.seen

(** A change just found or opened for the task (F-2's open-or-find), kept
    as read now, so that the next pass reads it open (coalesce-e8's point 3
    on B3's plan). *)
val record : t -> Id.t -> Coalesce_forge.Forge.change -> unit

(** The change's observation (its state, url and head). *)
val obs_of_change : Coalesce_forge.Forge.change -> Host_needs.Pr_obs.t
