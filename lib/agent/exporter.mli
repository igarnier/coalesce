(** The work of the agent host's workstreams out (SPEC §10.4, Code, Pull
    requests): exported from a sandbox, checked and pushed through the
    mirror, then its pull request opened or updated and the round recorded.
    Over an explicit context: no reference back into the host. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type ctx = {
  client : C.t;
  project : string;
  server : string;  (** the coalesce server's URL, for links back to a task *)
  me : Handle.t;
  control : Sandbox.control;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  forge : (url:string -> (Coalesce_forge.Forge.t, string) result) option;
  code : unit -> Code.t option;  (** the project's mirror, if it has code *)
  labels : Id.t -> (string * string) list;  (** a workstream's sandbox's labels *)
  views : unit -> Task_view.t Id.Map.t;
  feedback : Task_view.t -> string -> unit;
      (** for the task's agent, which is resumed with it (a failed push) *)
  log : string -> unit;
}

(** The host's exporter: its context, and the lock of each workstream. *)
type t

val create : ctx -> t

(** In review, its round not pushed yet ([host.export_round]). *)
val submitted : Task_view.t -> bool

(** The round of a submitted task pushed ("open"), or not ("failed"): then,
    read again first (a stale view must not undo a push), it is withdrawn
    from review and its agent told ([ctx.feedback]). A failure that cannot
    be checked marks nothing. *)
val set_review : ctx -> Task_view.t -> string -> unit

(** Export, push, and open or update the pull requests of the workstream
    of [root]: its principal's tasks below it that are done and not
    exported, or submitted; when its sandbox runs. One at a time per
    workstream (after a turn, and from the loop: never the same work twice
    at once). *)
val export_root : t -> Id.t -> unit
