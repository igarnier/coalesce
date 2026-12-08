(** Stopping a principal's sandboxes when its access to the project is gone
    (SPEC §1.3, pxeh5qns: removed, made a viewer, disabled, its token revoked):
    nothing it runs there may go on, a turn in progress included. They are
    suspended, and kept: someone else may take the work over.

    It asks the control plane only. The board refuses the principal by then, so
    what is needed to tell its sandboxes is given at the start. *)

open Coalesce_core

type t

(** [server]: the server's identity, by which a sandbox is ours; [None]: none is
    (an older server). [start_takes]: for how long a start without an answer may
    still be done by the control plane (default 10 minutes). *)
val make :
  ?start_takes:float ->
  now:(unit -> float) ->
  control:Control_plane.control ->
  server:string option ->
  project:string ->
  me:Handle.t ->
  log:(string -> unit) ->
  unit ->
  t

(** A create (by its key) or a resume (by its id), run: until it has an answer,
    what it starts is looked for by {!stop}. Ended before, or not answered, it
    stays so for [start_takes]. *)
val starting :
  t -> [ `Create of string | `Resume of string ] -> (unit -> ('a, Control_plane.start_error) result) -> ('a, Control_plane.start_error) result

(** One try for each of [records] that runs: what may still run is for the next
    pass. [dry_run]: only said. *)
val pass : dry_run:bool -> t -> string -> Control_plane.record list -> unit

(** What is left, by id: the sandboxes that may still run (a suspend that
    failed or wasn't answered; by its key, one whose create wasn't answered
    and that never was listed), and those that can't be stopped from here (a
    control plane without suspend, and not ours by their label). Not
    [listed]: the control plane never said which there are. *)
type left = { listed : bool; may_run : string list; not_ours : string list }

(** Nothing more to do from here: listed, and none may run. *)
val settled : left -> bool

(** In the host's log: the board refuses it. *)
val say_left : (string -> unit) -> left -> unit

(** Every sandbox of the principal in the project: tried again [every] 5 seconds
    until none may run, [within] 5 minutes. *)
val stop : ?every:float -> ?within:float -> clock:[> float Eio.Time.clock_ty ] Eio.Resource.t -> t -> left

(** {1 Asked of a running reconciler} *)

type request

val request : ?every:float -> ?within:float -> unit -> request

(** Ask for it, and wait for what it leaves. The {!Sandbox.run} it was given to
    ends its pass, whatever that waits for, and reconciles no more. It is
    that [run] which answers: without one, nothing does. *)
val now : request -> left

(** Returns once it is asked for. *)
val asked : request -> unit

(** {!stop}, its result the request's. *)
val serve : clock:[> float Eio.Time.clock_ty ] Eio.Resource.t -> t -> request -> unit
