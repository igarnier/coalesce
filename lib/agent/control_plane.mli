(** A sandbox control plane's API v1 (abscind's), as the agent host uses
    it (SPEC §10.4, Sandboxes): its records, the labels and keys coalesce
    gives them, and its calls.

    Which server a sandbox is decides what may be done to it (bcne8w4x):
    {!Owned.classify} is the only way to an {!Owned.t} (and {!put}'s
    [Created], what that call just made); {!delete} takes one, and
    {!suspend} a {!Suspendable.t}. Nothing that takes a bare id stops or
    destroys a sandbox. *)

open Coalesce_core

(** A sandbox's state (rgt4g15b), as abscind's control reports it (at
    764a499): creating, running, paused, exited, deleting; anything else
    passes through ([Unknown]: Podman's "unknown", or a later state), which
    the host leaves alone. Paused without [suspended] is never broken:
    paused outside control, or a resume in progress. [Gone] is ours, never
    sent by control: a kept volume's record, with no sandbox behind it
    ({!record_of_volume}); [of_string] never gives it ("gone" from control
    would be [Unknown "gone"]). *)
module State : sig
  type t = Creating | Running | Paused | Exited | Deleting | Gone | Unknown of string

  val of_string : string -> t
  val to_string : t -> string

  (** Running, and nothing else (an attach, an export, a reset's check). *)
  val is_running : t -> bool
end

(** A sandbox's egress: an unknown one is never taken for an allow-list. *)
module Egress : sig
  type t = Open | Allowlist | Unknown of string

  val of_string : string -> t
  val to_string : t -> string

  (** An allow-list, and nothing else: what skips approvals (§10.4). *)
  val confined : t -> bool
end

(** A problem's kind (rgt4g15b): those abscind's control raises (at
    c31bdfa), and any other ([Unknown], a later kind), kept by name. *)
module Problem_kind : sig
  type t =
    | Egress_refused
    | Egress_refused_more
    | Proxy_down
    | Proxy_detached
    | Proxy_dns
    | Proxy_token_lost
    | Ca_replaced
    | Egress_policy_invalid
    | Egress_policy_unread
    | Egress_policy_stale
    | Log_unbounded
    | Model_credential_rejected
    | Model_quota
    | Not_seeded
        (** The host's own, in no record: the code cannot be given to the
            sandbox, so no session starts in it (53fz0s4n) *)
    | Unknown of string

  val of_string : string -> t
  val to_string : t -> string

  (** From a problem's key: its kind, then [":"] and its subject, if any. *)
  val of_key : string -> t

  (** The kinds that the host fixes by itself, recreating the sandbox on
      its volumes (w22czbnj): its own type, so that a
      recreate for another kind cannot be written. *)
  type recreatable = Token_lost | Ca_replaced | Policy_invalid | Log_unbounded

  val of_recreatable : recreatable -> t

  (** Whether it stops the agent's work ([Token_lost], [Ca_replaced],
      [Policy_invalid]: recreated at once, also in a turn), or not ([Log_unbounded]: only when idle). *)
  val urgent : recreatable -> bool

  (** Who acts on a kind: the one classification, for the problems'
      report and the reconciler's plan alike.
      - [Needs_person]: the agent's work stops until a person acts (the
        proxy down, or resolving no names, a policy the proxy cannot read, the model's credential
        or quota): the sponsor is told, and again when it clears;
      - [Recreate k]: a recreate fixes it, and the host does it; the
        sponsor hears only if it comes back within the period;
      - [Note_only]: the rest (a host refused, a stale policy, a kind not
        known yet): notes on the task, as it appears and clears. *)
  type handling = Needs_person | Recreate of recreatable | Note_only

  val handling : t -> handling
end

(** What went wrong for a sandbox (abscind's [problems]): [pkey] is its
    kind and subject, stable while it lasts; [message] is for a person;
    [count], how many times control found it since it appeared. *)
type problem = { pkey : string; pkind : Problem_kind.t; message : string; count : int option }

(** How a sandbox's agent ended: {!Exit_status}. *)
module Exit_status = Exit_status

type record = {
  id : string;
  key : string option;
  state : State.t;
  detail : string;
  exit_status : Exit_status.t option;
  egress : Egress.t;
  labels : (string * string) list;
  problems : problem list;
  suspended : string option;
      (** "stop" or "pause": set aside on purpose (abscind's suspend), not
          crashed, and nothing runs in it; [None] otherwise, and for one that
          runs or whose state is not known, whatever its record says
          (n2epk78x) *)
  created : string option;
      (** its [createdAt], as given: tells a sandbox from one made again
          under the same key, which has the same id (53fz0s4n) *)
  agent : string option;
      (** the agent it runs ([claude], [vibe], [mock]), as the control plane
          says: how the host knows its own tools there (ye1r8bv2) *)
}

(** {1 Labels and keys} *)

val label_server : string
val label_project : string
val label_task : string
val label_principal : string
val label_review : string
val label_answer : string

(** The labels of a sandbox of [me]'s in [project] (and for [task]): what
    it is created with ([server], this server's identity, when known) and
    listed by. Listed without the server's label, so that one made before
    it is found and classified. *)
val labels : ?server:string -> project:string -> me:Handle.t -> ?task:Id.t -> unit -> (string * string) list

val key : project:string -> Id.t -> string

(** A review's, one per round (s1f4mb1t). Without [round]: as they were named
    before, which no round's is. *)
val review_key : project:string -> me:Handle.t -> ?round:int -> Id.t -> string

(** The round a review's sandbox is for, from its key; [None] for one made
    before the key had it. *)
val review_round : record -> int option

val answer_key : project:string -> me:Handle.t -> Id.t -> string

(** A task's own keys: its workstream's, and [me]'s visits'. For what was
    made before the server's label: a review's without its round. *)
val task_keys : project:string -> me:Handle.t -> Id.t -> string list

val task_of : record -> Id.t option
val is_review : record -> bool
val is_answer : record -> bool

(** A visit's sandbox (a review's or an answer's): someone else's task. *)
val is_visit : record -> bool

(** {1 Whose sandboxes} *)

(** This server's: it carries its identity (label coalesce.server). *)
module Owned : sig
  type t

  val record : t -> record

  (** Unlabelled, made before the label, under one of our own tasks' keys:
      used, never stopped or destroyed by the reconciler. Made only by
      {!classify}. *)
  module Adoptable : sig
    type t

    val record : t -> record
  end

  (** Ours (this server's identity), adoptable (unlabelled: made before the
      label, under one of our own tasks' keys, [own_key]: used, never
      stopped or destroyed), or not ours (another identity, or unlabelled
      under a key not ours: left alone). With [server] [None] (an older
      server) nothing is ours. *)
  val classify :
    server:string option -> own_key:(string -> bool) -> record -> [ `Ours of t | `Adoptable of Adoptable.t | `Not_ours of record ]

  (** A person's deliberate reset ([coalesce agent reset], xjqryv5a) of a
      sandbox made before the label under one of our own tasks' keys: the
      one way from an adoptable sandbox to {!delete} or {!destroy}. Only
      {!classify} makes an {!Adoptable.t}, so another server's sandbox, or
      an unlabelled one under a key not ours, cannot reach them. *)
  val for_reset : Adoptable.t -> t
end

(** What may be suspended: ours; or, cut off from the board (no task to
    check a key against), an unlabelled sandbox under the project's keys.
    That second case can suspend another server's sandbox made before the
    label, of a project with the same id: deliberately (a principal cut off
    must have its agents stopped, a suspension keeps everything), and only
    while unlabelled sandboxes of the project remain. Never deleted for
    it: {!delete} takes an {!Owned.t}.

    One made by [cut_off] is forced: its turn in progress ends. One made by
    [of_owned] never is (pxeh5qns). *)
module Suspendable : sig
  type t

  val of_owned : Owned.t -> t
  val cut_off : server:string option -> project:string -> record -> t option
  val record : t -> record
  val forced : t -> bool
end

(** Of [records], those this server may use: its own, and the adoptable. *)
val usable : server:string option -> own_key:(string -> bool) -> record list -> record list

(** {1 Calls} *)

type control

(** [deadline]: a request's, in seconds (default
    {!Coalesce_request.Deadline.request}); [sandbox_deadline]: that of one
    that makes, deletes, suspends or resumes a sandbox (default [deadline] if
    given, else {!Coalesce_request.Deadline.sandbox}); a file's transfer has
    {!Coalesce_request.Deadline.file}. *)
val control :
  ?deadline:float ->
  ?sandbox_deadline:float ->
  ?log:(string -> unit) ->
  sw:Eio.Switch.t ->
  net:[> [> `Generic ] Eio.Net.ty ] Eio.Net.t ->
  base:string ->
  token:string ->
  unit ->
  control
(** [log]: where a listing says what it skipped (default stderr). *)

(** Its URL and token (for an attach to a sandbox's relay). *)
val base : control -> string

val token : control -> string

(** The sandboxes carrying all of [labels]. *)
val list : control -> labels:(string * string) list -> (record list, string) result

(** A task's sandboxes this server may use (attach, seed, export). *)
val of_task : control -> server:string option -> project:string -> me:Handle.t -> Id.t -> (record list, string) result

(** A sandbox's volumes as the control plane keeps them (GET /v1/volumes):
    kept by a deletion with keepVolume, or in use by its sandbox. *)
type volume = { vid : string; vkey : string; vlabels : (string * string) list; in_use : bool }

val volumes : control -> labels:(string * string) list -> (volume list, string) result

(** A kept volume as the record of its sandbox (id, key, labels), to be
    classified ({!Owned.classify}) like one. *)
val record_of_volume : volume -> record

(** A visit's volume, by its labels or its key's shape: the one test for
    the shadow's sweep (A6: no work, never swept). *)
val is_visit_volume : volume -> bool

(** The control plane's egress policy (GET /v1/info); [None] if it does
    not have that route (404, g9sbk5yf) or
    not say. *)
val egress : control -> (string option, string) result

(** What it offers (GET /v1/info, GET /v1/images), for the host's lease. *)
val offers : control -> (Coalesce_api.V1.Offers.t, string) result

type put_result =
  | Created of Owned.t  (** made by this call, with our labels: ours *)
  | Existing of record  (** already there under that key: classify it *)
  | Unreadable of string
      (** there under that key, but its record cannot be read (why): not a
          failed creation; left alone, said once (coalesce-4c) *)
  | Conflict of string
  | Egress_refused of string
      (** the spec required "allowlist" egress, which this sandbox would not
          get: why, for a person *)

(** Why a sandbox was not started, by a create or a resume (6qbky6sc), each
    with the text for a person. *)
type start_error =
  | Start_failed of string  (** control tried, and it failed (5xx): its container did not start, or its agent was not ready *)
  | Start_refused of string  (** refused as asked (4xx): nothing was started *)
  | Not_answered of string  (** no answer, none that can be read, or a [504] (what it did is not known): it may have been started *)

val start_error : start_error -> string

(** Create the sandbox of [key] unless it exists (idempotent). *)
val put : control -> key:string -> Yojson.Safe.t -> (put_result, start_error) result

(** Set it aside (abscind's suspend, mode stop: volumes kept, surviving
    restarts). During a turn, refused by control unless it is
    {!Suspendable.forced}. [`Unsupported] from a control plane without it;
    [`Unfinished] for a sandbox whose creation didn't finish (n2epk78x): it may
    run, and can only be deleted or made again. *)
val suspend : control -> Suspendable.t -> (unit, [ `Failed of string | `Unfinished of string | `Unsupported ]) result

(** Bring a suspended sandbox back (ours or adoptable). *)
val resume : control -> string -> (unit, start_error) result

(** Delete it (idempotent), its volumes kept: a sandbox recreated for the
    same key reuses them. *)
val delete : control -> Owned.t -> (unit, string) result

(** A deletion not done, by what its answer says of the volumes (n2epk78x). *)
type delete_error =
  | Delete_failed of string
      (** a [4xx], or a [500] (its container could not be removed, and the
          volumes go last): this request touched no volume. It says nothing
          of an earlier one whose outcome is not known. *)
  | Delete_not_known of string
      (** no answer, or any other: the volumes may be gone, or some of them
          ([503 volumes_left], [504 podman_timeout]). The same deletion can be
          sent again; only its success settles it. *)

val delete_error : delete_error -> string

(** Why a sandbox's volumes are destroyed: every way, in one type. *)
type reason =
  | Visit_over  (** a review's or an answer's sandbox, its visit over *)
  | Task_gone of { task : Id.t; answer : string }  (** the server said, for that task, that it no longer exists *)
  | Settled of { task : Id.t }
      (** a work volume of an existing root, the typed collector's to judge
          (80f2dfbq, B1b): destroyed once its slot is collectable *)
  | Reset_by of Handle.t  (** recreated from scratch, at that person's request *)

val reason_to_string : reason -> string

(** Delete it with its volumes (idempotent; also when the sandbox is gone
    already): the only call that destroys volumes. Logged ([log]) with the
    key and the reason first. *)
val destroy : control -> log:(string -> unit) -> reason -> Owned.t -> (unit, delete_error) result

(** Follow the event stream (GET /v1/events) for [labels], calling [f] with
    each event's kind, until it ends: used as wake-ups only. *)
val events : control -> labels:(string * string) list -> (string -> unit) -> (unit, string) result


(** {1 Its workspace's git} *)

type git_state = {
  upstream : (string * string) list;  (** the remote-tracking refs and their heads *)
  untracked : string list;
  untracked_truncated : bool;
  branches : (string * string) list;  (** the local branches: (name, tip) *)
  dirty : bool option;  (** tracked or untracked changes; [None]: the sandbox could not tell *)
  modified : int option;  (** tracked files changed; [None]: could not tell *)
}

val git_status : control -> string -> (git_state option, string) result

(** Of one moment: the [session/prompt] requests its relay forwarded and has not
    seen answered, by id, printed as JSON; its channel; and the last seq it
    gave a frame for the host. *)
type prompts = { unanswered : string list; channel : string; last_seq : int }

(** What the sandbox's agent does, as the control plane answers it (abscind's
    [GET /v1/sandboxes/ID/busy]). [in_turn]: its relay forwarded a
    [session/prompt] it has not seen answered, whatever the session
    ([activity.turnInProgress]); [None]: it does not say (with [busy] false, a
    sandbox that has exited). [prompts]: [None] with an image from before
    abscind's wsc4z3wx. *)
type activity = { busy : bool option; in_turn : bool option; prompts : prompts option }

(** Read live: {!val-busy}, with [in_turn]. *)
val activity : control -> string -> [ `Activity of activity | `Not_found | `Failed of string ]

(** Whether anything of the sandbox's agent runs, read live (abscind's
    [GET /v1/sandboxes/ID/busy], pt6w50dr): [`Busy (Some b)], or
    [`Busy None] when it cannot tell (paused, http mode, a read that
    failed or did not settle); [`Not_found] for its 404, no such sandbox
    (or a control plane with no such route); [`Failed] otherwise. The
    order for a comparison: busy, then the git status, and only on
    [`Busy (Some false)] (abscind's README, "the order for a client"). *)
val busy : control -> string -> [ `Busy of bool option | `Not_found | `Failed of string ]

(** A busy read's 404 on a sandbox a fresh listing still shows running:
    a control plane with no busy route (abscind before pt6w50dr). The host
    stops with it rather than never compare (80f2dfbq, B1b). *)
exception No_busy_route of string

(** Import a bundle into the sandbox's workspace, on [branch]. *)
val import : control -> fs:[> Eio.Fs.dir_ty ] Eio.Path.t -> string -> branch:string -> ?start:string -> string -> (unit, string) result

(** The most an export downloads (256 MiB; SPEC's Bounds table): a bundle
    is the agent's to make (dysr9des). *)
val max_export_bundle : int

(** An export's answer, parsed once here (6v1cmcg2; coalesce-61's review
    of 3586b9e): every answer abscind documents (its README's export and
    transfers sections, at experiments c881683), and [Unknown] for any
    other, so that a reader matches it with no wildcard and no answer is
    given up by a default. *)
module Export_answer : sig
  type t =
    | Turn_in_progress  (** 409: a turn runs (relay mode) *)
    | Not_on_ref  (** 409: with commitDirty, HEAD is not on the ref *)
    | Nothing_to_export  (** 409: no commit over the base *)
    | Not_running  (** 409: the sandbox does not run *)
    | Transfer_in_progress  (** 409: another export or import of it under way *)
    | Too_large of string  (** 413, or our own bound on the download (refused before git sees it) *)
    | Sandbox_timeout  (** 504 [sandbox_timeout]: its commands past the transfer deadline *)
    | Gateway_timeout of string  (** 504 without that reason: a gateway's timeout *)
    | Status_unread  (** 502: agentd's turn status not read *)
    | Gone  (** 404: no such sandbox (or one recreated mid-transfer) *)
    | Bad_request of string  (** 400: an invalid name, or git refusing the repository *)
    | Git_failed of string  (** 500: the export's own commit failed (an [index.lock] left, a disk full, …) *)
    | Unreachable of string  (** no answer: the transport failed, or the download was cut *)
    | Unknown of { status : int; reason : string option; message : string }

  (** The one parse: an HTTP status, the body's [reason] if any, and the
      message for a person. *)
  val of_status : int -> reason:string option -> message:string -> t

  (** For a person (a log line, a note). *)
  val describe : t -> string
end

(** Export [ref_] (over [base]) as a bundle into [file], at most
    [max_bytes] (default {!max_export_bundle}): past it, refused before
    git sees it, the file removed ([Too_large]). The other calls give
    nothing up on an answer they do not know, so they keep their string
    errors: [import] (a failed import holds the link, retried by the
    attach), [suspend] and [delete] (tried again by the next pass's plan),
    [busy] (not compared) and [git_status] (not known). [put] and [resume]
    have their own ({!type:start_error}). *)
val export :
  ?max_bytes:int ->
  control ->
  fs:[> Eio.Fs.dir_ty ] Eio.Path.t ->
  string ->
  ref_:string ->
  ?base:string ->
  ?commit_dirty:[< `All | `No | `Tracked > `No ] ->
  ?message:string ->
  string ->
  (unit, Export_answer.t) result
