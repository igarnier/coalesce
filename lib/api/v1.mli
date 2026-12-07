(** API version 1 (SPEC §9.2): its representations and their JSON
    codecs, as the server, the client and the web UI share them. Only
    additive changes are allowed here; a breaking change goes into a new
    module [V2]. Plain data: the records are the API's, built and read by
    every side.

    The decoders of what a client or a push supplies go through the
    checked constructors (J's [get_id], [get_handle], [get_timestamp],
    [get_date]; [Entry.stored]; [Entry.Key.of_string]): w32dh5ga. *)

open Coalesce_core

val version : string

(** ["/api/v1"]. *)
val prefix : string

(* ---------- Roles ---------- *)
module Role : sig
  type t = Viewer | Member | Admin

  val rank : t -> int
  val at_least : t -> required:t -> bool
  val to_string : t -> string
  val of_string : string -> (t, string) result
  val to_json : t -> J.t
  val of_json : J.t -> t
end

(* ---------- The host's value ---------- *)

(** The agent host's typed value (SPEC §3.1 [hosted]) and its updates
    (O14) as JSON: the value's keys are the task file's [hosted] table's,
    so one set of rules reads both (Hosted.of_flat). An update is an
    object with ["op"] (set_work, turn, compared, add_told, remove_told,
    set_session, set_pin, set_verdict) and its arguments. *)
module Hosted_json : sig
  val to_json : Coalesce_core.Hosted.t -> J.t
  val of_json : J.t -> Coalesce_core.Hosted.t
  val update_to_json : Coalesce_core.Hosted.update -> J.t
  val update_of_json : J.t -> Coalesce_core.Hosted.update

  (** [{"updates": [...]}]: the body of [POST …/tasks/{id}/hosted]. *)
  val updates_to_json : Coalesce_core.Hosted.update list -> J.t

  val updates_of_json : J.t -> Coalesce_core.Hosted.update list
end

(* ---------- Tasks ---------- *)
module Task_view : sig
  (** A task's readiness: one this version knows, or a newer server's,
      kept by name. *)
  type readiness = Known of Coalesce_core.State.Readiness.t | Unknown of string

  val readiness_to_string : readiness -> string
  val readiness_of_string : string -> readiness

  (** Ready, and nothing else: a readiness not known (a newer server's) is
      not ready, wherever being ready starts or keeps something (a
      session, a sandbox). *)
  val is_ready : readiness option -> bool

  type t = {
    task : Task.t;
    effective_status : Eff.t;
    readiness : readiness option;
        (** extensible: [Unknown], a newer server's, is never taken for
            ready (rgt4g15b) *)
    leaf : bool;
    prerequisites : (Id.t * string) list;  (** state is extensible *)
    children : Id.t list;
    dependents : Id.t list;
    etag : string;
  }

  val of_state :
    Coalesce_core.State.t -> etag:string -> Coalesce_core.Id.t -> t
  val link_to_json : Coalesce_core.Task.link -> J.t
  (** A response's link: a rel not known is read as [Other]. *)
  val link_of_json : J.t -> Coalesce_core.Task.link

  (** A request's link: a rel not known is refused ([J.Error], a 400). *)
  val link_of_request : J.t -> Coalesce_core.Task.link
  val to_json : t -> J.t
  val eff_of_string : string -> Coalesce_core.Eff.t
  val of_json : J.t -> t
end

module Write_result : sig
  type t = { revision : string option; task : Task_view.t option }

  val to_json : t -> J.t
  val of_json : J.t -> t
end

(* ---------- Errors ---------- *)
module Api_error : sig
  type t = { status : int; code : string; message : string; details : (string * J.t) list }

  val make : ?details:(string * J.t) list -> int -> string -> string -> t
  val to_json : t -> J.t
  val of_json : status:int -> J.t -> t
  val bad_request : ?field:string -> string -> t
  val unauthenticated : string -> t
  val forbidden : string -> t
  (** What a 404 did not find (its [details.what]; rgt4g15b): a project or
      a task, or a newer server's word, kept. *)
  type missing = Project | Task | Other of string

  val not_found : ?what:missing -> string -> t
  val not_found_what : t -> missing option
end

(* ---------- Log ---------- *)
module Entry_json : sig
  val to_json : Coalesce_core.Entry.t -> J.t
  val logged_to_json : Coalesce_core.Entry.logged -> J.t
  val of_json : J.t -> Coalesce_core.Entry.t
  val logged_of_json : J.t -> Coalesce_core.Entry.logged
end

module Timeline : sig
  type revision = {
    revision : string;
    at : Timestamp.t;
    actor : string;  (** commit author; not necessarily a handle *)
    op : string option;
    summary : string;
    reason : string option;
        (** a completion's, reopen's or cancel's reason, as its author gave it
            (ba0yx3ht): kept on the timeline when the task's own
            [close_reason] goes *)
  }

  type item = Entry of Entry.t | Revision of revision

  val at : item -> Coalesce_core.Timestamp.t
  val to_json : item -> J.t
  val of_json : J.t -> item option
  val list_of_json : J.t -> item list
end

(* ---------- Notifications ---------- *)
module Notification : sig
  (** Its event's kind: one this version knows, or a newer server's
      (extensible: kept, by name; rgt4g15b). *)
  type kind = Known of Coalesce_core.Event.Name.t | Unknown of string

  val kind_to_string : kind -> string
  val kind_of_string : string -> kind

  type t = {
    id : string;  (** <commit>-<n> *)
    project : string;
    revision : string;
    at : Timestamp.t;
    kind : kind;
    message : string;
    fields : (string * string) list;  (** kind-specific: task, prereq, ... *)
  }

  (** The entry it is about, by its key in its log (the field [entry]): for
      the kinds that are about one (SPEC §6.2). *)
  val entry : t -> Coalesce_core.Entry.Key.t option

  val target_string : Coalesce_core.Entry.target -> string
  val of_event :
    project:string ->
    revision:string ->
    at:Coalesce_core.Timestamp.t -> index:int -> Coalesce_core.Event.t -> t
  val to_json : t -> J.t
  val known : string list
  val of_json : J.t -> t
end

(* ---------- Live updates (GET /api/v1/events, SPEC §6.3) ---------- *)
module Live : sig
  (** Seconds without data after which the server sends a keep-alive
      comment on the stream (SPEC §9.2). One constant for the server's
      default and the web's idle timeout, so that they cannot drift. *)
  val keepalive : float

  type head = { project : string; revision : string }

  type revision = {
    project : string;
    revision : string;  (** the new head *)
    actor : Handle.t option;  (** commit author, when it is a handle *)
    op : string option;
        (** the server's operation (["host"]: an agent host's own writes,
            O14), absent for a push; a host skips its own principal's
            ["host"] revisions *)
    tasks : Id.t list;  (** tasks whose files (task.md, entries, artifacts) changed, sorted *)
    project_changed : bool;  (** coalesce.toml or the project log changed *)
  }

  (** One event of the stream; the SSE event name is in parentheses.
      Event names are extensible: [Unknown] keeps the others verbatim. *)
  type t =
    | Hello of head list  (** (hello) first event: the heads of the projects in scope *)
    | Revision of revision  (** (revision) a new revision of a project *)
    | Notification of Notification.t  (** (notification) unread, or newly delivered *)
    | Unknown of Sse.event

  val head_to_json : head -> J.t
  val head_of_json : J.t -> head
  val revision_to_json : revision -> J.t
  val revision_of_json : J.t -> revision
  val to_sse : t -> Sse.event
  val of_sse : Sse.event -> (t, string) result
end

(* ---------- Principals, members, projects ---------- *)
module Principal : sig
  type kind = Human | Agent

  type t = {
    handle : Handle.t;
    kind : kind;
    display_name : string;
    sponsor : Handle.t option;
    disabled : bool;
    server_admin : bool;
    profile : string option;  (** an agent's profile (§9.2, Profiles): how it runs *)
    github : string option;
        (** its GitHub login (§9.2): whose reviews are whose, and whom to
            ask for one *)
  }

  (** What disabling left in one project (SPEC §1.3), in the answer to the
      PATCH that disabled: open tasks still its own, the project skipped
      (left for later, and why), no enabled admin left there. *)
  type left = { project : string; kept_tasks : string list; skipped : string option; no_admin : bool }

  val kind_to_string : kind -> string
  val check_github : string -> (string, string) result
  val kind_of_string : string -> (kind, string) result
  val to_json : t -> J.t
  val of_json : J.t -> t
  val left_of_json : J.t -> left
  val left_to_json : left -> J.t
  val disabled_of_json : J.t -> t * left list * Coalesce_core.Handle.t list
  val describe_unsponsored : Coalesce_core.Handle.t list -> string option
  val describe_left : left -> string
end

module Profile : sig
  type runtime = Sandbox | Local

  (** The tool-call policy (§10.4): one type for profiles, the host's
      configuration and its answers. *)
  type policy = [ `Auto | `Ask | `Allow | `Deny ]

  (** A profile, checked: made by {!make} (and {!of_json}, through it)
      only, so one a host acts on has passed the check (csdm1w1t). *)
  type t = private {
    name : string;
    runtime : runtime;  (** in a sandbox of a control plane, or a local process *)
    agent : string;  (** the agent kind in a sandbox (abscind's spec [agent]) *)
    image : string option;  (** the sandbox image; default: the control plane's *)
    command : string option;  (** a local agent's ACP command (runtime [Local]), run with /bin/sh -c *)
    permissions : policy;
    egress_allow : string list;  (** hosts its sandboxes may reach besides the model API ([host[:port]], [*.domain[:port]]) *)
    open_egress : bool;
        (** accept sandboxes whose egress is not an allow-list (the model API
            reachable with any credential); off by default *)
    model : string option;  (** the model its sessions run on; none (or "default"): the agent's own *)
  }

  (** A profile, if it passes the check: its name (1 to 40 lowercase
      letters, digits and dashes); a local runtime's command (one line);
      the agent, image and model (identifier-like: no blank or control
      character, not starting with [-], at most 200 bytes); egress
      patterns. *)
  val make :
    name:string ->
    runtime:runtime ->
    agent:string ->
    ?image:string ->
    ?command:string ->
    permissions:policy ->
    ?egress_allow:string list ->
    ?open_egress:bool ->
    ?model:string ->
    unit ->
    (t, string) result

  val runtime_to_string : runtime -> string
  val runtime_of_string : string -> (runtime, string) result

  (** The policies, by name. *)
  val policies : (string * policy) list

  val policy_to_string : policy -> string
  val policy_of_string : string -> (policy, string) result
  val permissions_courtesy : string
  val to_json : t -> J.t

  (** Through {!make}: a profile that fails the check is a decoding error. *)
  val of_json : J.t -> t

  val is_name : string -> bool

  (** A listing's entry: a profile, or one stored that breaks a rule now,
      with why (never handed to a host). *)
  type entry = { entry_name : string; profile : (t, string) result }

  val entry_to_json : entry -> J.t
  val entry_of_json : J.t -> entry
end

module Offers : sig
  type model = { id : string; name : string }

  type agent = {
    name : string;
    models : model list option;  (** [None]: not known *)
    default_model : string option;
    models_source : string option;  (** "api" or "aliases" *)
    injectable : string list;  (** the credentials that give an allow-list sandbox *)
  }

  type t = { image : string option; images : string list; agents : agent list }

  val model_to_json : model -> J.t
  val model_of_json : J.t -> model
  val agent_to_json : agent -> J.t
  val agent_of_json : J.t -> agent
  val to_json : t -> J.t
  val of_json : J.t -> t
end

module Presence : sig
  type t = {
    handle : Handle.t;
    online : bool;
    host : string;
    since : Timestamp.t;
    last_seen : Timestamp.t;
    offers : Offers.t option;  (** what its host's control plane offers, if reported *)
  }

  val to_json : t -> J.t
  val of_json : J.t -> t
end

module Session : sig
  type t = {
    principal : Principal.t;
    page_token : string option;
        (** the session's page token (jttk1nm8), in the sign-in's answer
            only: the page keeps it, and sends it with every request *)
    expires_at : Timestamp.t;
  }

  val to_json : t -> J.t
  val of_json : J.t -> t
end

module Member : sig
  type t = { handle : Handle.t; role : Role.t }

  val to_json : t -> J.t
  val of_json : J.t -> t

  (** Whether a principal works on the project's tasks: a member or an
      admin, not disabled (SPEC §2). The server's rule (Registry.is_member)
      and the web's, one function (frpf4jfv). *)
  val works : role:Role.t -> disabled:bool -> bool

  (** Whether [handle] may take the open tasks of [leaving] when it leaves
      the project or becomes a viewer: one who {!works} there, other than
      the one leaving (Membership.can_leave, and the web's offer). *)
  val may_take_tasks : leaving:Handle.t -> Handle.t -> role:Role.t -> disabled:bool -> bool
end

module Project_info : sig
  (** The project's code repository (SPEC §7). [kind]: "git". *)
  type repository = { kind : string; url : string; branch : string }

  type t = {
    id : string;
    name : string;
    role : Role.t;
    revision : string option;
    problems : string list;
    warnings : string list;  (** W1–W3 (SPEC §3.6): allowed, said *)
    repository : repository option;
    reviewers : Handle.t list;  (** asked to review every pull request (SPEC §10.4) *)
    max_artifacts : int;  (** artifacts a task (or the project) may have at most (ydc9why4) *)
  }

  val repository_to_json : repository -> J.t
  val repository_of_json : J.t -> repository
  val to_json : t -> J.t
  val of_json : J.t -> t
end

module Token_info : sig
  type t = {
    id : string;
    name : string;
    created_at : Timestamp.t;
    expires_at : Timestamp.t option;
    issued_by : Handle.t option;  (** who created it (a token from before: unknown) *)
    projects : string list option;  (** restricted to these projects (wq8n4gkc); absent: every one *)
    role_cap : Role.t option;  (** its role in a project at most *)
  }

  val to_json : t -> J.t
  val of_json : J.t -> t
  val restriction : t -> string option
end

(* ---------- Context bundle (§5.3) ---------- *)
module Context : sig
  type t = {
    task : Task_view.t;
    ancestors : Task_view.t list;
        (** root first; with [bounded], the nearest ones only, by title
            beyond the [ancestors_described] nearest (description empty) *)
    ancestors_total : int;  (** j8kjmqq1: how many there are *)
    ancestors_described : int;  (** the nearest ones given with their description *)
    prerequisites : Task_view.t list;
        (** with [bounded], each list: its first ones, by title (description
            and acceptance empty); [*_total]: how many there are *)
    prerequisites_total : int;
    dependents : Task_view.t list;
    dependents_total : int;
    children : Task_view.t list;
    children_total : int;
    timeline : Timeline.item list;
    timeline_total : int;  (** items in the whole timeline (j8kjmqq1) *)
    timeline_earlier : string option;
        (** when items come before those given: the cursor to ask for the
            page before them ([before]) *)
    timeline_pinned : Timeline.item list;
        (** with [pinned]: the latest handoff, the latest decision and the
            open question's entry, when older than the page *)
    artifacts : (string * string option) list;  (** path, inlined content *)
    artifacts_total : int;  (** with [bounded], the first ones only are given *)
  }

  val to_json : t -> J.t
  val of_json : J.t -> t
end

(** The agents' bundle (SPEC §5.3; the context route with
    [bounded=true]; vebfwbj9): what the agent's context tool shows, and
    nothing else. Its types hold only that: what a bounded bundle leaves
    out (labels, fields, links, dependencies, watchers, reviewers,
    verdicts, the state's reasons) is absent, never an empty value that
    would read as "none"; read it in full in the task's view or [list]. Each
    section bounded where it is built, the whole under 1 MiB. *)
module Bundle : sig
  (** A task by its line: listed (prerequisites, dependents, subtasks),
      or enclosing. *)
  type line = {
    id : Coalesce_core.Id.t;
    title : string;
    owner : Coalesce_core.Handle.t;
    effective_status : Eff.t;
    readiness : Task_view.readiness option;
    leaf : bool;
    priority : Coalesce_core.Task.priority;
  }

  (** The task itself: its line, its description, acceptance criteria and
      open question. *)
  type task = { line : line; description : string; acceptance : string option; waiting : Coalesce_core.Task.waiting option }

  (** An enclosing task: its line, and its description for the nearest
      ones while they fit. *)
  type ancestor = { of_ : line; description_ : string option }

  type t = {
    task : task;
    ancestors : ancestor list;  (** root first: the nearest ones *)
    ancestors_total : int;
    prerequisites : line list;  (** each list: its first ones; [*_total]: how many there are *)
    prerequisites_total : int;
    dependents : line list;
    dependents_total : int;
    children : line list;
    children_total : int;
    timeline : Timeline.item list;
    timeline_total : int;
    timeline_earlier : string option;  (** the cursor to ask for the page before ([before]) *)
    timeline_pinned : Timeline.item list;  (** the latest handoff, decision and open question, when older *)
    artifacts : (string * string option) list;  (** path, inlined content *)
    artifacts_total : int;
  }

  val line_of_view : Task_view.t -> line
  val task_of_view : Task_view.t -> task
  val line_to_json : line -> J.t
  val to_json : t -> J.t
  val of_json : J.t -> t
end

(* ---------- Request bodies ---------- *)
module Request : sig
  val create_to_json : Coalesce_core.Op.create -> J.t
  val priority : J.t -> Coalesce_core.Task.priority
  val create_of_json : J.t -> Coalesce_core.Op.create
  val patch_to_json : Coalesce_core.Op.patch -> J.t
  val patch_of_json : J.t -> Coalesce_core.Op.patch
end
