(** The agent host (SPEC §10.4), behind [coalesce agent host]: one ACP agent
   process working for one agent principal, driven by that principal's
   notifications. Assigning a ready task to the principal starts a session
   for it (claimed, in its own git worktree); what happens on the board then
   reaches the session as prompts: messages, answers, edits, prerequisites;
   cancelling or reassigning the task ends the session.

   The agent is one local process for every session, or (with sandboxes)
   one per task, each in its relay-mode sandbox, reached over the attach
   transport; the host then also keeps the sandboxes (Sandbox.run). *)

open Coalesce_core
module C = Coalesce_client.Client

(** Sessions in sandboxes (SPEC §10.4, Sandboxes): each task's agent runs
    in its own relay-mode sandbox on [control], reached over the attach
    transport; the host keeps the sandboxes too ([spec]). *)
type sandboxes = {
  control : Control_plane.control;
  forge : (url:string -> (Coalesce_forge.Forge.t, string) result) option;
      (** pull requests (SPEC §10.4): the forge client for the project's
          repository (its URL), or why there is none *)
  spec : Sandbox.config;
  state_file : string;
      (** where the host keeps, per task, its agent's channel, session and
          prompt in flight, for its next run (a restart while a turn runs) *)
  follow : float;  (** seconds between looks at the project's base branch (a fetch) *)
}

type config = {
  project : string;
  argv : string list;  (** the ACP agent command (without [sandboxes]) *)
  sandboxes : sandboxes option;
  repo : string option;  (** the code repository: a git worktree per task *)
  worktrees : string;  (** where worktrees go *)
  permissions : Ceiling.policy;
      (** how permission requests are answered: by asking the sponsor on the
          board, or always allowed, or always rejected; [`Auto]: allowed in
          a sandbox whose egress is an allow-list, asked otherwise; under
          [ceiling] *)
  ceiling : Ceiling.t;
      (** the operator's ceilings (d1pma4vc), applied to the profile followed
          ({!Ceiling.none}: none) *)
  env : (string * string) list;  (** added to the agent's environment *)
  profile : string option;
      (** the principal's profile this configuration comes from (§9.2,
          Profiles): followed while the host runs *)
  model : string option;  (** the model sessions run on (the profile's); none: the agent's own *)
}

(** The tool-call policy (SPEC §10.4): the configuration's, then the
    profile's. *)
type policy = Permissions.policy

(** Another host took this principal's lease while ours had lapsed (SPEC
    §9.2, Leases): this host stops; one host per principal runs, and the
    caller should not restart this one while the other holds it. *)
exception Lease_lost of string

(** The host's local agent (no sandboxes: one agent for every session)
    exited: the host stops, for its supervisor to start it again, rather
    than run on with nothing behind it (84jyqfmf §2.7). *)
exception Agent_exited of string

(** The state file's name in [dir] for a server, a principal ([who], its
    handle; before 6wfv0g6f, its token) and a project. *)
val state_file_name : dir:string -> server:string -> who:string -> project:string -> string

(** The project's mirror beside a state file: one name for the host, which
    clones it there, and the migration, which renames it. *)
val mirror_dir : string -> string

(** Rename the state file named as before ([legacy]) and its mirror to
    [sb]'s, once: only when the new one is absent. *)
val migrate_state : log:(string -> unit) -> legacy:string -> sandboxes -> unit

(** The agent's output as log lines (a837m2e8): one call of [log] per line
    of [m], each prefixed with [prefix] (default "agent: "; a sandboxed
    agent's, "<task>: agent: "), so that no line of the agent's can pass
    for the host's own. *)
val agent_lines : ?prefix:string -> (string -> unit) -> string -> unit

(** Run the agent host until cancelled (or a lost lease, or its local agent
    exiting): its lease taken and renewed, its sandboxes reconciled (with
    sandboxes), its notifications handled (long-polled, held ones retried),
    its profile followed. [stale_timeout]: how long a turn left running, by
    an earlier run or on a link lost since, is awaited while its agent is not
    known to be in a turn (default 30 minutes, 6wgzqw9w). [stale_every]: how
    often its agent is looked at meanwhile, to give it up sooner once idle
    (default 15 s, p313z66r). [push_wait]: how long a
    review waits for its round's push before the host says so (default 30
    minutes, e576j2md). [git_ceiling]: the longest a git command of the
    mirror may run (default an hour, 28c7mr40). [push_retry]: the backoff
    of a push that may pass and the delay before it is said (t56b6ag3,
    {!Exporter.create}). [fetch_retry]: the backoff of the mirror's fetches,
    its first wait and its longest (default 30 s and 5 minutes, 2yngrpsp,
    {!Code.backoff}). [local_sweep]: without sandboxes, the period of
    the integration sweep ({!val:Local.sweep}, default 60 s, vaz0thbc).
    [legacy_state_file]: the
    state file's name before 6wfv0g6f (after the token, not the
    principal), renamed once to [state_file], with its mirror, once the
    lease is taken, if the new one is absent. The typed value is always
    written (80f2dfbq, B1a): the shadow pass ({!Shadow}) runs each
    [profile_interval]. [retry_every]: how often what waits for an agent is
    tried again, besides when one becomes reachable (default 15 s).
    [held_wait]: the wait between two attaches to a sandbox whose code
    cannot be given, the first and the longest (default 15 s and 5 minutes,
    53fz0s4n, {!Seed_hold.create}); [held_said]: how long that lasts before
    it is said on the board (default 10 minutes). [start_waits]: the waits
    after a sandbox's failed starts ({!Sandbox.run}). [cut_off]: how often
    and for how long it tries to suspend its sandboxes before it stops, its
    access gone ({!val:Cut_off.request}). [token]: the one [client] uses, for
    {!Last_access}. *)
val run :
  ?log:(string -> unit) ->
  ?lease_ttl:int ->
  ?local_sweep:float ->
  ?legacy_state_file:string ->
  ?profile_interval:float ->
  ?stale_timeout:float ->
  ?stale_every:float ->
  ?push_wait:float ->
  ?git_ceiling:float ->
  ?push_retry:float * float * float ->
  ?fetch_retry:float * float ->
  ?collect_hold:float ->
  ?retry_every:float ->
  ?held_wait:float * float ->
  ?held_said:float ->
  ?start_waits:float list ->
  ?cut_off:Cut_off.request ->
  ?token:string ->
  sw:Eio.Switch.t ->
  net:[> [> `Generic ] Eio.Net.ty ] Eio.Resource.t ->
  fs:[> Eio.Fs.dir_ty ] Eio.Path.t ->
  process_mgr:[> Eio_unix.Process.mgr_ty ] Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Time.clock ->
  client:C.t ->
  server:string ->
  config ->
  'a

(** A host started with its access gone (a 401: pe3bcmze): the sandboxes of its last
    good start with [token] ({!Last_access}, in [dir]) are stopped, as those of a
    running host are ({!Cut_off.stop}), once the server says that it is the same one.
    Nothing without such a start; [control] is asked for only with one. *)
val access_gone :
  ?log:(string -> unit) ->
  ?every:float ->
  ?within:float ->
  clock:[> float Eio.Time.clock_ty ] Eio.Resource.t ->
  client:C.t ->
  dir:string ->
  token:string ->
  project:string ->
  control:(unit -> Control_plane.control) ->
  unit ->
  unit
