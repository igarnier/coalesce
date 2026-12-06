(** A child process in a process group of its own (28c7mr40), so that what
    it starts goes with it: the agent under the operator's [/bin/sh -c],
    which may not exec it; git's helpers (git-remote-https, ssh). The
    whole group is sent SIGKILL, where Eio alone signals the child's pid:
    on {!kill}, when its exit is observed ({!await}), or when the switch
    ends. Never once its end is known: the group's id is the leader's pid,
    which the system may give to another process after it is reaped. *)

type t

(** Start [argv] in a new process group, its environment [env] as given
    (required: built by {!Child_env}, never inherited whole), its standard
    streams as given
    ([stderr]: the host's own by default; [executable]: [argv]'s first,
    looked up in [PATH], by default). *)
val spawn :
  sw:Eio.Switch.t ->
  process_mgr:[> Eio_unix.Process.mgr_ty ] Eio.Resource.t ->
  env:string array ->
  stdin:_ Eio.Resource.t ->
  stdout:_ Eio.Resource.t ->
  ?stderr:_ Eio.Resource.t ->
  ?executable:string ->
  string list ->
  t

(** SIGKILL to the whole group, unless its end is already known. *)
val kill : t -> unit

(** Wait for its exit; then its group (a helper that outlived it) is
    killed once, and never signalled again. *)
val await : t -> Eio.Process.exit_status

(** Its end is known ({!await} returned). *)
val ended : t -> bool

val pid : t -> int

(** Run [args] to its end in a new process group, its stdin empty: its
    status, stdout and stderr. Cancelled, the whole group is killed. *)
val run :
  process_mgr:[> Eio_unix.Process.mgr_ty ] Eio.Resource.t ->
  env:string array ->
  string list ->
  Eio.Process.exit_status * string * string
