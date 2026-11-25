(** A child process in a process group of its own (28c7mr40), so that what
    it starts goes with it: the agent under the operator's [/bin/sh -c],
    which may not exec it; git's helpers (git-remote-https, ssh). When the
    switch ends, or on {!kill}, the whole group is sent SIGKILL, where Eio
    alone signals the child's pid. *)

(** Start [argv] in a new process group, its standard streams as given
    ([stderr]: the host's own by default; [executable]: [argv]'s first,
    looked up in [PATH], by default). *)
val spawn :
  sw:Eio.Switch.t ->
  process_mgr:[> Eio_unix.Process.mgr_ty ] Eio.Resource.t ->
  ?env:string array ->
  stdin:_ Eio.Resource.t ->
  stdout:_ Eio.Resource.t ->
  ?stderr:_ Eio.Resource.t ->
  ?executable:string ->
  string list ->
  Eio_unix.Process.ty Eio.Resource.t

(** SIGKILL to the process's whole group (nothing if it is gone). *)
val kill : Eio_unix.Process.ty Eio.Resource.t -> unit

(** Run [args] to its end in a new process group, its stdin empty: its
    status, stdout and stderr. Cancelled, the whole group is killed. *)
val run :
  process_mgr:[> Eio_unix.Process.mgr_ty ] Eio.Resource.t ->
  ?env:string array ->
  string list ->
  Eio.Process.exit_status * string * string
