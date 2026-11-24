(** The HTTP front end (cohttp-eio) and the server's lifecycle (SPEC §9):
    requests read with a bounded body (413 past it, the connection then
    closed), handed to the app; the data directory locked while it runs;
    stores polled for pushes. *)

(** A request's body at most (SPEC §10.4, Bounds). *)
val max_body : int

(** The app over a locked data directory: every store with its
    pre-receive hook running [hook_exe]. *)
val make_app :
  ?session_ttl:float ->
  ?secure_cookies:bool ->
  < clock : [> float Eio.Time.clock_ty ] Eio.Time.clock ; process_mgr : [> [> `Generic ] Eio.Process.mgr_ty ] Eio.Process.mgr ; .. > ->
  Datadir.t ->
  hook_exe:string ->
  App.t

(** Serve [app] on [socket] until cancelled. *)
val serve :
  ?keepalive:float ->
  < clock : [> float Eio.Time.clock_ty ] Eio.Time.clock ; .. > ->
  sw:Eio.Switch.t ->
  App.t ->
  [> [> `Generic ] Eio.Net.listening_socket_ty ] Eio.Net.listening_socket ->
  'a

val listen :
  < net : [> ([> `Generic ] as 'a) Eio.Net.ty ] Eio.Net.t ; .. > ->
  sw:Eio.Switch.t ->
  host:string ->
  port:int ->
  'a Eio.Net.listening_socket_ty Eio.Resource.t

(** coalesce serve: lock [data], make the app, serve it on [host:port]. *)
val run :
  ?secure_cookies:bool ->
  < clock : [> float Eio.Time.clock_ty ] Eio.Time.clock
  ; net : [> [> `Generic ] Eio.Net.ty ] Eio.Net.t
  ; process_mgr : [> [> `Generic ] Eio.Process.mgr_ty ] Eio.Process.mgr
  ; .. > ->
  data:string ->
  host:string ->
  port:int ->
  'a

(** coalesce admin init: the first server admin, and its token (printed). *)
val admin_init : data:string -> handle:Coalesce_core.Handle.t -> display_name:string -> string

(** coalesce admin new-identity, with the server stopped: a new identity
    for this data directory (a copy of another's), printed. *)
val admin_new_identity : data:string -> string

(** coalesce admin password, with the server stopped: ends its sessions. *)
val admin_set_password : data:string -> handle:Coalesce_core.Handle.t -> string -> unit
