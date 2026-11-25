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
  ?write_limits:Write_limits.t ->
  < clock : [> float Eio.Time.clock_ty ] Eio.Time.clock ; process_mgr : [> [> `Generic ] Eio.Process.mgr_ty ] Eio.Process.mgr ; .. > ->
  Datadir.t ->
  hook_exe:string ->
  App.t

(** Whether a request's [Host] header is one of [allowed] (its name, without
    the port, compared without case; an absent one is not); any is, with no
    [allowed] (jttk1nm8, coalesce serve --allowed-host). *)
val host_allowed : allowed:string list -> string option -> bool

(** Serve [app] on [socket] until cancelled; with [allowed_hosts], a
    request reaching it by another name is refused ([421]), on every
    path. *)
val serve :
  ?keepalive:float ->
  ?allowed_hosts:string list ->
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
  ?allowed_hosts:string list ->
  ?limits:Write_limits.config ->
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
