(** Events for the live streams (SPEC §9.3): a ring of the latest
    [capacity]; a reader behind it is told it lost some ([`Lost]) and
    starts again from the state. *)

type event =
  | Revision of Coalesce_api.V1.Live.revision
  | Notification of Coalesce_core.Handle.t * Coalesce_api.V1.Notification.t  (** for that principal only *)

type t

val v : unit -> t

(** Where the next event will be. *)
val cursor : t -> int

val publish : t -> event -> unit

(** The events from [from] on, and the cursor after them. *)
val read : t -> from:int -> [ `Events of event list * int | `Lost ]

(** Until an event is published at or after [from]. *)
val await : t -> from:int -> unit

val revision_event : project:string -> Coalesce_store.Store.revision -> event

(** Open streams (for monitoring and tests): counted by the endpoint. *)
val stream_opened : t -> unit

val stream_closed : t -> unit
val streams : t -> int
