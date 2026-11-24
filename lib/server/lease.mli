(** Agent hosts' leases on their principals (SPEC §9.2, Leases and
    presence): at most one holder per principal at a time, until it
    releases it or its time runs out. In memory: a restart of the server
    forgets them (hosts renew within a minute). *)

open Coalesce_core
open Coalesce_api

(** A principal's lease: read by presence; changed only here. *)
type lease = private {
  holder : string;  (** the host holding it (its own id for the lease) *)
  host : string;  (** what the host says it is, shown with presence *)
  since : Timestamp.t;  (** taken *)
  mutable renewed : Timestamp.t;
  mutable expires : float;  (** Unix time *)
  mutable offers : V1.Offers.t option;  (** what the host can run (profiles' images, agents) *)
}

type t

val v : unit -> t

(** Take or renew [principal]'s lease for [ttl] seconds: [Ok] for its
    holder (or anyone once it has run out, or with [force]); [Error] with
    the lease of another holder still live. *)
val take :
  ?force:bool ->
  ?offers:V1.Offers.t ->
  t ->
  Handle.t ->
  holder:string ->
  host:string ->
  ttl:float ->
  now:float ->
  stamp:Timestamp.t ->
  (lease, lease) result

(** Release it, by its holder only (another holder's is left). *)
val release : t -> Handle.t -> holder:string -> stamp:Timestamp.t -> unit

(** Whether it has not run out at [now]. *)
val online : lease -> now:float -> bool

(** Every principal's lease, live or not. *)
val bindings : t -> (Handle.t * lease) list
