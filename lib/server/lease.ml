(* Leases and presence (SPEC §9.2, "Leases and presence"): an agent host
   holds a lease on its principal, renewed by heartbeat; a second host for
   the same principal is refused while it is held. The principal is online
   while its lease is held. In memory: a restart of the server forgets
   them, and hosts take them again at their next renewal. *)

open Coalesce_core

type lease = {
  holder : string;  (** the host's own random id *)
  host : string;  (** how the host describes itself: machine, process *)
  since : Timestamp.t;
  mutable renewed : Timestamp.t;
  mutable expires : float;  (** Unix time *)
  mutable offers : Coalesce_api.V1.Offers.t option;  (** what its control plane offers, as last reported *)
}

type t = (Handle.t, lease) Hashtbl.t

let v () : t = Hashtbl.create 8

(** Take or renew [h]'s lease for [ttl] seconds: [Error lease] when another
    holder has it, unless [force] (the caller knows that holder is gone). *)
let take ?(force = false) ?offers (t : t) h ~holder ~host ~ttl ~now ~stamp =
  match Hashtbl.find_opt t h with
  | Some l when l.expires > now && l.holder <> holder && not force -> Error l
  | Some l when l.holder = holder ->
      l.renewed <- stamp;
      l.expires <- now +. ttl;
      if offers <> None then l.offers <- offers;
      Ok l
  | _ ->
      let l = { holder; host; since = stamp; renewed = stamp; expires = now +. ttl; offers } in
      Hashtbl.replace t h l;
      Ok l

(** Release [h]'s lease if [holder] holds it: the principal goes offline at
    once. *)
let release (t : t) h ~holder ~stamp =
  match Hashtbl.find_opt t h with
  | Some l when l.holder = holder ->
      l.renewed <- stamp;
      l.expires <- 0.
  | _ -> ()

let online l ~now = l.expires > now
let bindings (t : t) = Hashtbl.fold (fun h l acc -> (h, l) :: acc) t []
