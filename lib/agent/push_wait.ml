(* A review waiting for its round's push (e576j2md). See push_wait.mli. *)

open Coalesce_core

type t = { delay : float; seen : (Id.t * int, float) Hashtbl.t; said : (Id.t * int, unit) Hashtbl.t }

let create ~delay = { delay; seen = Hashtbl.create 8; said = Hashtbl.create 8 }

let due t ~now id ~round =
  let k = (id, round) in
  if Hashtbl.mem t.said k then false
  else
    match Hashtbl.find_opt t.seen k with
    | None ->
        Hashtbl.replace t.seen k now;
        t.delay <= 0.
    | Some first -> now -. first >= t.delay

let told t id ~round =
  Hashtbl.replace t.said (id, round) ();
  Hashtbl.remove t.seen (id, round)
