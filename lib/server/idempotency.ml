(* Idempotency keys on writes (SPEC §9.2, "Idempotency"): a write repeated
   with the same key gets the first one's response instead of acting
   twice. Keys are scoped to a principal and a project, kept in memory for
   [ttl] seconds (at most [max] of them), so not across server restarts. *)

type 'r entry =
  | Pending of { fingerprint : string; finished : unit Eio.Promise.t }
  | Done of { fingerprint : string; response : 'r }

type 'r t = {
  table : (string, 'r entry) Hashtbl.t;
  order : (float * string) Queue.t;  (** when each key was recorded, oldest first *)
  ttl : float;
  max : int;
}

let v ?(ttl = 86_400.) ?(max = 100_000) () = { table = Hashtbl.create 64; order = Queue.create (); ttl; max }

(* A key: 1 to 255 visible ASCII characters. *)
let valid key = key <> "" && String.length key <= 255 && String.for_all (fun c -> c > ' ' && c < '\127') key

let prune t ~now =
  let rec loop () =
    match Queue.peek_opt t.order with
    | Some (at, k) when now -. at > t.ttl || Queue.length t.order > t.max ->
        ignore (Queue.pop t.order);
        (match Hashtbl.find_opt t.table k with Some (Done _) -> Hashtbl.remove t.table k | _ -> ());
        loop ()
    | _ -> ()
  in
  loop ()

(** Run [f] at most once for [scope]/[key]: [`Fresh r] when it ran, [`Replayed r]
    for a repeat of the same request ([fingerprint]), [`Reused] when the key
    went with another request. A repeat waits for a first attempt still in
    progress. Responses that [keep] rejects (server errors) are not recorded:
    a repeat runs again. *)
let run t ~scope ~key ~fingerprint ~keep f =
  let k = scope ^ "\000" ^ key in
  let rec attempt () =
    match Hashtbl.find_opt t.table k with
    | Some (Done d) -> if d.fingerprint = fingerprint then `Replayed d.response else `Reused
    | Some (Pending p) ->
        if p.fingerprint <> fingerprint then `Reused
        else (
          Eio.Promise.await p.finished;
          attempt ())
    | None ->
        let finished, resolve = Eio.Promise.create () in
        Hashtbl.replace t.table k (Pending { fingerprint; finished });
        let release () = Eio.Promise.resolve resolve () in
        let r =
          match f () with
          | r -> r
          | exception e ->
              Hashtbl.remove t.table k;
              release ();
              raise e
        in
        let now = Unix.gettimeofday () in
        if keep r then (
          Hashtbl.replace t.table k (Done { fingerprint; response = r });
          Queue.push (now, k) t.order;
          prune t ~now)
        else Hashtbl.remove t.table k;
        release ();
        `Fresh r
  in
  attempt ()
