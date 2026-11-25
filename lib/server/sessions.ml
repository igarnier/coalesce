(* Web sessions (SPEC §1.2, §9.2 "Web sessions"), persisted in sessions.json
   (§9.3), and the limit on failed password logins.

   A session id is 256 random bits, sent to the browser in the session
   cookie and stored only hashed (BLAKE2b-256), like API tokens. Its page
   token (jttk1nm8) is 256 random bits more, given to the page once at
   sign-in and kept in its storage (per origin, port included), also stored
   only hashed: not derivable from the id, so the cookie alone, which the
   browser sends to every server on the host name whatever its port, opens
   nothing. Whoever reads sessions.json can compute neither. *)

open Coalesce_core
open Coalesce_api

type session = {
  hash : string;  (** BLAKE2b-256 of the session id, hex *)
  page_hash : string;  (** BLAKE2b-256 of its page token, hex *)
  principal : Handle.t;
  created_at : Timestamp.t;
  expires_at : Timestamp.t;
}

type t = { dd : Datadir.t; ttl : float; mutable sessions : session list }

let cookie_name = "coalesce_session"
let default_ttl = 7. *. 86400.

let timestamp_of_unix f =
  let tm = Unix.gmtime f in
  Timestamp.make ~year:(tm.tm_year + 1900) ~month:(tm.tm_mon + 1) ~day:tm.tm_mday ~hour:tm.tm_hour
    ~minute:tm.tm_min ~second:(min tm.tm_sec 59)
  |> Result.get_ok

let now () = timestamp_of_unix (Unix.gettimeofday ())
let hash_id id = Digest.BLAKE256.to_hex (Digest.BLAKE256.string id)

let equal_constant_time a b =
  String.length a = String.length b
  &&
  let d = ref 0 in
  String.iteri (fun i c -> d := !d lor (Char.code c lxor Char.code b.[i])) a;
  !d = 0

let page_token_ok s token = equal_constant_time (hash_id token) s.page_hash
let live ~now s = Timestamp.compare s.expires_at now > 0

(* ---------- sessions.json ---------- *)

let file dd = Datadir.path dd "sessions.json"

let to_json sessions =
  J.obj
    J.
      [
        "version" @: int 2;
        "sessions"
        @: list
             (fun s ->
               obj
                 [
                   "hash" @: string s.hash;
                   "page_hash" @: string s.page_hash;
                   "principal" @: handle s.principal;
                   "created_at" @: timestamp s.created_at;
                   "expires_at" @: timestamp s.expires_at;
                 ])
             sessions;
      ]

(* The file's format: version 2, each session with its page token's hash
   (refused without it: a file of version 2 that lacks one is damaged).
   Version 1 is from before page tokens (jttk1nm8): its sessions are
   dropped, so that everyone signs in again, once. *)
let of_json j =
  match J.req "version" J.get_int j with
  | 1 -> []
  | 2 ->
  J.list_field "sessions"
    (fun j ->
      {
        hash = J.req "hash" J.get_string j;
        page_hash = J.req "page_hash" J.get_string j;
        principal = J.req "principal" J.get_handle j;
        created_at = J.req "created_at" J.get_timestamp j;
        expires_at = J.req "expires_at" J.get_timestamp j;
      })
    j
  | v -> raise (J.Error (Printf.sprintf "version %d: not one this server reads" v))

let save t =
  (* Expired sessions are dropped whenever the file is written. *)
  let now = now () in
  t.sessions <- List.filter (live ~now) t.sessions;
  Datadir.atomic_write (file t.dd) (J.to_pretty_string (to_json t.sessions) ^ "\n")

let load ?(ttl = default_ttl) dd =
  let sessions =
    match Datadir.read_file (file dd) with
    | None -> []
    | Some s -> (
        match J.decode of_json s with
        | Ok l -> List.filter (live ~now:(now ())) l
        | Error e -> failwith (Printf.sprintf "%s: %s" (file dd) e))
  in
  { dd; ttl; sessions }

(* ---------- Operations ---------- *)

(** Start a session for [principal]; returns it, its id (the cookie
    value) and its page token, neither stored. *)
let create t principal =
  let id = "cos_" ^ Datadir.hex (Datadir.random_bytes 32) in
  let page = "cop_" ^ Datadir.hex (Datadir.random_bytes 32) in
  let at = Unix.gettimeofday () in
  let s =
    {
      hash = hash_id id;
      page_hash = hash_id page;
      principal;
      created_at = timestamp_of_unix at;
      expires_at = timestamp_of_unix (at +. t.ttl);
    }
  in
  t.sessions <- s :: t.sessions;
  save t;
  (s, id, page)

(** The live session with this id, if any. *)
let find t id =
  let h = hash_id id and now = now () in
  List.find_opt (fun s -> String.equal s.hash h && live ~now s) t.sessions

let remove t id =
  let h = hash_id id in
  t.sessions <- List.filter (fun s -> not (String.equal s.hash h)) t.sessions;
  save t

(** End every session of [principal], except the one with id [except]. *)
let remove_principal ?except t principal =
  let keep = Option.map hash_id except in
  t.sessions <-
    List.filter (fun s -> (not (Handle.equal s.principal principal)) || Some s.hash = keep) t.sessions;
  save t

(* ---------- Failed logins ---------- *)

(** At most [max_failures] failed logins per handle within [window] seconds;
    further attempts are refused without checking the password until the
    oldest failure leaves the window. In memory only: a restart forgets. *)
module Limiter = struct
  let max_failures = 5
  let window = 900.

  type t = (string, float list) Hashtbl.t

  let v () : t = Hashtbl.create 16

  let recent (t : t) key now =
    List.filter (fun at -> now -. at < window) (Option.value (Hashtbl.find_opt t key) ~default:[])

  (** [Some seconds] to wait if [key] may not try now. *)
  let retry_after (t : t) key =
    let now = Unix.gettimeofday () in
    match recent t key now with
    | l when List.length l >= max_failures ->
        let oldest = List.fold_left Float.min now l in
        Some (max 1 (int_of_float (Float.ceil (oldest +. window -. now))))
    | _ -> None

  let failed (t : t) key =
    let now = Unix.gettimeofday () in
    (* Forget stale keys, so that the table only holds the last window. *)
    Hashtbl.filter_map_inplace (fun _ l -> match List.filter (fun at -> now -. at < window) l with [] -> None | l -> Some l) t;
    Hashtbl.replace t key (now :: recent t key now)

  let succeeded (t : t) key = Hashtbl.remove t key
end

let ttl t = t.ttl

let expire_all t ~at = t.sessions <- List.map (fun s -> { s with expires_at = at }) t.sessions
