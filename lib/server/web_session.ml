(* Web sessions and passwords (SPEC §1.2): signing in with a password
   (rate limited), the session cookie (Secure behind HTTPS), signing out,
   and changing a password. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1
open Api_http
open Server_state
open Auth

let rate_limited secs =
  Api_error.make 429 "rate_limited" ~details:[ ("retry_after", J.int secs) ] "too many failed attempts; retry later"

(* Behind a TLS-terminating proxy that says so, the cookie is [Secure]. *)
let forwarded_https (req : request) =
  let first s = String.trim (List.hd (String.split_on_char ',' s)) in
  (match req.header "x-forwarded-proto" with
  | Some p -> String.lowercase_ascii (first p) = "https"
  | None -> false)
  ||
  match req.header "forwarded" with
  | Some f ->
      List.exists
        (fun kv -> String.trim kv = "proto=https")
        (String.split_on_char ';' (String.lowercase_ascii (first f)))
  | None -> false

let session_cookie_header t req ~value ~max_age =
  ( "set-cookie",
    Printf.sprintf "%s=%s; Path=/api; Max-Age=%d; HttpOnly; SameSite=Strict%s" Sessions.cookie_name value max_age
      (if t.secure_cookies || forwarded_https req then "; Secure" else "") )

(* The page token only in the sign-in's answer: never again. *)
let session_body ?page_token (s : Sessions.session) principal =
  Session.to_json { principal; page_token; expires_at = s.expires_at }

(* Neither cached nor stored on the way (the sign-in's answer carries the
   page token). *)
let no_store = ("cache-control", "no-store")

(* Check [password] against [p]'s hash, within the failed-attempt limit for
   [key]. An unknown handle, or one without a password, costs a verification
   too, so that timing does not tell them apart. *)
let check_password t ~key (p : Principal.t option) password =
  Option.iter (fun secs -> fail (rate_limited secs)) (Sessions.Limiter.retry_after t.login_limiter key);
  let encoded = Option.bind p (fun (p : Principal.t) -> Handle.Map.find_opt p.handle t.registry.passwords) in
  let ok =
    String.length password <= Password.max_length
    &&
    match encoded with
    | Some encoded -> Password.verify ~encoded password
    | None ->
        ignore (Password.verify ~encoded:(Password.dummy ()) password);
        false
  in
  if ok then Sessions.Limiter.succeeded t.login_limiter key else Sessions.Limiter.failed t.login_limiter key;
  ok

(* The session, with its page token checked as for every cookie request
   (jttk1nm8): reading it, or ending it, needs the page's token too. *)
let current_session t req =
  match session_cookie req with
  | None -> fail (Api_error.unauthenticated "no session cookie")
  | Some id -> (
      match find_session t id with
      | Some (s, p) ->
          check_page_token req s;
          (id, s, p)
      | None -> fail (Api_error.unauthenticated "invalid or expired session"))

let handle t (req : request) =
  match req.meth with
  | `POST ->
      let handle, password =
        decode_body req (fun j -> (J.req "handle" J.get_string j, J.req "password" J.get_string j))
      in
      let principal =
        match Handle.of_string handle with
        | Ok h -> (
            match active_principal t h with Some ({ kind = Human; _ } as p) -> Some p | _ -> None)
        | Error _ -> None
      in
      if not (check_password t ~key:handle principal password) then
        fail (Api_error.unauthenticated "wrong handle or password");
      let p = Option.get principal in
      (* A new id at every login; the browser's previous session ends. *)
      Option.iter (Sessions.remove t.sessions) (session_cookie req);
      let s, id, page_token = Sessions.create t.sessions p.handle in
      json ~status:201
        ~headers:[ session_cookie_header t req ~value:id ~max_age:(int_of_float (Sessions.ttl t.sessions)); no_store ]
        (session_body ~page_token s p)
  | `GET ->
      let _, s, p = current_session t req in
      json ~headers:[ no_store ] (session_body s p)
  | `DELETE ->
      let id, _, _ = current_session t req in
      Sessions.remove t.sessions id;
      json ~headers:[ session_cookie_header t req ~value:"" ~max_age:0; no_store ] (`Assoc [])
  | _ -> fail (Api_error.not_found "no such endpoint")

let set_password t (req : request) (caller : Caller.t) h =
  require_self_or_admin caller h;
  let target =
    match Handle.Map.find_opt h t.registry.principals with
    | Some p -> p
    | None -> fail (Api_error.not_found "no such principal")
  in
  if target.kind <> Human then fail (Api_error.bad_request "agents authenticate with API tokens only");
  let password, current =
    decode_body req (fun j -> (J.req "password" J.get_string j, J.opt_field "current_password" J.get_string j))
  in
  (match Password.check password with Error e -> fail (Api_error.bad_request ~field:"password" e) | Ok () -> ());
  (* From a web session, one's own password changes only with the current one. *)
  (match Caller.session caller with
  | Some _ when Handle.equal (Caller.handle caller) h ->
      let current = Option.value current ~default:"" in
      if not (check_password t ~key:(Handle.to_string h) (Some target) current) then
        fail
          (Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "current_password") ]
             "wrong or missing current_password")
  | _ -> ());
  let encoded = Password.hash password in
  Registry.set_password t.registry h encoded;
  (* The principal's other sessions end. *)
  Sessions.remove_principal ?except:(Caller.session caller) t.sessions h;
  json (`Assoc [])

