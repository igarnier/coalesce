(* Who asks (wq8n4gkc). See caller.mli. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1
open Api_http
open Server_state

type restriction = { projects : string list option; role_cap : Role.t option }
type credential = Token of { id : string; restriction : restriction option } | Session of string
type t = { principal : Principal.t; credential : credential }

let of_token principal (tok : Registry.token) =
  let restriction =
    if tok.projects = None && tok.role_cap = None then None else Some { projects = tok.projects; role_cap = tok.role_cap }
  in
  { principal; credential = Token { id = tok.id; restriction } }

let of_session principal id = { principal; credential = Session id }
let restriction t = match t.credential with Token { restriction; _ } -> restriction | Session _ -> None
let restricted t = restriction t <> None
let handle t = t.principal.handle
let kind t = t.principal.kind
let server_admin t = t.principal.server_admin && not (restricted t)
let principal t = if restricted t then { t.principal with server_admin = false } else t.principal
let session t = match t.credential with Session id -> Some id | Token _ -> None
let token_id t = match t.credential with Token { id; _ } -> Some id | Session _ -> None

let sees_project t pid =
  match restriction t with Some { projects = Some l; _ } -> List.mem pid l | _ -> true

let role_in t registry (p : Registry.project) =
  if not (sees_project t p.id) then None
  else
    match (Registry.role registry t.principal p, restriction t) with
    | Some r, Some { role_cap = Some cap; _ } -> Some (if Role.at_least r ~required:cap then cap else r)
    | r, _ -> r

(* ---------- Authentication: the only way to a caller ---------- *)

(* A request authenticates with an API token (Authorization: Bearer) or,
   failing that, with a web session cookie (§9.2, "Web sessions"). A
   cookie-authenticated request that is not GET or HEAD must also carry the
   session's CSRF token in X-CSRF-Token. *)

let csrf_header = "x-csrf-token"

let session_cookie (req : request) =
  match req.header "cookie" with
  | None -> None
  | Some v ->
      List.find_map
        (fun kv ->
          match String.index_opt kv '=' with
          | Some i when String.trim (String.sub kv 0 i) = Sessions.cookie_name ->
              Some (String.trim (String.sub kv (i + 1) (String.length kv - i - 1)))
          | _ -> None)
        (String.split_on_char ';' v)

let active_principal t h =
  match Handle.Map.find_opt h t.registry.principals with
  | Some (p : Principal.t) when not p.disabled -> Some p
  | _ -> None

(* The live session [id] and its principal, if still enabled. *)
let find_session t id =
  match Sessions.find t.sessions id with
  | Some s -> Option.map (fun p -> (s, p)) (active_principal t s.principal)
  | None -> None

let equal_constant_time a b =
  String.length a = String.length b
  &&
  let d = ref 0 in
  String.iteri (fun i c -> d := !d lor (Char.code c lxor Char.code b.[i])) a;
  !d = 0

let check_csrf (req : request) id =
  match req.meth with
  | `GET | `HEAD -> ()
  | _ -> (
      match req.header csrf_header with
      | Some tok when equal_constant_time (String.trim tok) (Sessions.csrf_token id) -> ()
      | _ ->
          fail
            (Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "csrf") ]
               "missing or wrong X-CSRF-Token header (required with a session cookie)"))

let authenticate t req =
  match (req.header "authorization", session_cookie req) with
  | Some v, _ when String.starts_with ~prefix:"Bearer " v -> (
      let secret = String.trim (String.sub v 7 (String.length v - 7)) in
      match Registry.authenticate t.registry ~now:(Store.now ()) secret with
      | Some (p, tok) -> of_token p tok
      | None -> fail (Api_error.unauthenticated "invalid or expired token"))
  | _, Some id -> (
      match find_session t id with
      | Some (_, p) ->
          check_csrf req id;
          of_session p id
      | None -> fail (Api_error.unauthenticated "invalid or expired session"))
  | _ -> fail (Api_error.unauthenticated "missing bearer token or session cookie")

