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
   cookie-authenticated request, whatever its method, must also carry the
   session's page token in X-Coalesce-Page-Token (jttk1nm8): the browser
   sends the cookie to any server on the host name, any port; the token is
   only in the page's own storage, per origin. *)

let page_header = "x-coalesce-page-token"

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

let check_page_token (req : request) (s : Sessions.session) =
  match req.header page_header with
  | Some tok when Sessions.page_token_ok s (String.trim tok) -> ()
  | _ ->
      fail
        (Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "page_token") ]
           "missing or wrong X-Coalesce-Page-Token header (required with a session cookie: sign in again)")

let authenticate t req =
  match (req.header "authorization", session_cookie req) with
  | Some v, _ when String.starts_with ~prefix:"Bearer " v -> (
      let secret = String.trim (String.sub v 7 (String.length v - 7)) in
      match Registry.authenticate t.registry ~now:(Store.now ()) secret with
      | Some (p, tok) -> of_token p tok
      | None -> fail (Api_error.unauthenticated "invalid or expired token"))
  | _, Some id -> (
      match find_session t id with
      | Some (s, p) ->
          check_page_token req s;
          of_session p id
      | None -> fail (Api_error.unauthenticated "invalid or expired session"))
  | _ -> fail (Api_error.unauthenticated "missing bearer token or session cookie")

(* A host older than the marks this server needs (7b; Ilias's d of
   860ef7ac): refused, so that no host runs without them. Its version on
   every host-marked request, absent: 0; one that is not an integer is a
   400, as an unknown X-Coalesce-Via. *)
let host_too_old marks =
  Api_error.make
    ~details:[ ("reason", J.string "host_too_old"); ("marks", J.int marks); ("needed", J.int Coalesce_core.Hosted.min_host_marks) ]
    409 "conflict"
    (Printf.sprintf "this server needs agent hosts that write the typed marks (version %d), this one writes %d: upgrade coalesce"
       Coalesce_core.Hosted.min_host_marks marks)

let host_marks (req : request) =
  match req.header "x-coalesce-marks" with
  | None -> 0
  | Some v -> (
      match int_of_string_opt (String.trim v) with
      | Some n -> n
      | None -> fail (Api_error.bad_request ("X-Coalesce-Marks: not an integer: " ^ v)))

(* Written by the agent host as itself (SPEC §5.1, §9.2): its own client's
   writes carry X-Coalesce-Via: host; only an agent has a host. A request
   may carry it only so. *)
let via_host (req : request) caller =
  match req.header "x-coalesce-via" with
  | None -> false
  | Some "host" when kind caller = Principal.Agent ->
      let marks = host_marks req in
      if marks < Coalesce_core.Hosted.min_host_marks then fail (host_too_old marks);
      true
  | Some "host" -> fail (Api_error.bad_request "X-Coalesce-Via: host: only an agent principal has a host")
  | Some v -> fail (Api_error.bad_request ("X-Coalesce-Via: unknown value " ^ v))

(* Who acts, for the operations (Op.actor_kind): the mark read first, so
   that a person's request carrying it is a 400 here too. *)
let actor_kind req caller : Coalesce_core.Op.actor_kind =
  let marked = via_host req caller in
  match kind caller with Principal.Human -> Human | Principal.Agent -> Agent { via_host = marked }
