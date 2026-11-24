(* Who asks (SPEC §9.2): a request authenticated by an API token or a web
   session cookie (with its CSRF token for writes), and what it may reach
   (a project at a role, server admin, oneself). *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1
open Api_http
open Server_state

(* A request authenticates with an API token (Authorization: Bearer) or,
   failing that, with a web session cookie (§9.2, "Web sessions"). A
   cookie-authenticated request that is not GET or HEAD must also carry the
   session's CSRF token in X-CSRF-Token. *)

type credential = Token | Session of string  (** the session id *)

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

let authenticate_with t req =
  match (req.header "authorization", session_cookie req) with
  | Some v, _ when String.starts_with ~prefix:"Bearer " v -> (
      let secret = String.trim (String.sub v 7 (String.length v - 7)) in
      match Registry.authenticate t.registry ~now:(Store.now ()) secret with
      | Some p -> (p, Token)
      | None -> fail (Api_error.unauthenticated "invalid or expired token"))
  | _, Some id -> (
      match find_session t id with
      | Some (_, p) ->
          check_csrf req id;
          (p, Session id)
      | None -> fail (Api_error.unauthenticated "invalid or expired session"))
  | _ -> fail (Api_error.unauthenticated "missing bearer token or session cookie")

let authenticate t req = fst (authenticate_with t req)

let project_for t (caller : Principal.t) pid ~required =
  match Registry.find_project t.registry pid with
  | None -> fail (Api_error.not_found ~what:"project" ("no such project " ^ pid))
  | Some p -> (
      match Registry.role t.registry caller p with
      | None -> fail (Api_error.not_found ~what:"project" ("no such project " ^ pid))
      | Some role when not (Role.at_least role ~required) -> fail (Api_error.forbidden (Role.to_string required))
      | Some role ->
          let store =
            match Stores.find t.stores pid with Some s -> s | None -> fail (Api_error.not_found ~what:"project" ("no such project " ^ pid))
          in
          (* Reads and writes see pushed commits (§9.2). *)
          Publish.process t p (Store.sync store);
          (p, role, store))

let require_server_admin (caller : Principal.t) =
  if not caller.server_admin then fail (Api_error.forbidden "server admin")

let require_self_or_admin (caller : Principal.t) h =
  if not (caller.server_admin || Handle.equal caller.handle h) then fail (Api_error.forbidden "server admin")


type token_op = List_tokens | Create_token | Revoke_token

(* Who may manage [target]'s API tokens (SPEC §1.2, §9.2): one rule per
   operation, read off one match. Listing and revoking: itself, a server
   admin, or, for an agent, its sponsor. Creating: a server admin, or for
   an agent its sponsor, or a human for itself; never an agent for itself,
   admin or not (Ilias on r63bnzvn): an agent's tokens are issued by a
   person, so revoking them cuts it off. *)
let token_access t (caller : Principal.t) op target =
  let self = Handle.equal caller.handle target in
  let sponsor =
    match Handle.Map.find_opt target t.registry.principals with
    | Some { V1.Principal.kind = Agent; sponsor = Some s; _ } -> Handle.equal s caller.handle
    | _ -> false
  in
  let allowed, who =
    match op with
    | List_tokens -> (self || caller.server_admin || sponsor, "itself, a server admin, or an agent's sponsor")
    | Revoke_token -> (self || caller.server_admin || sponsor, "itself, a server admin, or an agent's sponsor")
    | Create_token ->
        let agent_for_itself = self && caller.kind = Agent in
        ( (not agent_for_itself) && (caller.server_admin || sponsor || self),
          "a server admin, the agent's sponsor, or a human for itself (never an agent for itself)" )
  in
  if not allowed then fail (Api_error.forbidden who)
