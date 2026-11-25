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

let session_cookie = Caller.session_cookie
let active_principal = Caller.active_principal
let find_session = Caller.find_session
let check_page_token = Caller.check_page_token
let authenticate = Caller.authenticate

(* An agent's write, charged against its principal's limits (drpj9vnv):
   past one, 429 rate_limited with Retry-After. People are not limited. *)
let charge t (caller : Caller.t) ?writes ?tasks ?bytes () =
  if Caller.kind caller = Principal.Agent then
    match Write_limits.charge t.write_limits (Caller.handle caller) ?writes ?tasks ?bytes () with
    | Ok () -> ()
    | Error (Rate.Wait { what; limit; per; seconds }) ->
        fail
          (Api_error.make 429 "rate_limited"
             ~details:[ ("retry_after", J.int (int_of_float seconds)) ]
             (Printf.sprintf "rate limited: an agent writes at most %d %s %s; retry in %.0f s" limit what per seconds))
    | Error (Rate.Over { what; limit; per }) ->
        fail (Api_error.make 413 "too_large" (Printf.sprintf "more than an agent's limit in one write: at most %d %s %s" limit what per))

(* A project as [caller] sees it: absent outside a restricted token's
   projects, at the role it has there (capped). A write's access (member
   or admin) is where every write to a project passes: an agent's is
   charged there, once (drpj9vnv). *)
let project_for t (caller : Caller.t) pid ~required =
  match Registry.find_project t.registry pid with
  | None -> fail (Api_error.not_found ~what:Project ("no such project " ^ pid))
  | Some p -> (
      match Caller.role_in caller t.registry p with
      | None -> fail (Api_error.not_found ~what:Project ("no such project " ^ pid))
      | Some role when not (Role.at_least role ~required) -> fail (Api_error.forbidden (Role.to_string required))
      | Some role ->
          if Role.at_least required ~required:Role.Member then charge t caller ~writes:1 ();
          let store =
            match Stores.find t.stores pid with Some s -> s | None -> fail (Api_error.not_found ~what:Project ("no such project " ^ pid))
          in
          (* Reads and writes see pushed commits (§9.2). *)
          Publish.process t p (Store.sync store);
          (p, role, store))

let require_server_admin (caller : Caller.t) = if not (Caller.server_admin caller) then fail (Api_error.forbidden "server admin")

let require_self_or_admin (caller : Caller.t) h =
  if not (Caller.server_admin caller || Handle.equal (Caller.handle caller) h) then fail (Api_error.forbidden "server admin")


type token_op = List_tokens | Create_token | Revoke_token

(* Who may manage [target]'s API tokens (SPEC §1.2, §9.2): one rule per
   operation, read off one match. Listing and revoking: itself, a server
   admin, or, for an agent, its sponsor. Creating: a server admin, or for
   an agent its sponsor, or a human for itself; never an agent for itself,
   admin or not (Ilias on r63bnzvn): an agent's tokens are issued by a
   person, so revoking them cuts it off. *)
let token_access t (caller : Caller.t) op target =
  (* A restricted token manages no token (wq8n4gkc): it could otherwise
     undo its own restriction. *)
  if Caller.restricted caller then fail (Api_error.forbidden "an unrestricted token or a web session");
  let me = Caller.handle caller in
  let self = Handle.equal me target in
  let sponsor =
    match Handle.Map.find_opt target t.registry.principals with
    | Some { V1.Principal.kind = Agent; sponsor = Some s; _ } -> Handle.equal s me
    | _ -> false
  in
  let admin = Caller.server_admin caller in
  let allowed, who =
    match op with
    | List_tokens -> (self || admin || sponsor, "itself, a server admin, or an agent's sponsor")
    | Revoke_token -> (self || admin || sponsor, "itself, a server admin, or an agent's sponsor")
    | Create_token ->
        let agent_for_itself = self && Caller.kind caller = Agent in
        ( (not agent_for_itself) && (admin || sponsor || self),
          "a server admin, the agent's sponsor, or a human for itself (never an agent for itself)" )
  in
  if not allowed then fail (Api_error.forbidden who)
