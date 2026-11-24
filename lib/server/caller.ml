(* Who asks (wq8n4gkc). See caller.mli. *)

open Coalesce_api
open V1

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
