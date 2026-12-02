(* The HTTP side of API v1 (SPEC §9.2), below the handlers: requests and
   responses as values, errors as Api_error raised by [fail], JSON bodies
   and queries decoded, store errors mapped to answers. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1

type response = { status : int; headers : (string * string) list; body : string }

type request = {
  meth : Http.Method.t;
  path : string list;  (** as received, still percent-encoded (review.md 1.9) *)
  query : (string * string) list;
  header : string -> string option;
  body : string;
}

exception Fail of Api_error.t

let fail e = raise (Fail e)

(* ---------- Responses ---------- *)

let json ?(status = 200) ?(headers = []) j =
  { status; headers = ("content-type", "application/json") :: headers; body = J.to_string j ^ "\n" }

let ok_empty () = json (`Assoc [])

let error_response (e : Api_error.t) =
  let headers =
    match (e.code, List.assoc_opt "retry_after" e.details) with
    | "rate_limited", Some (`Int n) -> [ ("retry-after", string_of_int n) ]
    | _ -> []
  in
  json ~status:e.status ~headers (Api_error.to_json e)

(* A 409: its reason (a word for clients to branch on), more details,
   the message. *)
let conflict ?reason ?(details = []) msg =
  let details = match reason with Some r -> ("reason", J.string r) :: details | None -> details in
  Api_error.make ~details 409 "conflict" msg

let store_error (e : Store.error) =
  let conflict reason ?details msg = conflict ~reason ?details msg in
  let msg = Format.asprintf "%a" Store.pp_error e in
  match e with
  | Op_error (Op.Not_found _) -> Api_error.not_found msg
  | Op_error (Op.Already_exists _) -> conflict "already_exists" msg
  | Op_error (Op.Not_member _) -> Api_error.bad_request msg
  | Op_error (Op.Not_owner { owner; _ }) -> conflict "not_owner" ~details:[ ("owner", J.handle owner) ] msg
  | Op_error (Op.Host_fields_by_host _) -> Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "host_fields") ] msg
  | Op_error (Op.Not_yours _) -> Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "not_yours") ] msg
  | Op_error (Op.Hosted_right _) -> Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "hosted") ] msg
  | Op_error (Op.Hosted_stale _) -> conflict "stale" msg
  | Op_error (Op.Steal_required { owner; _ }) ->
      conflict "steal_required" ~details:[ ("owner", J.handle owner) ] msg
  | Op_error (Op.Not_ready { unsatisfied; _ }) ->
      conflict "not_ready"
        ~details:
          [
            ( "unsatisfied",
              J.list
                (fun (p, s) -> J.obj J.[ "id" @: id p; "state" @: string (State.Prereq.to_string s) ])
                unsatisfied );
          ]
        msg
  | Op_error (Op.Precondition { field; _ }) ->
      conflict "precondition" ?details:(Option.map (fun f -> [ ("field", J.string f) ]) field) msg
  | Op_error (Op.Invariant vs) ->
      Api_error.make 422 "invariant_violation" msg
        ~details:
          [
            ( "violations",
              J.list
                (fun v ->
                  J.obj
                    J.
                      [
                        "invariant" @: string (Validate.invariant v);
                        "code" @: string (Validate.code v);
                        "message" @: string (Format.asprintf "%a" Validate.pp_violation v);
                      ])
                vs );
          ]
  | Read_only ps -> Api_error.make 423 "read_only" msg ~details:[ ("problems", J.list J.string ps) ]
  | Precondition_failed { actual; _ } ->
      Api_error.make 412 "precondition_failed" msg
        ~details:(match actual with Some a -> [ ("etag", J.string a) ] | None -> [])
  | Bad_request m -> Api_error.bad_request m
  | Question_open by -> conflict "question_open" ~details:[ ("asker", J.handle by) ] msg
  | Path_conflict _ -> conflict "path_conflict" msg
  | Too_many_artifacts n -> conflict "too_many_artifacts" ~details:[ ("limit", `Int n) ] msg
  | Host_question h -> conflict "host_question" ~details:[ ("agent", J.handle h) ] msg
  | Holds_tasks (h, ids) ->
      conflict "holds_tasks" ~details:[ ("principal", J.handle h); ("tasks", J.list J.id ids) ] msg
  | Not_a_person _ -> Api_error.make 403 "forbidden" ~details:[ ("reason", J.string "not_a_person") ] msg
  | Busy -> Api_error.make 503 "busy" msg

(* The registry's refusals (its integrity rules) as answers. *)
let registry_error : Registry.error -> Api_error.t = function
  | Principal_exists -> conflict ~reason:"already_exists" "principal exists"
  | No_such_principal -> Api_error.not_found "no such principal"
  | Profile_for_non_agent -> Api_error.bad_request ~field:"profile" "only agents have a profile"
  | No_such_profile name -> Api_error.bad_request ~field:"profile" ("no such profile " ^ name)
  | Profile_not_found -> Api_error.not_found "no such profile"
  | Profile_in_use users ->
      conflict ~reason:"in_use" ("the profile is in use by " ^ String.concat ", " (List.map Handle.to_string users))
  | Github_taken { login; by } ->
      conflict ~reason:"github_taken" (Printf.sprintf "GitHub login %s is already %s's" login (Handle.to_string by))
  | Last_admin -> conflict ~reason:"last_admin" "the project's last admin"
  | Project_exists pid -> conflict ~reason:"already_exists" ("project exists: " ^ pid)
  | Sponsor_for_non_agent -> Api_error.bad_request ~field:"sponsor" "only agents have a sponsor"
  | No_sponsor -> Api_error.bad_request ~field:"sponsor" "an agent needs a sponsor (the human accountable for it)"
  | Sponsor_unknown s -> Api_error.bad_request ~field:"sponsor" ("no such principal " ^ Handle.to_string s)
  | Sponsor_not_human s -> Api_error.bad_request ~field:"sponsor" (Handle.to_string s ^ " is not a human")
  | Sponsor_disabled s -> Api_error.bad_request ~field:"sponsor" (Handle.to_string s ^ " is disabled")

let or_fail = function Ok x -> x | Error e -> fail (registry_error e)

(* ---------- Request decoding ---------- *)

let body_json (req : request) = match J.decode Fun.id (if req.body = "" then "{}" else req.body) with
  | Ok j -> j
  | Error e -> fail (Api_error.bad_request e)

let decode_body (req : request) f =
  match J.decode_json f (body_json req) with Ok x -> x | Error e -> fail (Api_error.bad_request e)

let query (req : request) k = List.assoc_opt k req.query

let parse_id s = match Id.of_string s with Ok id -> id | Error e -> fail (Api_error.bad_request e)
let parse_handle s = match Handle.of_string s with Ok h -> h | Error e -> fail (Api_error.bad_request e)

