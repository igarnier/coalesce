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
  | Op_error (Op.Precondition _) -> conflict "precondition" msg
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
  | Holds_tasks (h, ids) ->
      conflict "holds_tasks" ~details:[ ("principal", J.handle h); ("tasks", J.list J.id ids) ] msg
  | Busy -> Api_error.make 503 "busy" msg

(* ---------- Request decoding ---------- *)

let body_json (req : request) = match J.decode Fun.id (if req.body = "" then "{}" else req.body) with
  | Ok j -> j
  | Error e -> fail (Api_error.bad_request e)

let decode_body (req : request) f =
  match J.decode_json f (body_json req) with Ok x -> x | Error e -> fail (Api_error.bad_request e)

let query (req : request) k = List.assoc_opt k req.query

let parse_id s = match Id.of_string s with Ok id -> id | Error e -> fail (Api_error.bad_request e)
let parse_handle s = match Handle.of_string s with Ok h -> h | Error e -> fail (Api_error.bad_request e)

