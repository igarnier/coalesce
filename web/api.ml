(* The web UI's HTTP calls to API v1 (SPEC §9.2), as data.

   Pure: update functions return [Http] commands describing requests, and
   the browser side (transport.ml) performs them with fetch(), adding the
   credentials. The native tests answer them with canned responses. *)

open Coalesce_core
open Coalesce_api

type meth = GET | POST | PUT | PATCH | DELETE

let meth_to_string = function
  | GET -> "GET"
  | POST -> "POST"
  | PUT -> "PUT"
  | PATCH -> "PATCH"
  | DELETE -> "DELETE"

type body =
  | No_body
  | Json of J.t
  | Blob of Dom.js_object  (** raw bytes, e.g. a File picked by the user (artifact upload) *)

type request = {
  meth : meth;
  path : string list;  (** segments under /api/v1, not encoded; a segment may contain '/' (artifact paths) *)
  query : (string * string) list;
  body : body;
  if_match : string option;  (** a task etag (SPEC §8.3) *)
}

(** [status] is 0 when the server could not be reached; [text] then says why. *)
type response = { status : int; text : string }

(** Perform [request], then send the message built from its response. *)
type 'msg Dom.Cmd.t += Http of request * (response -> 'msg)

let request ?(query = []) ?(body = No_body) ?if_match meth path = { meth; path; query; body; if_match }
let get ?query path = request ?query GET path

(* ---------- URLs ---------- *)

let pct_encode ~keep s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> Buffer.add_char b c
      | c when String.contains keep c -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b

(** The URL of [r], relative to the page's origin. *)
let url r =
  V1.prefix
  ^ String.concat "" (List.map (fun s -> "/" ^ pct_encode ~keep:"/" s) r.path)
  ^
  match r.query with
  | [] -> ""
  | q -> "?" ^ String.concat "&" (List.map (fun (k, v) -> pct_encode ~keep:"" k ^ "=" ^ pct_encode ~keep:"" v) q)

(* ---------- Responses ---------- *)

type error = V1.Api_error.t

let ok r = r.status >= 200 && r.status < 300

let error_of_response r : error =
  if r.status = 0 then V1.Api_error.make 0 "unreachable" ("cannot reach the server: " ^ r.text)
  else
    match J.decode (V1.Api_error.of_json ~status:r.status) r.text with
    | Ok e -> e
    | Error _ -> V1.Api_error.make r.status "unexpected" (Printf.sprintf "HTTP %d: %s" r.status (String.trim r.text))

(** Decode a successful response with [f], or return the API error. *)
let decode f r =
  if ok r then
    match J.decode f r.text with
    | Ok x -> Ok x
    | Error e -> Error (V1.Api_error.make r.status "unexpected" ("unexpected response from the server: " ^ e))
  else Error (error_of_response r)

(** A sentence for the user: the server's message, plus the details that
    say what to do (SPEC §9.2, Errors). *)
let describe (e : error) =
  let field k = function `Assoc l -> List.assoc_opt k l | _ -> None in
  let str k = match List.assoc_opt k e.details with Some (`String s) -> Some s | _ -> None in
  let extra =
    match e.code with
    | "conflict" -> (
        let unsatisfied =
          match List.assoc_opt "unsatisfied" e.details with
          | Some (`List l) ->
              List.filter_map
                (fun j ->
                  match (field "id" j, field "state" j) with
                  | Some (`String id), Some (`String st) -> Some (id ^ " " ^ st)
                  | _ -> None)
                l
          | _ -> []
        in
        (match str "reason" with Some r -> [ "reason: " ^ r ] | None -> [])
        @ (match str "owner" with Some o -> [ "owner: " ^ o ] | None -> [])
        @ match unsatisfied with [] -> [] | l -> [ "unsatisfied: " ^ String.concat ", " l ])
    | "precondition_failed" -> [ "the task changed since it was loaded; reload it and try again" ]
    | "invariant_violation" -> (
        match List.assoc_opt "violations" e.details with
        | Some (`List l) ->
            List.filter_map
              (fun j -> match field "message" j with Some (`String m) -> Some m | _ -> None)
              l
        | _ -> [])
    | "read_only" -> (
        match List.assoc_opt "problems" e.details with
        | Some (`List l) -> List.filter_map (function `String s -> Some s | _ -> None) l
        | _ -> [])
    | "forbidden" -> ( match str "required_role" with Some r -> [ "requires the " ^ r ^ " role" ] | None -> [])
    | _ -> []
  in
  let msg = if e.message = "" then e.code else e.message in
  match extra with [] -> msg | l -> msg ^ " (" ^ String.concat "; " l ^ ")"

(* ---------- Requests ---------- *)

type project = { id : string; name : string; role : V1.Role.t }

let project_of_json j =
  { id = J.req "id" J.get_string j; name = J.req "name" J.get_string j; role = J.req "role" V1.Role.of_json j }

(** A read: a request and the decoder of its answer, one per resource that
    several pages read (xmtg3j0s), so that they decode it alike. *)
type 'a read = { request : request; answer : response -> ('a, error) result }

(** The command of a read, its answer given to [k]. *)
let read r k = Http (r.request, fun resp -> k (r.answer resp))

let whoami = { request = get [ "whoami" ]; answer = decode V1.Principal.of_json }
let principals = { request = get [ "principals" ]; answer = decode (J.get_list V1.Principal.of_json) }
let profiles = { request = get [ "profiles" ]; answer = decode (J.get_list V1.Profile.entry_of_json) }
let members p = { request = get [ "projects"; p; "members" ]; answer = decode (J.get_list V1.Member.of_json) }
let projects = get [ "projects" ]

(** A membership's changes (PUT and DELETE /projects/{p}/members/{h}),
    written once for the pages that make them (xmtg3j0s). [reassign_to]:
    who takes over the open tasks the member leaves (SPEC §9.2). *)
let set_role ?(reassign_to = "") p h role =
  let fields = [ ("role", `String role) ] @ if reassign_to = "" then [] else [ ("reassign_to", `String reassign_to) ] in
  request PUT [ "projects"; p; "members"; Handle.to_string h ] ~body:(Json (`Assoc fields))

let remove_member ?(reassign_to = "") p h =
  request DELETE [ "projects"; p; "members"; Handle.to_string h ]
    ~query:(if reassign_to = "" then [] else [ ("reassign_to", reassign_to) ])
let tasks ?(query = []) p = get ~query [ "projects"; p; "tasks" ]
let task p id = get [ "projects"; p; "tasks"; Id.to_string id ]
(** A task's context; [limit]: only the latest items of its timeline
    (j8kjmqq1: the page does not fetch what it does not show). *)
let context ?limit p id =
  get ~query:(match limit with Some n -> [ ("limit", string_of_int n) ] | None -> []) [ "projects"; p; "tasks"; Id.to_string id; "context" ]

let patch ?etag p id (patch : Op.patch) =
  request PATCH [ "projects"; p; "tasks"; Id.to_string id ] ~body:(Json (V1.Request.patch_to_json patch)) ?if_match:etag

(** POST /projects/{p}/tasks/{id}/{action} (start, claim, complete, ...). *)
let action p id name fields = request POST [ "projects"; p; "tasks"; Id.to_string id; name ] ~body:(Json (`Assoc fields))

let post_entry ?(resolve = false) p id kind body =
  request POST [ "projects"; p; "tasks"; Id.to_string id; "entries" ]
    ~body:
      (Json
         (`Assoc
           ([ ("kind", `String kind); ("body", `String body) ] @ if resolve then [ ("resolve", `Bool true) ] else [])))

let artifact_path p id path = [ "projects"; p; "tasks"; Id.to_string id; "artifacts"; path ]
let put_artifact p id path file = request PUT (artifact_path p id path) ~body:(Blob file)

(** Fetch [request] and hand the body to the user as a file named [filename]
    (artifacts need the credentials, so a plain link would not do). The
    message gets the response: its [text] is empty on success. *)
type 'msg Dom.Cmd.t += Download of request * string * (response -> 'msg)
