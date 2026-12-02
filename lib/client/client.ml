(* Typed client for API v1. Every call returns [Ok value] or [Error e],
   where [e] is either the server's error (SPEC §9.2) or a transport or
   decoding problem. *)

open Coalesce_core
open Coalesce_api
open V1

type error =
  | Api of Api_error.t
  | Transport of string  (** cannot reach the server *)
  | Decode of string  (** unexpected response *)

let pp_error ppf = function
  | Api e -> Format.fprintf ppf "%s" e.message
  | Transport m -> Format.fprintf ppf "cannot reach the server: %s" m
  | Decode m -> Format.fprintf ppf "unexpected response from the server: %s" m

type t = {
  http : Cohttp_eio.Client.t;
  sw : Eio.Switch.t;
  base : Uri.t;  (** e.g. http://127.0.0.1:7777 *)
  token : string option;
  deadline : float;  (** an ordinary request's, in seconds *)
}

let make ?(deadline = Coalesce_request.Deadline.request) ~sw ~net ~server ?token () =
  { http = Cohttp_eio.Client.make ~https:None net; sw; base = Uri.of_string server; token; deadline }

let server t = Uri.to_string t.base
let token_for_child t = t.token
let ( let* ) = Result.bind

(* Idempotency keys (SPEC §9.2): within {!with_idempotency}, each write
   carries the key "<base>:<n>", n counting the writes from 0, so that
   running the same code again with the same base acts only once. *)
type idempotency = { prefix : string; mutable n : int }

let idempotency_key : idempotency Eio.Fiber.key = Eio.Fiber.create_key ()

(** Run [f] with idempotency keys derived from [base] on its writes. [base]
    must identify one logical operation: running it again (a replay) with
    the same base gets the first run's responses. *)
let with_idempotency base f =
  (* Keys are at most 255 characters: a long base is hashed. *)
  let prefix = if String.length base > 200 then Digest.to_hex (Digest.string base) else base in
  Eio.Fiber.with_binding idempotency_key { prefix; n = 0 } f

let idempotency_header meth =
  match (meth, Eio.Fiber.get idempotency_key) with
  | (`POST | `PUT | `PATCH | `DELETE), Some ctx ->
      let n = ctx.n in
      ctx.n <- n + 1;
      [ ("idempotency-key", Printf.sprintf "%s:%d" ctx.prefix n) ]
  | _ -> []

(** Raw request. [path] segments are joined with '/'; each may itself
    contain '/' (artifact paths). *)
let raw t meth ?deadline ?(query = []) ?(headers = []) ?body segments =
  let deadline = Option.value deadline ~default:t.deadline in
  let headers = idempotency_header meth @ headers in
  let path = "/" ^ String.concat "/" segments in
  let uri = Uri.with_query' (Uri.with_path t.base path) query in
  let headers =
    Http.Header.of_list
      ((match t.token with Some tok -> [ ("authorization", "Bearer " ^ tok) ] | None -> [])
      @ (match body with Some _ -> [ ("content-type", "application/json") ] | None -> [])
      @ headers)
  in
  match
    (* A switch per request: cohttp-eio closes a connection only when its
       switch ends, so one on [t.sw] (as long as the client) leaked a
       connection per request in long-running processes (the agent host,
       `coalesce mcp`) until the server ran out of descriptors. *)
    (* Within a deadline (pgp27de4): a server that stops answering blocks
       no caller for ever. Its exceptions sorted (Guard): the peer's, the
       request's error; a bug of ours, said as one. *)
    Coalesce_request.Guard.run @@ fun () ->
    Coalesce_request.Deadline.within deadline @@ fun () ->
    Eio.Switch.run @@ fun sw ->
    let body = Option.map Cohttp_eio.Body.of_string body in
    let resp, rbody = Cohttp_eio.Client.call t.http ~sw ~headers ?body meth uri in
    let content = Eio.Buf_read.(parse_exn take_all) rbody ~max_size:(256 * 1024 * 1024) in
    (Http.Status.to_int (Http.Response.status resp), Http.Response.headers resp, content)
  with
  | Ok (Some r) -> Ok r
  | Ok None -> Error (Transport (Printf.sprintf "no answer within %.0f s" deadline))
  | Error (Peer m) -> Error (Transport m)
  | Error (Unexpected m) -> Error (Transport ("unexpected: " ^ m))

let api_error status body =
  match J.decode (Api_error.of_json ~status) body with
  | Ok e -> Api e
  | Error _ -> Decode (Printf.sprintf "HTTP %d: %s" status (String.trim body))

(** A JSON call under /api/v1 with a decoder for the success body. *)
let call t meth ?deadline ?query ?headers ?body segments decode =
  let* status, _, content = raw t meth ?deadline ?query ?headers ?body ("api" :: "v1" :: segments) in
  if status >= 200 && status < 300 then
    match J.decode decode content with Ok x -> Ok x | Error e -> Error (Decode e)
  else Error (api_error status content)

let ignore_body _ = ()
let id_s = Id.to_string
let h_s = Handle.to_string

(* ---------- Discovery ---------- *)

(** The server's identity (GET /api's "id", bcne8w4x); [None] from a server
    older than it. *)
let server_id t =
  let* status, _, content = raw t `GET [ "api" ] in
  if status <> 200 then Error (api_error status content)
  else match J.decode (J.opt_field "id" J.get_string) content with Ok id -> Ok id | Error e -> Error (Decode e)

let server_sizes t =
  let* status, _, content = raw t `GET [ "api" ] in
  if status <> 200 then Error (api_error status content)
  else
    let pairs = function `Assoc l -> List.map (fun (k, v) -> (k, J.get_int v)) l | _ -> J.fail "expected an object" in
    match J.decode (J.opt_field "sizes" pairs) content with
    | Ok None -> Ok Coalesce_core.Sizes.default
    | Ok (Some l) -> (
        (* Names this client does not know (a newer server's) are left
           out; what it knows is checked as the server's own. *)
        let known = List.filter (fun (k, _) -> Coalesce_core.Sizes.of_name k <> None) l in
        match Coalesce_core.Sizes.of_assoc known with Ok s -> Ok s | Error e -> Error (Decode ("sizes: " ^ e)))
    | Error e -> Error (Decode e)

let versions t =
  let* status, _, content = raw t `GET [ "api" ] in
  if status <> 200 then Error (api_error status content)
  else
    match J.decode (J.req "versions" (J.get_list J.get_string)) content with
    | Ok vs -> Ok vs
    | Error e -> Error (Decode e)

let whoami t = call t `GET [ "whoami" ] Principal.of_json

(* ---------- Projects and members ---------- *)

type project_entry = { id : string; name : string; role : Role.t }

let project_entry_of_json j =
  { id = J.req "id" J.get_string j; name = J.req "name" J.get_string j; role = J.req "role" Role.of_json j }

let projects t = call t `GET [ "projects" ] (J.get_list project_entry_of_json)

let create_project t ~id ~name =
  call t `POST [ "projects" ] ~body:(J.to_string (`Assoc [ ("id", `String id); ("name", `String name) ]))
    project_entry_of_json

(** [warnings]: with its warnings W1–W3 (SPEC §3.6), computed on demand. *)
let project ?(warnings = false) t p =
  call t `GET [ "projects"; p ] ~query:(if warnings then [ ("warnings", "true") ] else []) Project_info.of_json

(** The web UI's page of a task (SPEC §10.2), on this client's server. *)
let task_url t p id =
  let base = Uri.to_string t.base in
  let base = if String.ends_with ~suffix:"/" base then String.sub base 0 (String.length base - 1) else base in
  Printf.sprintf "%s/#/p/%s/tasks/%s" base p (Id.to_string id)

(** Set ([Some]) or remove ([None]) the project's repository (admins). *)
let set_repository t p (r : Project_info.repository option) =
  let body : J.t = `Assoc [ ("repository", match r with Some r -> Project_info.repository_to_json r | None -> `Null) ] in
  call t `PATCH [ "projects"; p ] ~body:(J.to_string body) Project_info.of_json
let set_max_artifacts t p n =
  call t `PATCH [ "projects"; p ] ~body:(J.to_string (`Assoc [ ("max_artifacts", `Int n) ])) Project_info.of_json

(** The principals asked to review every pull request (SPEC §10.4). *)
let set_reviewers t p reviewers =
  let body : J.t = `Assoc [ ("reviewers", `List (List.map (fun h -> `String (h_s h)) reviewers)) ] in
  call t `PATCH [ "projects"; p ] ~body:(J.to_string body) Project_info.of_json

let members t p = call t `GET [ "projects"; p; "members" ] (J.get_list Member.of_json)

(** [reassign_to]: who takes [h]'s open tasks when it becomes a viewer
    (SPEC §1.3); without it, a 409 [holds_tasks] lists them. *)
let set_member ?reassign_to t p h role =
  call t `PUT [ "projects"; p; "members"; h_s h ]
    ~body:(J.to_string (J.obj J.[ "role" @: Role.to_json role; opt "reassign_to" handle reassign_to ]))
    Member.of_json

let remove_member ?reassign_to t p h =
  call t `DELETE [ "projects"; p; "members"; h_s h ]
    ?query:(Option.map (fun k -> [ ("reassign_to", h_s k) ]) reassign_to)
    ignore_body

(* ---------- Tasks ---------- *)

type filter = {
  under : Id.t option;
  owner : Handle.t option;
  status : string option;
  label : string option;
  readiness : State.Readiness.t option;
  leaf : bool option;
  prefix : string option;
  waiting_on : Handle.t option;  (** open questions waiting on this principal *)
}

let no_filter =
  { under = None; owner = None; status = None; label = None; readiness = None; leaf = None; prefix = None; waiting_on = None }

let tasks t p f =
  let q k = Option.map (fun v -> (k, v)) in
  let query =
    List.filter_map Fun.id
      [
        q "under" (Option.map id_s f.under);
        q "owner" (Option.map h_s f.owner);
        q "status" f.status;
        q "label" f.label;
        q "readiness" (Option.map State.Readiness.to_string f.readiness);
        q "waiting_on" (Option.map h_s f.waiting_on);
        q "leaf" (Option.map string_of_bool f.leaf);
        q "prefix" f.prefix;
      ]
  in
  call t `GET [ "projects"; p; "tasks" ] ~query (J.get_list Task_view.of_json)

let task t p id = call t `GET [ "projects"; p; "tasks"; id_s id ] Task_view.of_json

(** Resolve a full id or a unique prefix (≥ 4 characters, SPEC §10.1). *)
let resolve t p s =
  match Id.of_string s with
  | Ok id -> Ok id
  | Error _ when String.length s < 4 || not (Id.is_valid_prefix s) ->
      Error (Api (Api_error.bad_request (Printf.sprintf "%S is not a task id or a prefix of at least 4 characters" s)))
  | Error _ -> (
      let* l = tasks t p { no_filter with prefix = Some s } in
      match l with
      | [ v ] -> Ok v.task.id
      | [] -> Error (Api (Api_error.not_found ("no task matches " ^ s)))
      | l ->
          Error
            (Api
               (Api_error.bad_request
                  (Printf.sprintf "%s is ambiguous: %s" s
                     (String.concat ", " (List.map (fun (v : Task_view.t) -> id_s v.task.id) l))))))

let if_match = function None -> [] | Some e -> [ ("if-match", "\"" ^ e ^ "\"") ]

let create_task t p (c : Op.create) =
  call t `POST [ "projects"; p; "tasks" ] ~body:(J.to_string (Request.create_to_json c)) Write_result.of_json

let edit_task ?etag t p id patch =
  call t `PATCH [ "projects"; p; "tasks"; id_s id ] ~headers:(if_match etag)
    ~body:(J.to_string (Request.patch_to_json patch))
    Write_result.of_json

let delete_task ?etag t p id =
  call t `DELETE [ "projects"; p; "tasks"; id_s id ] ~headers:(if_match etag) Write_result.of_json

let action ?etag t p id name body =
  call t `POST [ "projects"; p; "tasks"; id_s id; name ] ~headers:(if_match etag) ~body:(J.to_string body)
    Write_result.of_json

let move ?etag t p id parent =
  action ?etag t p id "move" (`Assoc [ ("parent", match parent with Some x -> J.id x | None -> `Null) ])

let start ?etag t p id = action ?etag t p id "start" (`Assoc [])
let release ?etag t p id = action ?etag t p id "release" (`Assoc [])
let give_up ?etag t p id ~reason = action ?etag t p id "give_up" (J.obj J.[ "reason" @: string reason ])
let lift ?etag t p id = action ?etag t p id "lift" (`Assoc [])

let wipe_hosted t p = call t `POST [ "projects"; p; "hosted"; "wipe" ] ~body:"{}" (J.req "wiped" J.get_int)

let assign ?etag t p id ?owner ~steal () =
  action ?etag t p id "assign" (J.obj J.[ opt "owner" handle owner; "steal" @: bool steal ])

let claim ?etag t p id ~steal = action ?etag t p id "claim" (J.obj J.[ "steal" @: bool steal ])

let complete ?etag t p id ~force ?reason () =
  action ?etag t p id "complete" (J.obj J.[ "force" @: bool force; opt "reason" string reason ])

(** A reviewer's verdict on a task in review (O13), with what to say. *)
let review t p id ~approve ?(body = "") () =
  action t p id "review"
    (J.obj J.[ "verdict" @: string (if approve then "approve" else "request_changes"); "body" @: string body ])

let reopen ?etag t p id ~reason = action ?etag t p id "reopen" (J.obj J.[ "reason" @: string reason ])
let cancel ?etag t p id ~reason = action ?etag t p id "cancel" (J.obj J.[ "reason" @: string reason ])

let dep_add t p ~dependent ~prereq =
  call t `PUT [ "projects"; p; "tasks"; id_s dependent; "deps"; id_s prereq ] Write_result.of_json

let dep_rm t p ~dependent ~prereq =
  call t `DELETE [ "projects"; p; "tasks"; id_s dependent; "deps"; id_s prereq ] Write_result.of_json

let page_query ?limit ?max_bytes ?before () =
  Option.to_list (Option.map (fun n -> ("limit", string_of_int n)) limit)
  @ Option.to_list (Option.map (fun n -> ("max_bytes", string_of_int n)) max_bytes)
  @ Option.to_list (Option.map (fun c -> ("before", c)) before)

let context ?(inline = false) ?limit ?max_bytes ?before ?(pinned = false) t p id =
  call t `GET [ "projects"; p; "tasks"; id_s id; "context" ]
    ~query:
      ((if inline then [ ("inline", "true") ] else [])
      @ (if pinned then [ ("pinned", "true") ] else [])
      @ page_query ?limit ?max_bytes ?before ())
    Context.of_json

let bundle ?(inline = false) ?before t p id =
  call t `GET [ "projects"; p; "tasks"; id_s id; "context" ]
    ~query:((("bounded", "true") :: (if inline then [ ("inline", "true") ] else [])) @ page_query ?before ())
    V1.Bundle.of_json

let timeline ?limit ?before t p id =
  call t `GET [ "projects"; p; "tasks"; id_s id; "timeline" ] ~query:(page_query ?limit ?before ()) Timeline.list_of_json

(* ---------- Log ---------- *)

let target_segments = function Entry.Project -> [ "project" ] | Entry.Task id -> [ "tasks"; id_s id ]

(** A log's entries, with their keys. *)
let log t p target =
  call t `GET ([ "projects"; p ] @ target_segments target @ [ "entries" ]) (J.get_list Entry_json.logged_of_json)

(** A log's entries (their contents). *)
let entries t p target = Result.map (List.map (fun (l : Entry.logged) -> l.entry)) (log t p target)

let revision_of_json j = J.opt_field "revision" J.get_string j

let post_with ?(headers = []) ?(choices = []) ?(resolve = false) t p target kind body decode =
  call t `POST ~headers
    ([ "projects"; p ] @ target_segments target @ [ "entries" ])
    ~body:
      (J.to_string
         (J.obj
            J.
              [
                "kind" @: string (Entry.kind_to_string kind);
                "body" @: string body;
                (if choices = [] then None else "choices" @: list string choices);
                (if resolve then "resolve" @: bool true else None);
              ]))
    decode

let post ?choices ?resolve t p target kind body = post_with ?choices ?resolve t p target kind body revision_of_json

(** A posted entry: its revision, and its key in its log. *)
type posted = {
  revision : string option;
  entry : Entry.Key.t;
  asks : Handle.Set.t option;  (** for a question it opens: whom it asks *)
}

let posted_of_json j =
  {
    revision = revision_of_json j;
    entry = J.req "entry" (fun v -> J.of_result (Entry.Key.of_string (J.get_string v))) j;
    asks = Option.map Handle.Set.of_list (J.opt_field "asks" (J.get_list J.get_handle) j);
  }

(** The agent host's own writes of entries (SPEC §5.1): a client of its
    own type, whose posts the server marks [via_host]. Its type keeps it
    apart from the plain client: the tools the host serves its agent take
    a plain one, so whatever the agent writes is unmarked. *)
module For_tests = struct
  let json_body t meth segments body =
    let* status, _, content = raw t meth ~body ("api" :: "v1" :: segments) in
    Ok (status, content)
end

module As_host = struct
  (* The marks this host writes (7b): the server refuses a host below its
     minimum at every host-marked request. *)
  let host_marks = ("x-coalesce-marks", string_of_int Coalesce_core.Hosted.marks_version)
  type nonrec t = { client : t }

  let of_client client = { client }

  let post ?choices ?resolve h p target kind body =
    post_with ~headers:[ ("x-coalesce-via", "host"); host_marks ] ?choices ?resolve h.client p target kind body posted_of_json

  let edit_task ?etag h p id patch =
    call h.client `PATCH [ "projects"; p; "tasks"; id_s id ]
      ~headers:(("x-coalesce-via", "host") :: host_marks :: if_match etag)
      ~body:(J.to_string (Request.patch_to_json patch))
      Write_result.of_json

  let update_hosted h p id updates =
    call h.client `POST [ "projects"; p; "tasks"; id_s id; "hosted" ]
      ~headers:[ ("x-coalesce-via", "host"); host_marks ]
      ~body:(J.to_string (Hosted_json.updates_to_json updates))
      Write_result.of_json
end

let artifacts t p target =
  call t `GET ([ "projects"; p ] @ target_segments target @ [ "artifacts" ]) (J.get_list J.get_string)

let artifact t p target path =
  let* status, _, content =
    raw t `GET ([ "api"; "v1"; "projects"; p ] @ target_segments target @ [ "artifacts"; path ])
  in
  if status = 200 then Ok content else Error (api_error status content)

let put_artifact t p target path content =
  let* status, _, body =
    raw t `PUT
      ~headers:[ ("content-type", "application/octet-stream") ]
      ([ "api"; "v1"; "projects"; p ] @ target_segments target @ [ "artifacts"; path ])
      ~body:content
  in
  if status = 200 then
    match J.decode revision_of_json body with Ok r -> Ok r | Error e -> Error (Decode e)
  else Error (api_error status body)

let remove_artifact t p target path =
  call t `DELETE ([ "projects"; p ] @ target_segments target @ [ "artifacts"; path ]) revision_of_json

(* ---------- Inbox ---------- *)

let inbox ?project ?wait t =
  let query =
    List.filter_map Fun.id
      [
        Option.map (fun p -> ("project", p)) project;
        Option.map (fun w -> ("wait", string_of_int w)) wait;
      ]
  in
  (* A long poll: its own wait, then the deadline's margin. *)
  let deadline = Option.map (fun w -> float_of_int w +. Coalesce_request.Deadline.long_poll_margin) wait in
  call t `GET [ "inbox" ] ?deadline ~query (J.get_list Notification.of_json)

let ack t which =
  let body =
    match which with
    | `All -> J.obj J.[ "all" @: bool true ]
    | `Ids l -> J.obj J.[ "ids" @: list string l ]
  in
  call t `POST [ "inbox"; "ack" ] ~body:(J.to_string body) (J.req "acked" J.get_int)

(* ---------- Live updates ---------- *)

(** Read the live-updates stream (GET /api/v1/events, SPEC §6.3), calling
    [f] on each event, in order, until it returns [`Stop] (the connection is
    then closed) or the server ends the stream. [projects] restricts the
    stream to these projects. *)

(* An SSE body read to its end, or until [f] says [`Stop] (xmtg3j0s: the
   one loop of the client's live stream and the control plane's events):
   the events of each chunk in order, then the decoder's failure if any
   (past its bounds, bgpv2ctd), which ends the stream. [Error (`Event e)]:
   [f]'s own error. Run inside a request's guard: the decoder and [f] are
   code of ours there (Guard.ours), so that a bug in either is not read as
   the peer's. *)
let read_events body f =
  let decoder = Sse.decoder () and buf = Cstruct.create 4096 in
  let rec loop (events, failed) =
    match events with
    | [] -> (
        match failed with
        | Some why -> Error (`Stream why)
        | None -> (
            match Eio.Flow.single_read body buf with
            | n -> loop (Coalesce_request.Guard.ours (fun () -> Sse.feed decoder (Cstruct.to_string ~len:n buf)))
            | exception End_of_file -> Ok ()))
    | e :: rest -> (
        match Coalesce_request.Guard.ours (fun () -> f e) with
        | Error err -> Error (`Event err)
        | Ok `Stop -> Ok ()
        | Ok `Continue -> loop (rest, failed))
  in
  loop ([], None)

let events ?(projects = []) t (f : Live.t -> [ `Continue | `Stop ]) =
  let query = if projects = [] then [] else [ ("project", String.concat "," projects) ] in
  let uri = Uri.with_query' (Uri.with_path t.base (V1.prefix ^ "/events")) query in
  let headers =
    Http.Header.of_list
      (("accept", "text/event-stream")
      :: (match t.token with Some tok -> [ ("authorization", "Bearer " ^ tok) ] | None -> []))
  in
  match
    Coalesce_request.Guard.run @@ fun () ->
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.call t.http ~sw ~headers `GET uri in
    let status = Http.Status.to_int (Http.Response.status resp) in
    if status <> 200 then
      Error (api_error status (Eio.Buf_read.(parse_exn take_all) body ~max_size:(1024 * 1024)))
    else
      match
        read_events body (fun e ->
            match Live.of_sse e with
            | Error m -> Error (Decode m)
            | Ok ev -> Ok (f ev))
      with
      | Ok () -> Ok ()
      | Error (`Stream why) -> Error (Decode ("the live stream: " ^ why))
      | Error (`Event e) -> Error e
  with
  | Ok r -> r
  | Error (Peer m) -> Error (Transport m)
  | Error (Unexpected m) -> Error (Transport ("unexpected: " ^ m))

(* ---------- Principals and tokens ---------- *)

let principals t = call t `GET [ "principals" ] (J.get_list Principal.of_json)

(** Take or renew [h]'s lease as [holder] (an agent host, §9.2) for [ttl]
    seconds; a conflict when another host holds it, unless [force]. *)
let lease ?(force = false) ?offers t h ~holder ~host ~ttl =
  let body =
    J.obj
      J.[ "holder" @: string holder; "host" @: string host; "ttl" @: int ttl; "force" @: bool force; opt "offers" Offers.to_json offers;
          "marks" @: int Coalesce_core.Hosted.marks_version ]
  in
  call t `POST [ "principals"; Handle.to_string h; "lease" ] ~body:(J.to_string body) ignore_body

let release_lease ?deadline t h ~holder =
  call t `DELETE [ "principals"; Handle.to_string h; "lease" ] ?deadline ~body:(J.to_string (J.obj J.[ "holder" @: string holder ])) ignore_body

(** Who is online: the principals whose agent host holds their lease. *)
let presence t = call t `GET [ "presence" ] (J.get_list Presence.of_json)

let add_principal t ~handle:who ~kind ?display_name ?sponsor ?profile () =
  call t `POST [ "principals" ]
    ~body:
      (J.to_string
         (J.obj
            J.
              [
                "handle" @: handle who;
                "kind" @: string (Principal.kind_to_string kind);
                opt "display_name" string display_name;
                opt "sponsor" J.handle sponsor;
                opt "profile" string profile;
              ]))
    Principal.of_json

(** Set ([Some]) or remove ([None]) an agent's profile (server admins, or
    its sponsor). *)
let set_profile t h profile =
  call t `PATCH [ "principals"; h_s h ]
    ~body:(J.to_string (`Assoc [ ("profile", match profile with Some p -> `String p | None -> `Null) ]))
    Principal.of_json

(** Disable (revoked at once, then leaving every project: its open tasks to
    [reassign_to]) or enable a principal (server admins, SPEC §1.3); with
    what disabling left, per project. *)
let set_disabled ?reassign_to t h disabled =
  call t `PATCH [ "principals"; h_s h ]
    ~body:(J.to_string (J.obj J.[ "disabled" @: bool disabled; opt "reassign_to" handle reassign_to ]))
    Principal.disabled_of_json

(** An agent's sponsor (server admins): an existing, enabled human. *)
let set_sponsor t h sponsor =
  call t `PATCH [ "principals"; h_s h ]
    ~body:(J.to_string (`Assoc [ ("sponsor", match sponsor with Some s -> `String (h_s s) | None -> `Null) ]))
    Principal.of_json

(** Set ([Some]) or remove ([None]) a principal's GitHub login (server
    admins, its sponsor, or the principal itself). *)
let set_github t h login =
  call t `PATCH [ "principals"; h_s h ]
    ~body:(J.to_string (`Assoc [ ("github", match login with Some l -> `String l | None -> `Null) ]))
    Principal.of_json

(** Agent profiles (§9.2). *)
let profiles t = call t `GET [ "profiles" ] (J.get_list Profile.entry_of_json)

let profile t name = call t `GET [ "profiles"; name ] Profile.of_json

(** Create or replace a profile (server admins). *)
let put_profile t (p : Profile.t) = call t `PUT [ "profiles"; p.name ] ~body:(J.to_string (Profile.to_json p)) Profile.of_json

let delete_profile t name = call t `DELETE [ "profiles"; name ] ignore_body

let tokens t h = call t `GET [ "principals"; h_s h; "tokens" ] (J.get_list Token_info.of_json)

let create_token t h ?name ?expires_at ?projects ?role_cap () =
  call t `POST [ "principals"; h_s h; "tokens" ]
    ~body:
      (J.to_string
         (J.obj
            J.
              [
                opt "name" string name;
                opt "expires_at" timestamp expires_at;
                opt "projects" (list string) projects;
                opt "role_cap" Role.to_json role_cap;
              ]))
    (fun j -> (J.req "id" J.get_string j, J.req "token" J.get_string j))

let revoke_token t h tid = call t `DELETE [ "principals"; h_s h; "tokens"; tid ] ignore_body

(** Set [h]'s password (SPEC §1.2): one's own, or anyone's as a server
    admin. [current] is only required from a web session. *)
let set_password t h ?current password =
  call t `PUT [ "principals"; h_s h; "password" ]
    ~body:(J.to_string (J.obj J.[ "password" @: string password; opt "current_password" string current ]))
    ignore_body
