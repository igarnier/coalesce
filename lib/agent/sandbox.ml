(* Sandboxes for the agent host (SPEC §10.4, "Sandboxes"): a client of a
   sandbox control plane's API v1 (abscind's), and a level-triggered
   reconciler that keeps one sandbox per workstream of the principal (an
   assigned task and the part of its subtree that stays the principal's)
   that should have one. The agent host runs it and attaches to the
   sandboxes (host.ml); `coalesce agent sandboxes` runs it alone.

   The board gives the desired state of each workstream's sandbox
   ([workstreams], [desired_ws]), the
   control plane the actual one ([list]); [plan] compares them, purely, and
   [pass] carries the plan out. A pass runs at startup, on every revision of
   the project and every [interval] seconds, so a missed event delays
   convergence but never loses it. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

(* ---------- Records ---------- *)

(** What went wrong for a sandbox (abscind's [problems]): [key] is its
    kind and subject, stable while it lasts; [message] is for a person.
    [kind] is an open set: "egress-refused", "egress-refused-more",
    "proxy-down", "model-credential-rejected", "model-quota", … *)
type problem = { pkey : string; pkind : string; message : string }

(** A sandbox as the control plane reports it. [state] is an open set:
    "creating", "running", "paused", "exited", "deleting", … *)
type record = {
  id : string;
  key : string option;
  state : string;
  detail : string;
  exit_status : int option;
  egress : string;  (** "open" or "allowlist" *)
  labels : (string * string) list;
  problems : problem list;
  suspended : string option;
      (** "stop" or "pause": set aside on purpose (abscind's suspend), not
          crashed; [None] otherwise *)
}

let record_of_json (j : Yojson.Safe.t) =
  let open Yojson.Safe.Util in
  try
    Ok
      {
        id = j |> member "id" |> to_string;
        key = j |> member "key" |> to_string_option;
        state = j |> member "state" |> to_string;
        detail = (match j |> member "detail" with `String s -> s | _ -> "");
        exit_status = j |> member "exitStatus" |> to_int_option;
        egress = (match j |> member "egress" with `String s -> s | _ -> "open");
        labels =
          (match j |> member "labels" with
          | `Assoc l -> List.filter_map (function k, `String v -> Some (k, v) | _ -> None) l
          | _ -> []);
        suspended = (match j |> member "suspended" with `String s -> Some s | _ -> None);
        problems =
          (match j |> member "problems" with
          | `List l ->
              List.filter_map
                (fun p ->
                  match (member "key" p, member "kind" p, member "message" p) with
                  | `String k, `String kind, m ->
                      Some { pkey = k; pkind = kind; message = (match m with `String s -> s | _ -> "") }
                  | _ -> None)
                l
          | _ -> []);
      }
  with Type_error (m, _) -> Error ("invalid sandbox record: " ^ m)

let label_server = "coalesce.server"
let label_project = "coalesce.project"
let label_task = "coalesce.task"
let label_principal = "coalesce.principal"

(** The task a record is the sandbox of, from its label. *)
let task_of (r : record) =
  Option.bind (List.assoc_opt label_task r.labels) (fun s -> Result.to_option (Id.of_string s))

(** The control plane's key for [task]'s sandbox. *)
let key ~project task = project ^ "/" ^ Id.to_string task

(** A review sandbox's (SPEC §10.4, Reviews): one per task and reviewer. *)
let review_key ~project ~me task = key ~project task ^ "/review/" ^ Handle.to_string me

let label_review = "coalesce.review"

(** An answer's sandbox (SPEC §10.4, Questions on others' tasks): its key
    and label, beside a review's. *)
let answer_key ~project ~me task = key ~project task ^ "/answer/" ^ Handle.to_string me

let label_answer = "coalesce.answer"

(** A sandbox where its principal reviews someone's task. *)
let is_review (r : record) = List.mem_assoc label_review r.labels

(** A sandbox where its principal answers a question on someone's task. *)
let is_answer (r : record) = List.mem_assoc label_answer r.labels

(** A visit's sandbox (a review's or an answer's): someone else's task,
    removed with its volumes once done, never a workstream's. *)
let is_visit r = is_review r || is_answer r

(* ---------- Whose sandboxes (bcne8w4x) ---------- *)

(* A sandbox (or its volumes) is this server's when it carries its id
   (label coalesce.server); unlabelled under the key of one of our own
   tasks, adoptable (made before the label: used, seeded, attached to,
   never destroyed); otherwise not ours, and left alone. Only [classify]
   makes an [Owned.t]: what destroys or stops a sandbox takes one. A host
   whose server has no id (an older one) owns nothing. *)
module Owned : sig
  type t

  val record : t -> record
  val classify : server:string option -> own_key:(string -> bool) -> record -> [ `Ours of t | `Adoptable of record | `Not_ours of record ]
end = struct
  type t = record

  let record r = r

  let classify ~server ~own_key (r : record) =
    match (List.assoc_opt label_server r.labels, server) with
    | Some s, Some me when String.equal s me -> `Ours r
    | Some _, _ -> `Not_ours r
    | None, _ when Option.fold ~none:false ~some:own_key r.key -> `Adoptable r
    | None, _ -> `Not_ours r
end

(** The reviews [me] does now ({!Owed.reviews}): a verdict owed this round
    on a leaf whose round's work is pushed. *)
let reviewing ~me (views : Task_view.t Id.Map.t) =
  Id.Map.fold (fun id v acc -> if Owed.reviews ~me v then id :: acc else acc) views []

(* ---------- Control plane client ---------- *)

type control = { http : Cohttp_eio.Client.t; sw : Eio.Switch.t; base : string; token : string }

let control ~sw ~net ~base ~token =
  let base = if String.ends_with ~suffix:"/" base then String.sub base 0 (String.length base - 1) else base in
  (* https as the forge does it (the system's CA certificates, read at the
     first https connection only). *)
  { http = Cohttp_eio.Client.make ~https:(Some Coalesce_forge.Https.connect) net; sw; base; token }

(* [path] is already encoded. *)
let request c meth ?body path =
  let uri = Uri.of_string (c.base ^ path) in
  let headers =
    Http.Header.of_list
      (("authorization", "Bearer " ^ c.token)
      :: (match body with Some _ -> [ ("content-type", "application/json") ] | None -> []))
  in
  match
    (* A switch per request, which closes its connection (one on [c.sw]
       would stay open as long as the host: see Client.raw). *)
    Eio.Switch.run @@ fun sw ->
    let body = Option.map (fun b -> Cohttp_eio.Body.of_string (Yojson.Safe.to_string b)) body in
    let resp, rbody = Cohttp_eio.Client.call c.http ~sw ~headers ?body meth uri in
    let text = Eio.Buf_read.(parse_exn take_all) rbody ~max_size:(16 * 1024 * 1024) in
    (Http.Status.to_int (Http.Response.status resp), text)
  with
  | r -> Ok r
  | exception (Eio.Io _ as e) -> Error ("control plane unreachable: " ^ Printexc.to_string e)
  | exception (Unix.Unix_error _ as e) -> Error ("control plane unreachable: " ^ Printexc.to_string e)
  | exception Failure m -> Error ("control plane: " ^ m)

(* A request whose body is the file [upload] (a git bundle), or whose
   successful answer goes to the file [download]: bundles can be large. *)
let request_file c meth ?upload ?download path =
  let uri = Uri.of_string (c.base ^ path) in
  match
    Eio.Switch.run @@ fun sw ->
    let headers, body =
      match upload with
      | None -> ([], None)
      | Some (fs, file) ->
          let size = (Unix.stat file).Unix.st_size in
          let src = Eio.Path.open_in ~sw Eio.Path.(fs / file) in
          ( [ ("content-type", "application/x-git-bundle"); ("content-length", string_of_int size) ],
            Some (src :> Eio.Flow.source_ty Eio.Resource.t) )
    in
    let headers = Http.Header.of_list (("authorization", "Bearer " ^ c.token) :: headers) in
    let resp, rbody = Cohttp_eio.Client.call c.http ~sw ~headers ?body meth uri in
    let status = Http.Status.to_int (Http.Response.status resp) in
    match download with
    | Some (fs, file) when status = 200 ->
        Eio.Path.with_open_out ~create:(`Or_truncate 0o600) Eio.Path.(fs / file) (fun out -> Eio.Flow.copy rbody out);
        (status, "")
    | _ -> (status, Eio.Buf_read.(parse_exn take_all) rbody ~max_size:(16 * 1024 * 1024))
  with
  | r -> Ok r
  | exception (Eio.Io _ as e) -> Error ("control plane unreachable: " ^ Printexc.to_string e)
  | exception (Unix.Unix_error _ as e) -> Error ("control plane: " ^ Printexc.to_string e)
  | exception Failure m -> Error ("control plane: " ^ m)

let json text = try Ok (Yojson.Safe.from_string text) with Yojson.Json_error m -> Error ("invalid JSON: " ^ m)
let ( let* ) = Result.bind

let error_of status text =
  let m =
    match json text with
    | Ok (`Assoc l) -> ( match List.assoc_opt "error" l with Some (`String s) -> s | _ -> text)
    | _ -> text
  in
  Printf.sprintf "control plane: %d %s" status m

let enc = Uri.pct_encode ~component:`Authority

(** A sandbox's volumes as the control plane keeps them (GET /v1/volumes):
    kept by a deletion with keepVolume, or in use by its sandbox. *)
type volume = { vid : string; vkey : string; vlabels : (string * string) list; in_use : bool }

(** The volumes carrying all of [labels] (abscind's GET /v1/volumes, for
    garbage collection). Read only. *)
let volumes c ~labels =
  let query = String.concat "&" (List.map (fun (k, v) -> "label=" ^ enc (k ^ "=" ^ v)) labels) in
  let* status, text = request c `GET ("/v1/volumes?" ^ query) in
  if status <> 200 then Error (error_of status text)
  else
    let* j = json text in
    let member k = function `Assoc l -> List.assoc_opt k l | _ -> None in
    let str k j = match member k j with Some (`String s) -> Some s | _ -> None in
    match member "volumes" j with
    | Some (`List vs) ->
        List.fold_right
          (fun v acc ->
            let* acc = acc in
            match (str "id" v, str "key" v) with
            | Some vid, Some vkey ->
                let vlabels =
                  match member "labels" v with
                  | Some (`Assoc l) -> List.filter_map (function k, `String s -> Some (k, s) | _ -> None) l
                  | _ -> []
                in
                let in_use = match member "inUse" v with Some (`Bool b) -> b | _ -> true in
                Ok ({ vid; vkey; vlabels; in_use } :: acc)
            | _ -> Error "control plane: a volume without id or key")
          vs (Ok [])
    | _ -> Error "control plane: no volumes in the answer"

(** The sandboxes carrying all of [labels]. *)
let list c ~labels =
  let query = String.concat "&" (List.map (fun (k, v) -> "label=" ^ enc (k ^ "=" ^ v)) labels) in
  let* status, text = request c `GET ("/v1/sandboxes?" ^ query) in
  if status <> 200 then Error (error_of status text)
  else
    let* j = json text in
    match j with
    | `Assoc l -> (
        match List.assoc_opt "sandboxes" l with
        | Some (`List rs) ->
            List.fold_right
              (fun r acc ->
                let* acc = acc in
                let* r = record_of_json r in
                Ok (r :: acc))
              rs (Ok [])
        | _ -> Error "control plane: no sandboxes in the answer")
    | _ -> Error "control plane: unexpected answer"

(** The labels of a sandbox of this principal's in the project (and for
    [task]): what it is created with ([server], this server's id, when
    known) and listed by. Listed without the server's label, so that one
    made before it is found and classified ({!Owned}). *)
let labels ?server ~project ~me ?task () =
  [ (label_project, project); (label_principal, Handle.to_string me) ]
  @ (match task with Some t -> [ (label_task, Id.to_string t) ] | None -> [])
  @ match server with Some id -> [ (label_server, id) ] | None -> []

(** A task's own keys: its workstream's, and this principal's visits'. *)
let task_keys ~project ~me task = [ key ~project task; review_key ~project ~me task; answer_key ~project ~me task ]

(** Of [records], those this server may use: its own, and those made
    before the label under one of its tasks' keys ([own_key]). *)
let usable ~server ~own_key records =
  List.filter_map
    (fun r -> match Owned.classify ~server ~own_key r with `Ours o -> Some (Owned.record o) | `Adoptable r -> Some r | `Not_ours _ -> None)
    records

(** A task's sandboxes that this server may use (attach, seed, export). *)
let of_task c ~server ~project ~me task =
  Result.map (usable ~server ~own_key:(fun k -> List.mem k (task_keys ~project ~me task))) (list c ~labels:(labels ~project ~me ~task ()))

(** The control plane's egress policy (GET /v1/info): an open set, where
    only "allowlist" limits egress. [None] if the control plane does not
    say (older versions): then it is learnt from the first record. *)
let egress c =
  let* status, text = request c `GET "/v1/info" in
  if status <> 200 then Error (error_of status text)
  else
    let* j = json text in
    match j with
    | `Assoc l -> Ok (match List.assoc_opt "egress" l with Some (`String e) -> Some e | _ -> None)
    | _ -> Error "control plane: unexpected answer"

(** What the control plane offers (GET /v1/info's [image] and [agents],
    GET /v1/images), for the host to report with its lease (§9.2). Missing
    parts are empty: an older control plane lists no agents. *)
let offers c : (Coalesce_api.V1.Offers.t, string) result =
  let open Coalesce_api.V1.Offers in
  let* status, text = request c `GET "/v1/info" in
  if status <> 200 then Error (error_of status text)
  else
    let* info = json text in
    let member k = function `Assoc l -> List.assoc_opt k l | _ -> None in
    let str k j = match member k j with Some (`String s) -> Some s | _ -> None in
    let strings k j = match member k j with Some (`List l) -> List.filter_map (function `String s -> Some s | _ -> None) l | _ -> [] in
    let agents =
      match member "agents" info with
      | Some (`List l) ->
          List.filter_map
            (fun a ->
              match str "name" a with
              | None -> None
              | Some name ->
                  let models =
                    match member "models" a with
                    | Some (`List ms) ->
                        Some
                          (List.filter_map
                             (fun m -> match str "id" m with Some id -> Some { id; name = Option.value (str "name" m) ~default:id } | None -> None)
                             ms)
                    | _ -> None
                  in
                  Some
                    { name; models; default_model = str "defaultModel" a; models_source = str "modelsSource" a; injectable = strings "injectable" a })
            l
      | _ -> []
    in
    let images =
      match request c `GET "/v1/images" with
      | Ok (200, text) -> (
          match json text with
          | Ok j -> (
              match member "images" j with
              | Some (`List l) -> List.sort_uniq compare (List.concat_map (strings "names") l)
              | _ -> [])
          | Error _ -> [])
      | _ -> []
    in
    Ok { image = str "image" info; images; agents }

type put_result =
  | Created of record
  | Existing of record
  | Conflict of string
  | Egress_refused of string
      (** the spec required "allowlist" egress, which this sandbox would not
          get: why, for a person (what to change) *)

(** Create the sandbox of [key] unless it exists (idempotent). *)
let put c ~key spec =
  let* status, text = request c `PUT ("/v1/sandboxes/" ^ enc key) ~body:spec in
  match status with
  | 200 | 201 ->
      let* j = json text in
      let* r = record_of_json j in
      Ok (if status = 201 then Created r else Existing r)
  | 409 -> Ok (Conflict (error_of status text))
  | 400 -> (
      match json text with
      | Ok (`Assoc l) when List.assoc_opt "reason" l = Some (`String "egress_not_allowlist") ->
          Ok (Egress_refused (match List.assoc_opt "why" l with Some (`String w) -> w | _ -> error_of status text))
      | _ -> Error (error_of status text))
  | _ -> Error (error_of status text)

(** Delete a sandbox (idempotent), keeping its volumes if [keep_volume]: a
    sandbox recreated for the same key reuses them. *)
(** Set a sandbox aside (abscind's suspend, mode stop: its container
    stopped, volumes kept, surviving restarts), or bring it back.
    [Error `Unsupported] from a control plane without these endpoints. *)
let suspend c id =
  match request c `POST ("/v1/sandboxes/" ^ enc id ^ "/suspend?mode=stop") ~body:(`Assoc []) with
  | Error e -> Error (`Failed e)
  | Ok ((200 | 204), _) -> Ok ()
  | Ok ((404 | 405), text)
    when let sub = "no sandbox" in
         let n = String.length sub in
         not (let rec at i = i + n <= String.length text && (String.sub text i n = sub || at (i + 1)) in at 0) ->
      (* Not "no such sandbox": no such endpoint. *)
      Error `Unsupported
  | Ok (status, text) -> Error (`Failed (error_of status text))

let resume c id =
  match request c `POST ("/v1/sandboxes/" ^ enc id ^ "/resume") ~body:(`Assoc []) with
  | Error e -> Error e
  | Ok ((200 | 204), _) -> Ok ()
  | Ok (status, text) -> Error (error_of status text)

let delete c ~keep_volume id =
  let* status, text = request c `DELETE ("/v1/sandboxes/" ^ enc id ^ if keep_volume then "?keepVolume=1" else "") in
  if status = 204 || status = 200 || status = 404 then Ok () else Error (error_of status text)

(** Follow the control plane's event stream (GET /v1/events) for the
    sandboxes carrying [labels], calling [f] with each event's kind
    ("snapshot", "synced", "start", "died", "remove", "update", …) until the
    stream ends. Events carry the current record, but the reconciler only
    uses them as wake-ups: it lists again. *)
let events c ~labels f =
  let query = String.concat "&" (List.map (fun (k, v) -> "label=" ^ enc (k ^ "=" ^ v)) labels) in
  let uri = Uri.of_string (c.base ^ "/v1/events?" ^ query) in
  let headers = Http.Header.of_list [ ("authorization", "Bearer " ^ c.token); ("accept", "text/event-stream") ] in
  match
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.call c.http ~sw ~headers `GET uri in
    let status = Http.Status.to_int (Http.Response.status resp) in
    if status <> 200 then Error (error_of status (Eio.Buf_read.(parse_exn take_all) body ~max_size:(1024 * 1024)))
    else
      let decoder = Sse.decoder () and buf = Cstruct.create 4096 in
      let rec loop () =
        match Eio.Flow.single_read body buf with
        | n ->
            List.iter
              (fun (e : Sse.event) ->
                let kind =
                  match json e.data with
                  | Ok (`Assoc l) -> ( match List.assoc_opt "event" l with Some (`String k) -> k | _ -> "update")
                  | _ -> "update"
                in
                f kind)
              (Sse.feed decoder (Cstruct.to_string ~len:n buf));
            loop ()
        | exception End_of_file -> Ok ()
      in
      loop ()
  with
  | r -> r
  | exception (Eio.Io _ as e) -> Error ("control plane events: " ^ Printexc.to_string e)
  | exception (Unix.Unix_error _ as e) -> Error ("control plane events: " ^ Printexc.to_string e)

(* ---------- Desired state ---------- *)

type desired = Running | Suspended | Absent

(* ---------- Code (abscind A3) ---------- *)

(* An error's machine-readable reason, if any. *)
let reason_of text =
  match json text with
  | Ok (`Assoc l) -> ( match List.assoc_opt "reason" l with Some (`String r) -> Some r | _ -> None)
  | _ -> None

type git_state = {
  upstream : (string * string) list;  (** the upstream refs: (branch, sha) *)
  untracked : string list;
      (** files neither tracked nor ignored, which an export with
          [`Tracked] leaves out (at most abscind's cap) *)
  untracked_truncated : bool;  (** more than [untracked] lists *)
}

(** The sandbox's repository: [None] before any import. *)
let git_status c id =
  let* status, text = request c `GET ("/v1/sandboxes/" ^ enc id ^ "/git") in
  if status <> 200 then Error (error_of status text)
  else
    let* j = json text in
    let member k = Yojson.Safe.Util.member k j in
    match member "repository" with
    | `Bool false -> Ok None
    | _ ->
        let pairs = function `Assoc l -> List.filter_map (fun (k, v) -> match v with `String s -> Some (k, s) | _ -> None) l | _ -> [] in
        let untracked = match member "untracked" with `List l -> List.filter_map (function `String s -> Some s | _ -> None) l | _ -> [] in
        Ok
          (Some
             {
               upstream = pairs (member "upstream");
               untracked;
               untracked_truncated = member "untrackedTruncated" = `Bool true;
             })

(** Load a git bundle into the sandbox: only its upstream refs change; the
    first import creates the repository, on branch [start]. *)
let import c ~fs id ~branch ?start bundle =
  let query =
    "branch=" ^ Uri.pct_encode ~component:`Query_value branch
    ^ match start with Some s -> "&start=" ^ Uri.pct_encode ~component:`Query_value s | None -> ""
  in
  let* status, text = request_file c `PUT ~upload:(fs, bundle) ("/v1/sandboxes/" ^ enc id ^ "/import?" ^ query) in
  if status = 200 then Ok () else Error (error_of status text)

(** The work on [ref_] since [base], as a bundle written to [file];
    [commit_dirty] commits what is not yet (with [message]) when HEAD is on
    [ref_]: [`Tracked] the tracked files' changes only, [`All] untracked
    files too. [Error (reason, message)]: reason "turn_in_progress",
    "not_on_ref", "nothing_to_export", "not_running", … *)
let export c ~fs id ~ref_ ?base ?(commit_dirty = `No) ?(message = "") file =
  let q k v = k ^ "=" ^ Uri.pct_encode ~component:`Query_value v in
  let query =
    String.concat "&"
      ([ q "ref" ref_ ]
      @ (match base with Some b -> [ q "base" b ] | None -> [])
      @
      match commit_dirty with
      | `No -> []
      | `Tracked -> [ "commitDirty=tracked"; q "message" message ]
      | `All -> [ "commitDirty=all"; q "message" message ])
  in
  match request_file c `GET ~download:(fs, file) ("/v1/sandboxes/" ^ enc id ^ "/export?" ^ query) with
  | Error e -> Error ("unreachable", e)
  | Ok (200, _) -> Ok ()
  | Ok (status, text) -> Error (Option.value (reason_of text) ~default:(string_of_int status), error_of status text)

(* ---------- Workstreams ---------- *)

(** A workstream (SPEC §10.4): a task assigned to the principal and the
    part of its subtree that stays the principal's. One sandbox serves it,
    and one agent session works in it. Its root: the topmost task, among a
    task and its ancestors, owned by [me] and open, reached through tasks
    owned by [me] and open. *)
let open_ (v : Task_view.t) = not (Eff.is_terminal v.effective_status)

let root_of ~me (views : Task_view.t Id.Map.t) id =
  let mine (v : Task_view.t) = Handle.equal v.task.owner me && open_ v in
  let rec up id =
    match Id.Map.find_opt id views with
    | Some ({ task = { parent = Some p; _ }; _ } : Task_view.t) -> (
        match Id.Map.find_opt p views with Some pv when mine pv -> up p | _ -> id)
    | _ -> id
  in
  (* Which sandbox a task's sessions are in: one of its own climbs to its
     workstream's root (the topmost open task of its own above it); another's
     (a visit: a review, an answer) is its own sandbox's, wherever it sits,
     under a task of its own too. *)
  match Id.Map.find_opt id views with Some v when not (Handle.equal v.task.owner me) -> id | _ -> up id

(** Whether some done task of [me]'s at or below [root] (by the parent
    chain) has no [export]: work to export from [root]'s sandbox, kept for
    it (0s9a39pm). One predicate for the reconciler, which keeps the
    sandbox, and the host, which exports from it. *)
let unexported_under ~me (views : Task_view.t Id.Map.t) root =
  let rec under id =
    Id.equal root id
    || match Option.bind (Id.Map.find_opt id views) (fun (v : Task_view.t) -> v.task.parent) with Some p -> under p | None -> false
  in
  Id.Map.exists
    (fun id (v : Task_view.t) ->
      Handle.equal v.task.owner me
      && v.effective_status = Eff.Done
      && (not (Task.String_map.mem Task.Host.export v.task.fields))
      && under id)
    views

(* The questions it owes on others' tasks (Owed.owes_answer). *)
let answering ~review_runs ~me (views : Task_view.t Id.Map.t) =
  Id.Map.fold
    (fun id v acc -> if Owed.owes_answer ~review_runs ~me (fun i -> Id.Map.find_opt i views) v then id :: acc else acc)
    views []

(** The open workstreams: each root with its members (the root first). *)
let workstreams ~me (views : Task_view.t Id.Map.t) =
  let tbl = Hashtbl.create 8 in
  Id.Map.iter
    (fun id (v : Task_view.t) ->
      if Handle.equal v.task.owner me && open_ v then begin
        let r = root_of ~me views id in
        let l = Option.value (Hashtbl.find_opt tbl r) ~default:[] in
        Hashtbl.replace tbl r (if Id.equal r id then l @ [ v ] else v :: l)
      end)
    views;
  Hashtbl.fold
    (fun r members acc ->
      (* The root first. *)
      let root, rest = List.partition (fun (v : Task_view.t) -> Id.equal v.task.id r) members in
      (r, root @ rest) :: acc)
    tbl []

(** The desired state of a workstream's sandbox:
    - running while some member is workable (a ready leaf, in progress
      included);
    - suspended while some member's question waits on someone other than
      [me], unless a turn runs ([busy]: the agent may wait for a permission);
    - absent when nothing in it is workable, unless a session is still open
      on it ([attached]: its last turn, e.g. a handoff); but while some
      member is in review (field [review] = [open]: its pull request waits
      on its reviewers) and no turn runs, suspended, kept for the agent to
      come back to with the reviewers' feedback. *)
let desired_ws ?(busy = false) ?(attached = false) ~me (members : Task_view.t list) =
  let waiting_on_others (v : Task_view.t) =
    match v.task.waiting with Some w -> not (Handle.Set.mem me (Task.waiting_for w)) | None -> false
  in
  (* In review, and its round's work pushed: nothing to do but wait. *)
  let in_review (v : Task_view.t) =
    v.task.status = Task.In_review
    && Task.String_map.find_opt Task.Host.export_round v.task.fields = Some (string_of_int v.task.round)
  in
  let workable (v : Task_view.t) = v.leaf && v.readiness = Some "ready" && not (in_review v) in
  if not (List.exists workable members) then
    (* In review: set aside even with its session open (the agent comes
       back to it with the reviewers' feedback), but not mid-turn. *)
    if (not busy) && List.exists in_review members then Suspended else if attached then Running else Absent
  else if (not busy) && List.exists waiting_on_others members then Suspended
  else Running

(* ---------- Plan ---------- *)

(* What stops or destroys a sandbox takes it as this server's (Owned):
   another server's, or one made before the label, is never touched. *)
type action =
  | Create of Id.t
  | Recreate of Id.t * Owned.t  (** it stopped while it should run *)
  | Suspend of Id.t * Owned.t
  | Resume of Id.t * record  (** suspended on purpose, wanted again (ours or adoptable) *)
  | Remove of Owned.t  (** not wanted, or of no task we know *)

let pp_action ppf = function
  | Create t -> Format.fprintf ppf "create %a" Id.pp t
  | Recreate (t, o) -> let r = Owned.record o in Format.fprintf ppf "recreate %a (%s: %s)" Id.pp t r.state r.detail
  | Suspend (t, o) -> Format.fprintf ppf "suspend %a (%s)" Id.pp t (Owned.record o).id
  | Resume (t, r) -> Format.fprintf ppf "resume %a (%s)" Id.pp t r.id
  | Remove o ->
      let r = Owned.record o in
      Format.fprintf ppf "remove %s%s" r.id
        (match task_of r with Some t -> " (" ^ Id.to_string t ^ ")" | None -> "")

let live r = r.state = "running" || r.state = "creating"

(** The actions that make [records] (the actual sandboxes) match [tasks]
    (the desired state by task; missing tasks are [Absent]). Nothing is
    created unless [can_create]. A sandbox being deleted is left alone. *)
let plan ~can_create ~(tasks : (Id.t * desired) list) records =
  let want t = Option.value (List.assoc_opt t tasks) ~default:Absent in
  let for_records =
    List.filter_map
      (function
        | `Not_ours _ -> None
        | `Adoptable r -> (
            (* Ours by its key, made before the label: brought back when
               wanted, never stopped or removed. *)
            match (task_of r, r.suspended) with
            | Some t, Some _ when want t = Running && r.state <> "deleting" -> Some (Resume (t, r))
            | _ -> None)
        | `Ours o -> (
            let r = Owned.record o in
            if r.state = "deleting" then None
            else
              match task_of r with
              | None -> Some (Remove o)
              | Some t -> (
                  match (want t, r.suspended) with
                  (* Set aside on purpose: brought back when wanted again. *)
                  | Running, Some _ -> Some (Resume (t, r))
                  | Suspended, Some _ -> None
                  | Running, None when live r -> None
                  (* Stopped by itself: a crash. *)
                  | Running, None -> if can_create then Some (Recreate (t, o)) else None
                  | Suspended, None -> Some (Suspend (t, o))
                  | Absent, _ -> Some (Remove o))))
      records
  in
  (* Ours and adoptable: there already (no second one created). *)
  let present = List.filter_map (function `Ours o -> Some (Owned.record o) | `Adoptable r -> Some r | `Not_ours _ -> None) records in
  let has t = List.exists (fun r -> task_of r = Some t) present in
  let creates =
    if not can_create then []
    else List.filter_map (fun (t, d) -> if d = Running && not (has t) then Some (Create t) else None) tasks
  in
  for_records @ creates

(* ---------- Carrying a plan out ---------- *)

type config = {
  project : string;
  agent : string;  (** the control plane's agent kind: "claude", "mock" *)
  image : string option;  (** the control plane's default if absent *)
  credentials : string list;  (** variables the control plane supplies as secrets *)
  allow_open_egress : bool;
  egress_allow : string list;  (** hosts the sandboxes may reach besides the model API (abscind's egress.allow) *)
  model : string option;  (** the model sessions start on (the spec's [model]); none or "default": the agent's own *)
      (** keep sandboxes whose egress is not limited to an allow-list *)
  interval : float;  (** seconds between passes without events *)
  relay : bool;  (** relay mode: the host attaches to the agent (SPEC §10.4) *)
}

(** The spec sent for [task]'s sandbox. It is the same on every pass (the
    control plane compares specs as sent). *)
let spec ?server config ~me task : Yojson.Safe.t =
  let s x = `String x and h = Handle.to_string me in
  `Assoc
    ([ ("agent", s config.agent) ]
    @ (if config.relay then [ ("mode", s "relay") ] else [])
    @ (match config.image with Some i -> [ ("image", s i) ] | None -> [])
    @ [
        ( "labels",
          `Assoc (List.map (fun (k, v) -> (k, s v)) (labels ?server ~project:config.project ~me ~task ())) );
        ( "env",
          `Assoc
            [
              ("GIT_AUTHOR_NAME", s h);
              ("GIT_AUTHOR_EMAIL", s (h ^ "@coalesce"));
              ("GIT_COMMITTER_NAME", s h);
              ("GIT_COMMITTER_EMAIL", s (h ^ "@coalesce"));
            ] );
        ("secrets", `Assoc (List.map (fun v -> (v, `Assoc [ ("from", s "control") ])) config.credentials));
      ]
    @ (match config.model with Some m when m <> "default" -> [ ("model", s m) ] | _ -> [])
    (* Unless open egress is accepted, the control plane must give this
       sandbox an allow-list (abscind's egress stage b: the model API only
       with control's credential), or refuse to create it. *)
    @
    let allow = if config.egress_allow = [] then [] else [ ("allow", `List (List.map s config.egress_allow)) ] in
    let require = if config.allow_open_egress then [] else [ ("require", s "allowlist") ] in
    if allow @ require = [] then [] else [ ("egress", `Assoc (allow @ require)) ])

type t = {
  mutable config : config;
  server : string option;
      (** the server's identity (GET /api), labelled on what this creates;
          [None] from an older server: then nothing is ours, and nothing is
          stopped or destroyed (bcne8w4x) *)
  client : C.t;
  poster : C.As_host.t option;
      (** its notes, marked as the host's (SPEC §5.1) when run by an agent
          principal (only an agent has a host) *)
  control : control;
  me : Handle.t;
  busy : Id.t -> bool;  (** a session in a turn: not suspended meanwhile *)
  attached : Id.t -> bool;  (** a session open on it: not removed meanwhile *)
  code : unit -> bool;
      (** the project has code the host pushes: a done task's sandbox stays
          until its work is exported *)
  mutable refused : string option;
      (** why nothing is created any more: a sandbox came with open egress,
          which the control plane had not announced *)
  mutable reviews : Id.Set.t;  (** the tasks it reviews now: their sandboxes are review ones *)
  mutable answers : Id.Set.t;  (** the tasks it answers on now: their sandboxes are answer ones *)
  ended : Task_view.t -> bool;
      (** a visit on that task given up by the host (Visits): no sandbox for
          it until something new is owed there. Asked only of tasks in
          [reviewing] or [answering]. *)
  log : string -> unit;
}

(** The task field showing the state of its sandbox. *)
let field = Task.Host.sandbox

let set_field t (v : Task_view.t) value =
  let current = Task.String_map.find_opt field v.task.fields in
  (* Only its own tasks: a task it reviews is someone else's. *)
  if current <> value && Handle.equal v.task.owner t.me then
    let patch =
      match value with
      | Some x -> { Op.empty_patch with set_fields = [ (field, x) ] }
      | None -> { Op.empty_patch with unset_fields = [ field ] }
    in
    match C.edit_task t.client t.config.project v.task.id patch with
    | Ok _ -> ()
    | Error e -> t.log (Format.asprintf "%a: setting %s: %a" Id.pp v.task.id field C.pp_error e)

let post_entry t target kind body =
  match t.poster with
  | Some h -> Result.map ignore (C.As_host.post h t.config.project target kind body)
  | None -> Result.map ignore (C.post t.client t.config.project target kind body)

let note t task body =
  match post_entry t (Entry.Task task) Entry.Note body with
  | Ok _ -> ()
  | Error e -> t.log (Format.asprintf "%a: note: %a" Id.pp task C.pp_error e)

let post t target kind body =
  match post_entry t target kind body with
  | Ok _ -> ()
  | Error e -> t.log (Format.asprintf "post: %a" C.pp_error e)

(* ---------- Problems (SPEC §10.4) ---------- *)

(** The task field listing the problems of its sandbox already reported
    (their keys, space-separated), so that each is said once, across
    restarts of the host. *)
let problems_field = Task.Host.sandbox_problems

(** The kinds that stop the agent's work: reported to the sponsor, and
    again when they clear, by a message on the project log (an agent's
    message there reaches its sponsor, §6.2; one on the task would pass
    the turn of an open question back to the sponsor, §5.1), with a note
    on the task. Others (a refused host, a kind not known yet) are only
    notes on the task. *)
let blocking = [ "proxy-down"; "model-credential-rejected"; "model-quota" ]

let kind_of_key k = match String.index_opt k ':' with Some i -> String.sub k 0 i | None -> k

(* What changed in [r]'s problems since they were last reported on [v]
   (its workstream's root): said on the task, the field updated. *)
let report_problems t (v : Task_view.t) (r : record) =
  let reported =
    match Task.String_map.find_opt problems_field v.task.fields with
    | Some s -> List.filter (( <> ) "") (String.split_on_char ' ' s)
    | None -> []
  in
  (* Those tracked: as many as their keys fit in a field's value (a task
     field holds at most 4 KiB, hyvyfy85), the blocking ones first. The
     keys can name hosts the agent tried: a flood of them is neither said
     nor recorded beyond that, so nothing is said twice. *)
  let tracked =
    let blocking_first = List.stable_sort (fun a b -> compare (not (List.mem a.pkind blocking)) (not (List.mem b.pkind blocking))) r.problems in
    let rec fit used = function
      | p :: rest when used + String.length p.pkey + 1 <= Sizes.max_field_value -> p :: fit (used + String.length p.pkey + 1) rest
      | _ -> []
    in
    let chosen = fit 0 blocking_first in
    (* In the control plane's order. *)
    List.filter (fun p -> List.memq p chosen) r.problems
  in
  if List.length tracked < List.length r.problems then
    t.log
      (Printf.sprintf "%s: %d sandbox problems not tracked (the field is full)" (Id.to_string v.task.id)
         (List.length r.problems - List.length tracked));
  let current = List.map (fun p -> p.pkey) tracked in
  let appeared = List.filter (fun p -> not (List.mem p.pkey reported)) tracked in
  let gone = List.filter (fun k -> not (List.mem k current)) reported in
  List.iter
    (fun p ->
      let message = if p.message = "" then p.pkey else p.message in
      if List.mem p.pkind blocking then begin
        post t (Entry.Task v.task.id) Entry.Note (Printf.sprintf "**Sandbox problem** (`%s`): %s" p.pkey message);
        post t Entry.Project Entry.Message
          (Printf.sprintf "**Sandbox problem** for %s (`%s`): %s" (Id.to_string v.task.id) p.pkey message)
      end
      else post t (Entry.Task v.task.id) Entry.Note (Printf.sprintf "**Sandbox:** %s (`%s`)" message p.pkey))
    appeared;
  List.iter
    (fun k ->
      if List.mem (kind_of_key k) blocking then begin
        post t (Entry.Task v.task.id) Entry.Note (Printf.sprintf "**Sandbox problem cleared** (`%s`)." k);
        post t Entry.Project Entry.Message (Printf.sprintf "**Sandbox problem cleared** for %s (`%s`)." (Id.to_string v.task.id) k)
      end)
    gone;
  if appeared <> [] || gone <> [] then
    let patch =
      if current = [] then { Op.empty_patch with unset_fields = [ problems_field ] }
      else { Op.empty_patch with set_fields = [ (problems_field, String.concat " " current) ] }
    in
    match C.edit_task t.client t.config.project v.task.id patch with
    | Ok _ -> ()
    | Error e -> t.log (Format.asprintf "%a: setting %s: %a" Id.pp v.task.id problems_field C.pp_error e)

let egress_ok t e = t.config.allow_open_egress || e = "allowlist"

let refusal e =
  Printf.sprintf
    "the control plane gives sandboxes egress %S, not an allow-list (run with --allow-open-egress to accept it)" e

(* A task that should have a sandbox but will not get one: said once. *)
let refuse t (v : Task_view.t) why =
  if Task.String_map.find_opt field v.task.fields <> Some "refused" then begin
    note t v.task.id ("**Sandbox refused:** " ^ why ^ ".");
    set_field t v (Some "refused")
  end

let create t (v : Task_view.t) =
  let visit =
    if Id.Set.mem v.task.id t.reviews then Some (review_key, label_review)
    else if Id.Set.mem v.task.id t.answers then Some (answer_key, label_answer)
    else None
  in
  let key =
    match visit with
    | Some (key_of, _) -> key_of ~project:t.config.project ~me:t.me v.task.id
    | None -> key ~project:t.config.project v.task.id
  in
  let spec =
    let s = spec ?server:t.server t.config ~me:t.me v.task.id in
    match (visit, s) with
    | Some (_, label), `Assoc l ->
        `Assoc
          (List.map
             (function
               | "labels", `Assoc ls -> ("labels", `Assoc (ls @ [ (label, `String (Id.to_string v.task.id)) ]))
               | kv -> kv)
             l)
    | _, s -> s
  in
  let note t task body = if Handle.equal v.task.owner t.me then note t task body else t.log (Id.to_string task ^ ": " ^ body) in
  match put t.control ~key spec with
  | Error e ->
      t.log (Format.asprintf "%a: %s" Id.pp v.task.id e);
      (* Said on the task, once (not at each retry): e.g. an agent kind or
         image the control plane does not know. *)
      if Task.String_map.find_opt field v.task.fields <> Some "failed" then
        note t v.task.id ("**Sandbox creation failed:** " ^ e ^ ". The host retries; check the agent's profile.");
      set_field t v (Some "failed")
  | Ok (Conflict e) ->
      (* A sandbox of this key with another spec: ours from an earlier
         configuration, or someone else's. Left to a person. *)
      t.log (Format.asprintf "%a: %s" Id.pp v.task.id e);
      set_field t v (Some "conflict")
  | Ok (Egress_refused why) ->
      t.log (Format.asprintf "%a: no allow-list for its sandbox: %s" Id.pp v.task.id why);
      refuse t v ("the control plane would not limit this sandbox's egress to an allow-list: " ^ why
        ^ " (or run the host with --allow-open-egress to accept it)")
  | Ok (Created r | Existing r) when not (egress_ok t r.egress) ->
      (* The control plane did not say beforehand (GET /v1/info). *)
      let why = refusal r.egress in
      ignore (delete t.control ~keep_volume:true r.id);
      t.refused <- Some why;
      t.log why;
      refuse t v why
  | Ok (Created r | Existing r) ->
      t.log (Format.asprintf "%a: sandbox %s %s" Id.pp v.task.id r.id r.state);
      set_field t v (Some "running")

let remove t ?(why = "removed") (o : Owned.t) =
  let r = Owned.record o in
  (* A review's volumes are of no use once its verdict is given. *)
  match delete t.control ~keep_volume:(not (is_visit r)) r.id with
  | Ok () -> t.log (Printf.sprintf "%s: %s" r.id why)
  | Error e -> t.log (Printf.sprintf "%s: %s" r.id e)

let execute t views = function
  | Create task -> Option.iter (create t) (Id.Map.find_opt task views)
  | Recreate (task, o) ->
      let r = Owned.record o in
      let status = match r.exit_status with Some c -> Printf.sprintf ", exit status %d" c | None -> "" in
      note t task (Printf.sprintf "**Sandbox stopped** (%s%s: %s); recreating it on its volumes." r.state status r.detail);
      remove t ~why:"stopped, recreating" o;
      Option.iter (create t) (Id.Map.find_opt task views)
  | Suspend (task, o) ->
      let r = Owned.record o in
      (* Stopped, volumes kept (abscind's suspend); deleted with its
         volumes kept by a control plane without it. *)
      (match suspend t.control r.id with
      | Ok () -> t.log (Printf.sprintf "%s: suspended (stopped, volumes kept)" r.id)
      | Error `Unsupported -> remove t ~why:"suspended (volumes kept)" o
      | Error (`Failed e) -> t.log (Printf.sprintf "%s: suspend: %s" r.id e));
      Option.iter (fun v -> set_field t v (Some "suspended")) (Id.Map.find_opt task views)
  | Resume (task, r) -> (
      match resume t.control r.id with
      | Ok () ->
          t.log (Printf.sprintf "%s: resumed" r.id);
          Option.iter (fun v -> set_field t v (Some "running")) (Id.Map.find_opt task views)
      | Error e -> t.log (Printf.sprintf "%s: resume: %s" r.id e))
  | Remove o ->
      remove t o;
      Option.iter (fun task -> Option.iter (fun v -> set_field t v None) (Id.Map.find_opt task views)) (task_of (Owned.record o))

(** One pass: read both states, compare, act. With [dry_run], only says
    what it would do. *)
let pass ?(dry_run = false) t =
  match
    ( C.tasks t.client t.config.project C.no_filter,
      list t.control ~labels:(labels ~project:t.config.project ~me:t.me ()) )
  with
  (* Cut off from the project (SPEC §1.3: removed, made a viewer, disabled,
     its token revoked): nothing it runs there may go on, a turn in
     progress included. Its sandboxes are suspended (kept: someone else
     may take the work over). *)
  | Error (C.Api { status = 401 | 403 | 404; _ } as e), Ok records ->
      let running = List.filter (fun r -> r.suspended = None && r.state <> "deleting") records in
      if running <> [] then begin
        t.log
          (Format.asprintf "cut off from project %s (%a): suspending its %d sandbox(es)" t.config.project C.pp_error e
             (List.length running));
        (* Ours suspended (or removed, volumes kept, by a control plane
           without suspend); unlabelled under this project's keys (no task
           to check them against: the board refuses us) suspended only,
           which keeps everything; another server's left alone. *)
        let own_key k = String.starts_with ~prefix:(t.config.project ^ "/") k in
        if not dry_run then
          List.iter
            (fun r ->
              match Owned.classify ~server:t.server ~own_key r with
              | `Not_ours _ -> ()
              | (`Ours _ | `Adoptable _) as c -> (
                  match (suspend t.control r.id, c) with
                  | Ok (), _ -> t.log (Printf.sprintf "%s: suspended (cut off)" r.id)
                  | Error `Unsupported, `Ours o -> remove t ~why:"cut off (volumes kept)" o
                  | Error `Unsupported, _ -> t.log (Printf.sprintf "%s: cut off, not ours by label: left running" r.id)
                  | Error (`Failed e), _ -> t.log (Printf.sprintf "%s: suspend: %s" r.id e)))
            running
      end
  | Error e, _ -> t.log (Format.asprintf "tasks: %a" C.pp_error e)
  | _, Error e -> t.log e
  | Ok views, Ok records ->
      (* Whose each sandbox is, once, here: a key ours when it is one of
         our tasks' (a workstream's, or this principal's visit to it). *)
      let own_key k =
        List.exists
          (fun (v : Task_view.t) ->
            let id = v.task.id and project = t.config.project in
            k = key ~project id || k = review_key ~project ~me:t.me id || k = answer_key ~project ~me:t.me id)
          views
      in
      let classified = List.map (Owned.classify ~server:t.server ~own_key) records in
      (* Another server's are not seen at all from here on. *)
      let records = List.filter_map (function `Ours o -> Some (Owned.record o) | `Adoptable r -> Some r | `Not_ours _ -> None) classified in
      (* Refused before creating anything when the control plane says its
         egress is open; checked on every pass, as it may change. "hosts"
         is only the least any sandbox gets: each is then created with
         egress.require, which the control plane checks for it. *)
      let refused =
        match t.refused with
        | Some _ as r -> r
        | None -> (
            match egress t.control with
            | Ok (Some e) when not (egress_ok t e || e = "hosts") -> Some (refusal e)
            | Ok _ -> None
            | Error e ->
                t.log e;
                Some e)
      in
      let views = List.fold_left (fun m (v : Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty views in
      (* One sandbox per workstream, keyed by its root; a sandbox whose
         root's session is still open stays, even with nothing open left. *)
      let wanted =
        List.map
          (fun (r, members) -> (r, desired_ws ~busy:(t.busy r) ~attached:(t.attached r) ~me:t.me members))
          (workstreams ~me:t.me views)
      in
      (* The visits (SPEC §10.4, Reviews; Questions on others' tasks): a
         sandbox each, while it owes the verdict or the answer (or a turn
         runs there), unless the host gave that visit up. *)
      let live id = match Id.Map.find_opt id views with Some v -> not (t.ended v) | None -> false in
      (* One visit sandbox per task at a time, never standing in for the
         other kind: a review is not wanted while the task's answer
         sandbox is there, nor an answer while its review sandbox is (no
         longer wanted itself, that one goes once its session ends; then
         the other is made, and seeded for what it is). *)
      let with_record kind = List.filter_map (fun r -> if kind r then task_of r else None) records in
      let answer_recs = with_record is_answer and review_recs = with_record is_review in
      let none_of l id = not (List.exists (Id.equal id) l) in
      let reviews = List.filter (fun id -> live id && none_of answer_recs id) (reviewing ~me:t.me views) in
      (* A review it does covers the question; one given up is [ended]
         above, and its question turned back with no visit. *)
      let answers =
        List.filter (fun id -> live id && none_of review_recs id) (answering ~review_runs:(Owed.reviews ~me:t.me) ~me:t.me views)
      in
      t.reviews <-
        Id.Set.of_list (reviews @ List.filter_map (fun r -> if is_review r then task_of r else None) records);
      t.answers <-
        Id.Set.of_list (answers @ List.filter_map (fun r -> if is_answer r then task_of r else None) records);
      let wanted = wanted @ List.map (fun id -> (id, Running)) (reviews @ answers) in
      (* A done task of its, at the root of a sandbox it still has, whose
         work is not exported yet (the host stopped, or the sandbox was not
         running, when its last turn ended): that sandbox runs until the
         export is tried (every outcome but a transient one sets [export]),
         never created for it (0s9a39pm). *)
      let wanted =
        let candidates =
          List.filter_map
            (fun rec_ ->
              match task_of rec_ with
              | Some r when (not (is_visit rec_)) && (not (List.mem_assoc r wanted)) && unexported_under ~me:t.me views r ->
                  Some (r, Running)
              | _ -> None)
            records
        in
        (* Whether the project has code: asked only when it matters. *)
        if candidates <> [] && t.code () then wanted @ candidates else wanted
      in
      let tasks =
        wanted
        @ List.filter_map
            (fun rec_ ->
              match task_of rec_ with
              | Some r when t.attached r && not (List.mem_assoc r wanted) -> Some (r, Running)
              | _ -> None)
            records
      in
      let actions = plan ~can_create:(refused = None) ~tasks classified in
      if dry_run then begin
        Option.iter (fun why -> t.log ("creating nothing: " ^ why)) refused;
        List.iter (fun a -> t.log (Format.asprintf "would %a" pp_action a)) actions
      end
      else begin
        List.iter (execute t views) actions;
        (match refused with
        | Some why when t.refused = None && not (String.starts_with ~prefix:"control plane" why) ->
            (* Workstreams that should run and have no sandbox. *)
            List.iter
              (fun (r, d) ->
                if d = Running && not (List.exists (fun rec_ -> task_of rec_ = Some r) records) then
                  Option.iter (fun v -> refuse t v why) (Id.Map.find_opt r views))
              tasks
        | _ -> ());
        (* The sandboxes' problems, on their workstreams' roots. *)
        List.iter
          (fun rec_ ->
            match Option.bind (task_of rec_) (fun r -> Id.Map.find_opt r views) with
            | Some v when Handle.equal v.task.owner t.me -> report_problems t v rec_
            | _ -> ())
          records;
        (* A task whose sandbox went away for a reason no action covers
           (its task was reassigned and the record is gone) keeps no stale
           state. *)
        Id.Map.iter
          (fun id (v : Task_view.t) ->
            if
              Task.String_map.mem field v.task.fields
              && Option.value (List.assoc_opt id tasks) ~default:Absent = Absent
              && Handle.equal v.task.owner t.me
              && not (List.exists (fun r -> task_of r = Some id) records)
            then set_field t v None)
          views
      end

let default_log msg = prerr_endline ("coalesce agent sandboxes: " ^ msg)

(** Reconcile until killed (or once, with [once]). [wake] (capacity 1)
    lets the caller ask for a pass; [busy] and [attached] say which tasks
    have a session in a turn, or open (see {!desired}). *)
let run ?(log = default_log) ?(once = false) ?(dry_run = false) ?(busy = fun _ -> false) ?(attached = fun _ -> false) ?(code = fun () -> false) ?(ended = fun _ -> false) ?wake ?current ~sw ~clock ~client ~control config =
  let me =
    match C.whoami client with
    | Ok p -> p
    | Error e -> failwith (Format.asprintf "whoami: %a" C.pp_error e)
  in
  let poster = if me.Principal.kind = Principal.Agent then Some (C.As_host.of_client client) else None in
  let me = me.handle in
  let server =
    match C.server_id client with
    | Ok (Some id) -> Some id
    | Ok None ->
        log "the server gives no identity (an older server): sandboxes are not labelled as ours, and none is stopped or removed";
        None
    | Error e -> failwith (Format.asprintf "the server's identity: %a" C.pp_error e)
  in
  let t = { config; server; client; poster; control; me; busy; attached; code; refused = None; reviews = Id.Set.empty; answers = Id.Set.empty; ended; log } in
  if once then pass ~dry_run t
  else begin
    (* Wake-ups: revisions of the project, and a timer. One pending wake-up
       is enough: a pass reads the whole state. *)
    let wake = match wake with Some w -> w | None -> Eio.Stream.create 1 in
    let poke () = if Eio.Stream.length wake = 0 then Eio.Stream.add wake () in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        let rec follow () =
          (match
             C.events ~projects:[ config.project ] client (function
               | Live.Revision _ ->
                   poke ();
                   `Continue
               | _ -> `Continue)
           with
          | Ok () -> ()
          | Error e -> log (Format.asprintf "events: %a" C.pp_error e)
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          | exception e -> log ("events: " ^ Printexc.to_string e));
          Eio.Time.sleep clock 5.;
          poke ();
          follow ()
        in
        follow ());
    (* The control plane's changes too (a sandbox that dies), when it
       streams them; the timer covers those that do not. *)
    Eio.Fiber.fork_daemon ~sw (fun () ->
        let labels = [ (label_project, config.project); (label_principal, Handle.to_string me) ] in
        let rec follow () =
          match try events control ~labels (fun _ -> poke ()) with Eio.Cancel.Cancelled _ as e -> raise e | e -> Error (Printexc.to_string e) with
          | Error e when String.starts_with ~prefix:"control plane: 404" e ->
              log "the control plane has no event stream: relying on the timer";
              `Stop_daemon
          | r ->
              (match r with Error e -> log e | Ok () -> ());
              Eio.Time.sleep clock 5.;
              poke ();
              follow ()
        in
        follow ());
    Eio.Fiber.fork_daemon ~sw (fun () ->
        let rec tick () =
          Eio.Time.sleep clock config.interval;
          poke ();
          tick ()
        in
        tick ());
    let rec loop () =
      (* The configuration as it is now ([current]: the agent's profile,
         which may change), for the sandboxes created from here on. *)
      (* A pass that fails (a transport failure, a bug) is logged, and the
         next one comes, at the next poke (84jyqfmf §2.7). *)
      (try
         Option.iter (fun f -> t.config <- f ()) current;
         pass ~dry_run t
       with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> log ("a pass failed: " ^ Printexc.to_string e));
      Eio.Stream.take wake;
      loop ()
    in
    loop ()
  end
