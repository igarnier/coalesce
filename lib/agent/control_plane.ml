(* A sandbox control plane's API v1 (abscind's), as the agent host uses
   it: its records, labels and keys, and its calls. Which server a sandbox
   is (Owned) decides what may be stopped or destroyed: the calls that do
   take an Owned.t (or a Suspendable.t), never a bare id. See
   control_plane.mli. *)

open Coalesce_core
open Coalesce_api
open V1

(* ---------- Records ---------- *)

(* A problem's kind (rgt4g15b): those abscind's control raises (its
   control.ml at c31bdfa: raise_problem), and any other, kept by name. *)
module Problem_kind = struct
  type t =
    | Egress_refused
    | Egress_refused_more
    | Proxy_down
    | Proxy_detached
    | Proxy_dns
    | Proxy_token_lost
    | Ca_replaced
    | Egress_policy_invalid
    | Egress_policy_unread
    | Egress_policy_stale
    | Log_unbounded
    | Model_credential_rejected
    | Model_quota
    | Not_seeded
    | Unknown of string

  let of_string = function
    | "egress-refused" -> Egress_refused
    | "egress-refused-more" -> Egress_refused_more
    | "proxy-down" -> Proxy_down
    | "proxy-detached" -> Proxy_detached
    | "proxy-dns" -> Proxy_dns
    | "proxy-token-lost" -> Proxy_token_lost
    | "ca-replaced" -> Ca_replaced
    | "egress-policy-invalid" -> Egress_policy_invalid
    | "egress-policy-unread" -> Egress_policy_unread
    | "egress-policy-stale" -> Egress_policy_stale
    | "log-unbounded" -> Log_unbounded
    | "model-credential-rejected" -> Model_credential_rejected
    | "model-quota" -> Model_quota
    | "not-seeded" -> Not_seeded
    | s -> Unknown s

  let to_string = function
    | Egress_refused -> "egress-refused"
    | Egress_refused_more -> "egress-refused-more"
    | Proxy_down -> "proxy-down"
    | Proxy_detached -> "proxy-detached"
    | Proxy_dns -> "proxy-dns"
    | Proxy_token_lost -> "proxy-token-lost"
    | Ca_replaced -> "ca-replaced"
    | Egress_policy_invalid -> "egress-policy-invalid"
    | Egress_policy_unread -> "egress-policy-unread"
    | Egress_policy_stale -> "egress-policy-stale"
    | Log_unbounded -> "log-unbounded"
    | Model_credential_rejected -> "model-credential-rejected"
    | Model_quota -> "model-quota"
    | Not_seeded -> "not-seeded"
    | Unknown s -> s

  (* A problem's key is its kind, then ":" and its subject, if any. *)
  let of_key k = of_string (match String.index_opt k ':' with Some i -> String.sub k 0 i | None -> k)

  type recreatable = Token_lost | Ca_replaced | Policy_invalid | Log_unbounded

  let of_recreatable : recreatable -> t = function
    | Token_lost -> Proxy_token_lost
    | Ca_replaced -> Ca_replaced
    | Policy_invalid -> Egress_policy_invalid
    | Log_unbounded -> Log_unbounded

  let urgent : recreatable -> bool = function Token_lost | Ca_replaced | Policy_invalid -> true | Log_unbounded -> false

  type handling = Needs_person | Recreate of recreatable | Note_only

  (* Every kind named: a new one is classified here, once (w22czbnj).
     Needs a person: the agent's traffic, or its model, refused as a whole
     until someone acts. Recreated: refused as a whole until recreated
     (a lost token, a policy entry control's files cannot make), its model
     out of reach until then (a CA replaced), or an unbounded log, which a
     recreate bounds. Notes: a host refused, a
     stale policy (raised on every sandbox at once, most unaffected; it
     heals by itself), a kind not known yet. *)
  let handling : t -> handling = function
    | Proxy_down | Proxy_detached | Proxy_dns | Egress_policy_unread | Model_credential_rejected | Model_quota | Not_seeded -> Needs_person
    | Proxy_token_lost -> Recreate Token_lost
    | Ca_replaced -> Recreate Ca_replaced
    | Egress_policy_invalid -> Recreate Policy_invalid
    | Log_unbounded -> Recreate Log_unbounded
    | Egress_refused | Egress_refused_more | Egress_policy_stale | Unknown _ -> Note_only
end

(** What went wrong for a sandbox (abscind's [problems]): [key] is its
    kind and subject, stable while it lasts; [message] is for a person.
    [kind] is an open set (abscind's, as of its main c31bdfa):
    - "egress-refused", "egress-refused-more": a host the agent tried,
      refused (the allow-list);
    - "proxy-down": the egress proxy is not running;
    - "proxy-detached" (its main 8e6ca41): it runs, but is not attached to
      the sandbox's network, so the sandbox reaches no host; control tries
      again every minute, and clears it once attached;
    - "proxy-dns": it runs but cannot resolve names, so the sandbox can
      probably reach no host; cleared by the first lookup that succeeds;
    - "proxy-token-lost": control's copy of the sandbox's proxy token is
      empty after a crash; the proxy refuses all its traffic until the
      sandbox is recreated;
    - "ca-replaced": abscind's CA was replaced since the sandbox started:
      the agent does not trust the proxy for the model API, until it is
      stopped and resumed, or recreated;
    - "egress-policy-invalid": control's files for the sandbox make no
      valid policy entry; denied everything until it is recreated;
    - "egress-policy-unread": the proxy could not read the entry (an
      image older than control); denied everything until the image is
      rebuilt, a person's action;
    - "egress-policy-stale": control could not write the policy; the
      previous one applies, retried each minute; raised on every sandbox
      at once;
    - "log-unbounded": made before control bounded containers' logs;
      recreating it bounds it, with no hurry;
    - "model-credential-rejected", "model-quota": the model API's;
    - … any other, carried as its text. *)
type problem = { pkey : string; pkind : Problem_kind.t; message : string; count : int option }

(* A sandbox's state (rgt4g15b), as abscind's control reports it (its
   control.ml at 764a499, experiments-01): creating (Podman's created,
   configured or initialized, while control creates it; otherwise such a
   container reads exited, "never started"), running, paused, exited
   (Podman's stopping, exited or stopped), deleting (Podman's removing).
   "deleted" is only in its events stream, never in a record. Anything else
   passes through: in practice Podman's "unknown" (also control's when
   Podman gives no state), or a later state: [Unknown], which the host
   leaves alone. Paused without [suspended] is never "broken": paused
   outside control (podman pause), or a resume in progress (control clears
   [suspended], then unpauses). [Gone] is ours, never sent by control:
   the record made from a kept volume with no sandbox behind it
   ([record_of_volume]); so of_string never gives it, and "gone" from
   control would be [Unknown "gone"] (to_string and of_string do not
   round-trip on it, on purpose). *)
module State = struct
  type t = Creating | Running | Paused | Exited | Deleting | Gone | Unknown of string

  let of_string = function
    | "creating" -> Creating
    | "running" -> Running
    | "paused" -> Paused
    | "exited" -> Exited
    | "deleting" -> Deleting
    | s -> Unknown s

  let to_string = function
    | Creating -> "creating"
    | Running -> "running"
    | Paused -> "paused"
    | Exited -> "exited"
    | Deleting -> "deleting"
    | Gone -> "gone"
    | Unknown s -> s

  let is_running = function Running -> true | Creating | Paused | Exited | Deleting | Gone | Unknown _ -> false
end

(* A sandbox's egress (rgt4g15b): an unknown one is never taken for an
   allow-list (neither confined nor accepted where one is required). *)
module Egress = struct
  type t = Open | Allowlist | Unknown of string

  let of_string = function "open" -> Open | "allowlist" -> Allowlist | s -> Unknown s
  let to_string = function Open -> "open" | Allowlist -> "allowlist" | Unknown s -> s

  (* Confined: an allow-list, and nothing else (approvals are skipped in
     it, SPEC §10.4). *)
  let confined = function Allowlist -> true | Open | Unknown _ -> false
end

module Exit_status = Exit_status

(** A sandbox as the control plane reports it. [state] is an open set:
    "creating", "running", "paused", "exited", "deleting", … *)
type record = {
  id : string;
  key : string option;
  state : State.t;
  detail : string;
  exit_status : Exit_status.t option;
  egress : Egress.t;
  labels : (string * string) list;
  problems : problem list;
  suspended : string option;
      (** "stop" or "pause": set aside on purpose (abscind's suspend), not
          crashed; [None] otherwise, and for one that runs, or may
          ([record_of_json]) *)
  created : string option;
      (** its [createdAt], as given: tells a sandbox from one made again
          under the same key, which has the same id (53fz0s4n) *)
  agent : string option;
}

let record_of_json (j : Yojson.Safe.t) =
  let open Yojson.Safe.Util in
  try
    let state = State.of_string (j |> member "state" |> to_string) in
    Ok
      {
        id = j |> member "id" |> to_string;
        key = j |> member "key" |> to_string_option;
        state;
        detail = (match j |> member "detail" with `String s -> s | _ -> "");
        exit_status = Exit_status.of_json (j |> member "exitStatus");
        egress = (match j |> member "egress" with `String s -> Egress.of_string s | _ -> Open);
        labels =
          (match j |> member "labels" with
          | `Assoc l -> List.filter_map (function k, `String v -> Some (k, v) | _ -> None) l
          | _ -> []);
        (* Set aside: nothing runs in it. One that runs is not, whatever else
           its record says, nor is one that may run, its state not known: every
           reader takes a suspended one as needing no stop (n2epk78x). *)
        suspended =
          (match (state, j |> member "suspended") with
          | (Running | Creating | Unknown _), _ -> None
          | (Paused | Exited | Deleting | Gone), `String s -> Some s
          | (Paused | Exited | Deleting | Gone), _ -> None);
        created = (match j |> member "createdAt" with `String s -> Some s | _ -> None);
        agent = (match j |> member "agent" with `String s -> Some s | _ -> None);
        problems =
          (match j |> member "problems" with
          | `List l ->
              List.filter_map
                (fun p ->
                  match (member "key" p, member "kind" p, member "message" p) with
                  | `String k, `String kind, m ->
                      Some { pkey = k; pkind = Problem_kind.of_string kind; message = (match m with `String s -> s | _ -> ""); count = (match member "count" p with `Int n -> Some n | _ -> None) }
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

(** A review sandbox's (SPEC §10.4, Reviews): one per task, reviewer and
    round (s1f4mb1t), so that no round is given an earlier one's code, from a
    sandbox or a volume left behind. Without [round]: as they were named
    before. *)
let review_key ~project ~me ?round task =
  key ~project task ^ "/review/" ^ Handle.to_string me ^ match round with Some r -> "/" ^ string_of_int r | None -> ""

let label_review = "coalesce.review"

(** An answer's sandbox (SPEC §10.4, Questions on others' tasks): its key
    and label, beside a review's. *)
let answer_key ~project ~me task = key ~project task ^ "/answer/" ^ Handle.to_string me

let label_answer = "coalesce.answer"

(** A sandbox where its principal reviews someone's task. *)
let is_review (r : record) = List.mem_assoc label_review r.labels

(** The round a review's sandbox is for, from its key; none for one made
    before the key had it. *)
let review_round (r : record) =
  match Option.map (fun k -> List.rev (String.split_on_char '/' k)) r.key with
  | Some (n :: _ :: "review" :: _) -> int_of_string_opt n
  | _ -> None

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

  (* What [put] just created ([Created]): ours, by construction. *)
  val made : record -> t

  module Adoptable : sig
    type t

    val record : t -> record
  end

  val classify : server:string option -> own_key:(string -> bool) -> record -> [ `Ours of t | `Adoptable of Adoptable.t | `Not_ours of record ]
  val for_reset : Adoptable.t -> t
end = struct
  type t = record

  let record r = r
  let made r = r

  module Adoptable = struct
    type t = record

    let record r = r
  end

  let classify ~server ~own_key (r : record) =
    match (List.assoc_opt label_server r.labels, server) with
    | Some s, Some me when String.equal s me -> `Ours r
    | Some _, _ -> `Not_ours r
    | None, _ when Option.fold ~none:false ~some:own_key r.key -> `Adoptable r
    | None, _ -> `Not_ours r

  let for_reset a = a
end

(* What may be suspended: ours, or, cut off from the board (no task to
   check a key against), an unlabelled one under the project's keys (made
   before the label: the right side to err on, as a suspension keeps
   everything). Never deleted for that. *)
module Suspendable : sig
  type t

  val of_owned : Owned.t -> t
  val cut_off : server:string option -> project:string -> record -> t option
  val record : t -> record
  val forced : t -> bool
end = struct
  type t = { record : record; forced : bool }

  let of_owned o = { record = Owned.record o; forced = false }
  let record t = t.record
  let forced t = t.forced

  let cut_off ~server ~project (r : record) =
    match Owned.classify ~server ~own_key:(fun k -> String.starts_with ~prefix:(project ^ "/") k) r with
    | `Ours o -> Some { record = Owned.record o; forced = true }
    | `Adoptable a -> Some { record = Owned.Adoptable.record a; forced = true }
    | `Not_ours _ -> None
end

(* ---------- Control plane client ---------- *)

type control = {
  http : Cohttp_eio.Client.t;
  sw : Eio.Switch.t;
  base : string;
  token : string;
  deadline : float;  (** a request's; a file's transfer has [Deadline.file] *)
  sandbox_deadline : float;  (** a request's that makes, deletes, suspends or resumes a sandbox *)
  log : string -> unit;  (** what a listing skips is said here *)
  skipped : (string, unit) Hashtbl.t;  (** the records already said skipped: each said once *)
}

let base c = c.base
let token c = c.token

(* Its default log is the sink (a837m2e8): this module echoes the control
   plane's error bodies. *)
let control ?deadline ?sandbox_deadline ?(log = Log_text.sink ~prefix:"coalesce control plane: ") ~sw ~net ~base ~token () =
  let base = if String.ends_with ~suffix:"/" base then String.sub base 0 (String.length base - 1) else base in
  (* https as the forge does it (the system's CA certificates, read at the
     first https connection only). *)
  { http = Cohttp_eio.Client.make ~https:(Some Coalesce_forge.Https.connect) net; sw; base; token;
    deadline = Option.value deadline ~default:Coalesce_request.Deadline.request;
    sandbox_deadline = (match (sandbox_deadline, deadline) with Some d, _ | None, Some d -> d | None, None -> Coalesce_request.Deadline.sandbox);
    log; skipped = Hashtbl.create 4 }

(* [path] is already encoded. *)
let request c ?deadline meth ?body path =
  let deadline = Option.value deadline ~default:c.deadline in
  let uri = Uri.of_string (c.base ^ path) in
  let headers =
    Http.Header.of_list
      (("authorization", "Bearer " ^ c.token)
      :: (match body with Some _ -> [ ("content-type", "application/json") ] | None -> []))
  in
  match
    (* A switch per request, which closes its connection (one on [c.sw]
       would stay open as long as the host: see Client.raw); within a
       deadline (pgp27de4): a control plane that stops answering hangs
       neither the reconciler's pass nor an attach. Its exceptions sorted
       (Guard). *)
    Coalesce_request.Guard.run ~peer:Coalesce_forge.Https.peer_failure @@ fun () ->
    Coalesce_request.Deadline.within deadline @@ fun () ->
    Eio.Switch.run @@ fun sw ->
    let body = Option.map (fun b -> Cohttp_eio.Body.of_string (Yojson.Safe.to_string b)) body in
    let resp, rbody = Cohttp_eio.Client.call c.http ~sw ~headers ?body meth uri in
    let text = Eio.Buf_read.(parse_exn take_all) rbody ~max_size:(16 * 1024 * 1024) in
    (Http.Status.to_int (Http.Response.status resp), text)
  with
  | Ok (Some r) -> Ok r
  | Ok None -> Error (Printf.sprintf "control plane: no answer within %.0f s" deadline)
  | Error (Peer m) -> Error ("control plane unreachable: " ^ m)
  | Error (Unexpected m) -> Error ("control plane: unexpected: " ^ m)

(* The most a sandbox's export may download (dysr9des): a bundle is the
   agent's to make, as large as its disk; refused past this, before git
   sees the file. *)
let max_export_bundle = 256 * 1024 * 1024

exception Too_large

(* A request whose body is the file [upload] (a git bundle), or whose
   successful answer goes to the file [download], at most [max_download]
   bytes (refused past it, the file removed): bundles can be large. *)
let request_file c meth ?upload ?download ?max_download path =
  let uri = Uri.of_string (c.base ^ path) in
  match
    (* Within a file's deadline (pgp27de4): an import's upload or an
       export's download that stalls ends. Its exceptions sorted (Guard);
       Too_large, our own, kept apart as a value. *)
    Coalesce_request.Guard.run ~peer:Coalesce_forge.Https.peer_failure @@ fun () ->
    try Ok (
    Coalesce_request.Deadline.within Coalesce_request.Deadline.file @@ fun () ->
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
        let limit = Option.value max_download ~default:max_int in
        (* Declared too large: refused before reading any of it. *)
        (match Option.bind (Http.Header.get (Http.Response.headers resp) "content-length") int_of_string_opt with
        | Some n when n > limit -> raise Too_large
        | _ -> ());
        Eio.Path.with_open_out ~create:(`Or_truncate 0o600) Eio.Path.(fs / file) (fun out ->
            let buf = Cstruct.create 65536 in
            let rec copy total =
              match Eio.Flow.single_read rbody buf with
              | n ->
                  if total + n > limit then raise Too_large;
                  Eio.Flow.write out [ Cstruct.sub buf 0 n ];
                  copy (total + n)
              | exception End_of_file -> ()
            in
            copy 0);
        (status, "")
    | _ -> (status, Eio.Buf_read.(parse_exn take_all) rbody ~max_size:(16 * 1024 * 1024)))
    with Too_large -> Error `Too_large
  with
  | Ok (Ok (Some r)) -> Ok r
  | Ok (Ok None) -> Error (Printf.sprintf "control plane: the transfer did not end within %.0f s" Coalesce_request.Deadline.file)
  | Ok (Error `Too_large) ->
      (match download with Some (_, file) -> (try Sys.remove file with Sys_error _ -> ()) | None -> ());
      Error
        (Printf.sprintf "control plane: the file is larger than %d MiB, refused" (Option.value max_download ~default:0 / (1024 * 1024)))
  | Error (Peer m) -> Error ("control plane unreachable: " ^ m)
  | Error (Unexpected m) -> Error ("control plane: unexpected: " ^ m)

let json text = try Ok (Yojson.Safe.from_string text) with Yojson.Json_error m -> Error ("invalid JSON: " ^ m)
let ( let* ) = Result.bind

let error_of status text =
  let m =
    match json text with
    | Ok (`Assoc l) -> ( match List.assoc_opt "error" l with Some (`String s) -> s | _ -> text)
    | _ -> text
  in
  (* The control plane's own text, bounded where it enters (a837m2e8): a
     note that carries it keeps its lines, escaped where it is shown; a
     log line, at its sink. *)
  Printf.sprintf "control plane: %d %s" status (Log_text.bounded ~max:1000 m)

(* An error's machine-readable reason, if any. *)
let reason_of text =
  match json text with
  | Ok (`Assoc l) -> ( match List.assoc_opt "reason" l with Some (`String r) -> Some r | _ -> None)
  | _ -> None

let enc = Uri.pct_encode ~component:`Authority

(** A sandbox's volumes as the control plane keeps them (GET /v1/volumes):
    kept by a deletion with keepVolume, or in use by its sandbox. *)
type volume = { vid : string; vkey : string; vlabels : (string * string) list; in_use : bool }

(* A kept volume as the record of its (gone) sandbox, to classify it. *)
let record_of_volume (v : volume) =
  { id = v.vid; key = Some v.vkey; state = Gone; detail = ""; exit_status = None; egress = Unknown ""; labels = v.vlabels; problems = []; suspended = None; created = None; agent = None }

(* A visit's volume: by its labels, or by its key's shape
   (<project>/<task>/review/<who>, with its round or, before s1f4mb1t,
   without; …/answer/<who>) for one labelled before the visits' labels. *)
let is_visit_volume (v : volume) =
  is_visit (record_of_volume v)
  ||
  match List.rev (String.split_on_char '/' v.vkey) with
  | _ :: ("review" | "answer") :: _ | _ :: _ :: "review" :: _ -> true
  | _ -> false

(** The volumes carrying all of [labels] (abscind's GET /v1/volumes, for
    garbage collection). Read only. *)
let volumes c ~labels =
  let query = String.concat "&" (List.map (fun (k, v) -> "label=" ^ enc (k ^ "=" ^ v)) labels) in
  let* status, text = request c `GET ("/v1/volumes?" ^ query) in
  if status <> 200 then Error (error_of status text)
  else
    let* j = json text in
    let member = Coalesce_api.J.field in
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
            (* A record that cannot be read is skipped and said, the rest
               kept: one sandbox must not blind the host to every other
               (coalesce-df). *)
            Ok
              (List.filter_map
                 (fun r ->
                   match record_of_json r with
                   | Ok r -> Some r
                   | Error e ->
                       (* Said once per record, not at every pass (coalesce-4c). *)
                       let what = match r with `Assoc l -> (match List.assoc_opt "id" l with Some (`String id) -> id | _ -> Yojson.Safe.to_string r) | _ -> Yojson.Safe.to_string r in
                       if not (Hashtbl.mem c.skipped what) then begin
                         Hashtbl.replace c.skipped what ();
                         c.log ("control plane: a sandbox record skipped (" ^ Log_text.shown e ^ "): " ^ Log_text.shown ~max:1000 (Yojson.Safe.to_string r))
                       end;
                       None)
                 rs)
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

(** A task's own keys: its workstream's, and this principal's visits'. For
    what was made before the server's label, so before a review's key had its
    round: the older one alone. *)
let task_keys ~project ~me task = [ key ~project task; review_key ~project ~me task; answer_key ~project ~me task ]

(** Of [records], those this server may use: its own, and those made
    before the label under one of its tasks' keys ([own_key]). *)
let usable ~server ~own_key records =
  List.filter_map
    (fun r -> match Owned.classify ~server ~own_key r with `Ours o -> Some (Owned.record o) | `Adoptable a -> Some (Owned.Adoptable.record a) | `Not_ours _ -> None)
    records

(** A task's sandboxes that this server may use (attach, seed, export). *)
let of_task c ~server ~project ~me task =
  Result.map (usable ~server ~own_key:(fun k -> List.mem k (task_keys ~project ~me task))) (list c ~labels:(labels ~project ~me ~task ()))

(** The control plane's egress policy (GET /v1/info): an open set, where
    only "allowlist" limits egress. [None] if the control plane does not
    say (older versions): then it is learnt from the first record. *)
let egress c =
  let* status, text = request c `GET "/v1/info" in
  (* No /v1/info: it announces nothing (g9sbk5yf), as one without the
     field; each spec's require still holds the sandbox to an allow-list. *)
  if status = 404 then Ok None
  else if status <> 200 then Error (error_of status text)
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
    let member = Coalesce_api.J.field in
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
  | Created of Owned.t  (** made by this call: ours *)
  | Existing of record
  | Unreadable of string
      (** there under that key, but its record cannot be read (why): not a
          failed creation; left alone, said once (coalesce-4c) *)
  | Conflict of string
  | Egress_refused of string
      (** the spec required "allowlist" egress, which this sandbox would not
          get: why, for a person (what to change) *)

type start_error = Start_failed of string | Start_refused of string | Not_answered of string

let start_error = function Start_failed e | Start_refused e | Not_answered e -> e

let start_error_of status text =
  let e = error_of status text in
  (* 504: a Podman command of it hung, and what it did is not known
     (n2epk78x). *)
  if status = 504 then Not_answered e else if status >= 500 then Start_failed e else if status >= 400 then Start_refused e else Not_answered e

let not_answered r = Result.map_error (fun e -> Not_answered e) r

(** Create the sandbox of [key] unless it exists (idempotent). *)
let put c ~key spec =
  let* status, text = not_answered (request c ~deadline:c.sandbox_deadline `PUT ("/v1/sandboxes/" ^ enc key) ~body:spec) in
  match status with
  | 200 | 201 ->
      let* j = not_answered (json text) in
      (match record_of_json j with
      (* Created by this call, with our labels: ours (Owned). *)
      | Ok r -> Ok (if status = 201 then Created (Owned.made r) else Existing r)
      | Error why -> Ok (Unreadable why))
  | 409 -> Ok (Conflict (error_of status text))
  | 400 -> (
      match json text with
      | Ok (`Assoc l) when List.assoc_opt "reason" l = Some (`String "egress_not_allowlist") ->
          Ok (Egress_refused (match List.assoc_opt "why" l with Some (`String w) -> w | _ -> error_of status text))
      | _ -> Error (start_error_of status text))
  | _ -> Error (start_error_of status text)

(** Delete a sandbox (idempotent), keeping its volumes if [keep_volume]: a
    sandbox recreated for the same key reuses them. *)
(** Set a sandbox aside (abscind's suspend, mode stop: its container
    stopped, volumes kept, surviving restarts), or bring it back.
    [Error `Unsupported] from a control plane without these endpoints;
    [Error (`Unfinished _)] for one whose creation didn't finish. *)
let suspend c (s : Suspendable.t) =
  let id = (Suspendable.record s).id in
  let force = if Suspendable.forced s then "&force=1" else "" in
  match request c ~deadline:c.sandbox_deadline `POST ("/v1/sandboxes/" ^ enc id ^ "/suspend?mode=stop" ^ force) ~body:(`Assoc []) with
  | Error e -> Error (`Failed e)
  | Ok ((200 | 204), _) -> Ok ()
  | Ok ((404 | 405), text)
    when Option.is_none (Stringext.find_from text ~pattern:"no sandbox") ->
      (* Not "no such sandbox": no such endpoint. *)
      Error `Unsupported
  | Ok (409, text) when reason_of text = Some "creation_unfinished" -> Error (`Unfinished (error_of 409 text))
  | Ok (status, text) -> Error (`Failed (error_of status text))

let resume c id =
  match request c ~deadline:c.sandbox_deadline `POST ("/v1/sandboxes/" ^ enc id ^ "/resume") ~body:(`Assoc []) with
  | Error e -> Error (Not_answered e)
  | Ok ((200 | 204), _) -> Ok ()
  | Ok (status, text) -> Error (start_error_of status text)

type delete_error = Delete_failed of string | Delete_not_known of string

let delete_error = function Delete_failed e | Delete_not_known e -> e

let delete_raw c ~keep_volume (o : Owned.t) =
  let id = (Owned.record o).id in
  match request c ~deadline:c.sandbox_deadline `DELETE ("/v1/sandboxes/" ^ enc id ^ if keep_volume then "?keepVolume=1" else "") with
  | Error e -> Error (Delete_not_known e)
  | Ok ((200 | 204 | 404), _) -> Ok ()
  | Ok (status, text) ->
      let e = error_of status text in
      Error (if status >= 400 && status <= 500 then Delete_failed e else Delete_not_known e)

let delete c o = Result.map_error delete_error (delete_raw c ~keep_volume:true o)

type reason =
  | Visit_over
  | Task_gone of { task : Id.t; answer : string }
  | Settled of { task : Id.t }
  | Reset_by of Handle.t

let reason_to_string = function
  | Visit_over -> "a visit's sandbox, its visit over"
  | Task_gone { task; answer } -> Printf.sprintf "its task %s no longer exists (the server: %s)" (Id.to_string task) answer
  | Settled { task } ->
      Printf.sprintf
        "its slot %s collectable by the typed rules: every member settled (at the forge, merged, or nothing to push); \
         files never committed, and the agent's session, not kept"
        (Id.to_string task)
  | Reset_by h -> "reset by " ^ Handle.to_string h

let destroy c ~log reason (o : Owned.t) =
  let r = Owned.record o in
  log (Printf.sprintf "%s (%s): destroyed with its volumes: %s" r.id (Option.value r.key ~default:"?") (reason_to_string reason));
  delete_raw c ~keep_volume:false o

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
    Coalesce_request.Guard.run ~peer:Coalesce_forge.Https.peer_failure @@ fun () ->
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.call c.http ~sw ~headers `GET uri in
    let status = Http.Status.to_int (Http.Response.status resp) in
    if status <> 200 then Error (error_of status (Eio.Buf_read.(parse_exn take_all) body ~max_size:(1024 * 1024)))
    else
      match
        Coalesce_client.Client.read_events body (fun (e : Sse.event) ->
            let kind =
              match json e.data with
              | Ok (`Assoc l) -> ( match List.assoc_opt "event" l with Some (`String k) -> k | _ -> "update")
              | _ -> "update"
            in
            f kind;
            Ok `Continue)
      with
      | Ok () -> Ok ()
      (* Past the decoder's bounds (bgpv2ctd): the stream ends. *)
      | Error (`Stream why) -> Error ("control plane events: " ^ why)
      | Error (`Event (_ : unit)) -> Ok ()
  with
  | Ok r -> r
  | Error (Peer m) -> Error ("control plane events: " ^ m)
  | Error (Unexpected m) -> Error ("control plane events: unexpected: " ^ m)


(* ---------- Code (abscind A3) ---------- *)

type git_state = {
  upstream : (string * string) list;  (** the upstream refs: (branch, sha) *)
  untracked : string list;
      (** files neither tracked nor ignored, which an export with
          [`Tracked] leaves out (at most abscind's cap) *)
  untracked_truncated : bool;  (** more than [untracked] lists *)
  branches : (string * string) list;  (** the local branches: (name, tip) *)
  dirty : bool option;  (** tracked or untracked changes; [None]: the sandbox could not tell *)
  modified : int option;  (** tracked files changed; [None]: could not tell *)
}

(** The sandbox's repository: [None] before any import. *)
exception No_busy_route of string

let () =
  Printexc.register_printer (function
    | No_busy_route id ->
        Some
          (Printf.sprintf
             "the control plane has no busy route (sandbox %s listed running, its busy read a 404): abscind before pt6w50dr; upgrade it: the host stops rather than never compare"
             id)
    | _ -> None)

type prompts = { unanswered : string list; channel : string; last_seq : int }
type activity = { busy : bool option; in_turn : bool option; prompts : prompts option }

let activity c id =
  match request c `GET ("/v1/sandboxes/" ^ enc id ^ "/busy") with
  | Error e -> `Failed e
  | Ok (404, _) -> `Not_found
  | Ok (200, text) -> (
      match json text with
      | Error e -> `Failed e
      | Ok j -> (
          let said = match Yojson.Safe.Util.member "activity" j with `Assoc a -> a | _ -> [] in
          let in_turn = match List.assoc_opt "turnInProgress" said with Some (`Bool b) -> Some b | _ -> None in
          let prompts =
            match (List.assoc_opt "prompts" said, List.assoc_opt "channel" said, List.assoc_opt "lastSeq" said) with
            | Some (`List ids), Some (`String channel), Some (`Int last_seq) -> Some { unanswered = List.map Yojson.Safe.to_string ids; channel; last_seq }
            | _ -> None
          in
          match Yojson.Safe.Util.member "busy" j with
          | `Bool b -> `Activity { busy = Some b; in_turn; prompts }
          | `Null -> `Activity { busy = None; in_turn; prompts }
          | _ -> `Failed "busy: not a boolean or null"))
  | Ok (status, text) -> `Failed (error_of status text)

let busy c id = match activity c id with `Activity a -> `Busy a.busy | (`Not_found | `Failed _) as r -> r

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
               branches = pairs (member "branches");
               dirty = (match member "dirty" with `Bool b -> Some b | _ -> None);
               modified = (match member "modified" with `Int n -> Some n | _ -> None);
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

module Export_answer = struct
  type t =
    | Turn_in_progress
    | Not_on_ref
    | Nothing_to_export
    | Not_running
    | Transfer_in_progress
    | Too_large of string
    | Sandbox_timeout
    | Gateway_timeout of string
    | Status_unread
    | Gone
    | Bad_request of string
    | Git_failed of string
    | Unreachable of string
    | Unknown of { status : int; reason : string option; message : string }

  let of_status status ~reason ~message =
    match (status, reason) with
    | 409, Some "turn_in_progress" -> Turn_in_progress
    | 409, Some "not_on_ref" -> Not_on_ref
    | 409, Some "nothing_to_export" -> Nothing_to_export
    | 409, Some "not_running" -> Not_running
    | 409, Some "transfer_in_progress" -> Transfer_in_progress
    | 413, _ -> Too_large message
    | 504, Some "sandbox_timeout" -> Sandbox_timeout
    | 504, _ -> Gateway_timeout message
    | 502, _ -> Status_unread
    | 404, _ -> Gone
    | 400, _ -> Bad_request message
    | 500, _ -> Git_failed message
    | _ -> Unknown { status; reason; message }

  let describe = function
    | Turn_in_progress -> "a turn is in progress"
    | Not_on_ref -> "HEAD is not on the branch"
    | Nothing_to_export -> "nothing to export"
    | Not_running -> "the sandbox does not run"
    | Transfer_in_progress -> "another transfer of the sandbox is under way"
    | Too_large m -> "too large: " ^ m
    | Sandbox_timeout -> "the sandbox's commands passed the transfer deadline"
    | Gateway_timeout m -> "a gateway timeout: " ^ m
    | Status_unread -> "the agent's turn status was not read"
    | Gone -> "no such sandbox"
    | Bad_request m -> "refused: " ^ m
    | Git_failed m -> "git failed in the sandbox: " ^ m
    | Unreachable m -> "no answer: " ^ m
    | Unknown { status; reason; message } ->
        Printf.sprintf "an answer the host does not know: %d%s, %s" status (match reason with Some r -> " (" ^ r ^ ")" | None -> "") message
end

(** The work on [ref_] since [base], as a bundle written to [file];
    [commit_dirty] commits what is not yet (with [message]) when HEAD is on
    [ref_]: [`Tracked] the tracked files' changes only, [`All] untracked
    files too. [Error a]: the control plane's answer, an
    {!Export_answer.t}. *)
let export ?(max_bytes = max_export_bundle) c ~fs id ~ref_ ?base ?(commit_dirty = `No) ?(message = "") file =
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
  match request_file c `GET ~download:(fs, file) ~max_download:max_bytes ("/v1/sandboxes/" ^ enc id ^ "/export?" ^ query) with
  | Error e when String.ends_with ~suffix:", refused" e -> Error (Export_answer.Too_large e)
  | Error e -> Error (Export_answer.Unreachable e)
  | Ok (200, _) -> Ok ()
  | Ok (status, text) -> Error (Export_answer.of_status status ~reason:(reason_of text) ~message:(error_of status text))

