(* API version 1 (SPEC §9.2): representations and their JSON codecs. Only
   additive changes are allowed here; a breaking change goes into a new
   module [V2]. *)

open Coalesce_core

let version = "v1"
let prefix = "/api/v1"

(* ---------- Roles ---------- *)

module Role = struct
  type t = Viewer | Member | Admin

  let rank = function Viewer -> 0 | Member -> 1 | Admin -> 2
  let at_least r ~required = rank r >= rank required
  let to_string = function Viewer -> "viewer" | Member -> "member" | Admin -> "admin"

  let of_string = function
    | "viewer" -> Ok Viewer
    | "member" -> Ok Member
    | "admin" -> Ok Admin
    | s -> Error (Printf.sprintf "invalid role %S" s)

  let to_json r = J.string (to_string r)
  let of_json j = J.of_result (of_string (J.get_string j))
end

(* ---------- The host's value (O14, SPEC §3.1 hosted) ---------- *)

module Hosted_json = struct
  (* The stored form's flat record, as an object: the same keys as the
     task file's [hosted] table, so one set of rules (Hosted.of_flat). *)
  let flat_to_json (f : Hosted.flat) =
    J.obj
      J.
        [
          "work" @: string f.f_work;
          opt "head" string f.f_head;
          opt "round" int f.f_round;
          opt "since" timestamp f.f_since;
          opt "refusal" string f.f_refusal;
          opt "refusal_text" string f.f_refusal_text;
          opt "given_up_by" handle f.f_given_up_by;
          opt "turn" int f.f_turn;
          opt "compared" int f.f_compared;
          (if f.f_collecting then "collecting" @: bool true else opt "collecting" bool None);
          (if f.f_resetting then "resetting" @: bool true else opt "resetting" bool None);
          opt "occupants" (list id) f.f_occupants;
          opt "occupants_at" int f.f_occupants_at;
          opt "session" string f.f_session;
          opt "pin" id f.f_pin;
          nonempty "verdicts" string f.f_verdicts;
          nonempty "told" string f.f_told;
        ]

  (* What drives a compare-and-set refuses what it does not understand,
     as the task file's reader does: a key not of the object is an error.
     The same reader decodes a task's read-only "hosted" in every client
     (Task_view.of_json), so a client older than its server fails to read
     a task once the server writes a key it does not know. The safe side
     for a host, which must not act on a value it half understands; harsh
     for the CLI and the web, and it holds only because they are one
     binary with the server today (an assumption: a client released apart
     from its server would need the value's reading made lenient for
     display, strict for the host). *)
  let only what keys j =
    match List.find_opt (fun (k, _) -> not (List.mem k keys)) (J.assoc what j) with
    | Some (k, _) -> J.fail "%s: unknown key %S" what k
    | None -> ()

  let work_keys = [ "work"; "head"; "round"; "since"; "refusal"; "refusal_text"; "given_up_by" ]
  let value_keys = work_keys @ [ "turn"; "compared"; "collecting"; "resetting"; "occupants"; "occupants_at"; "session"; "pin"; "verdicts"; "told" ]

  let flat_of_json j : Hosted.flat =
    let open J in
    only "hosted" value_keys j;
    {
      f_work = req "work" get_string j;
      f_head = opt_field "head" get_string j;
      f_round = opt_field "round" get_int j;
      f_since = opt_field "since" get_timestamp j;
      f_refusal = opt_field "refusal" get_string j;
      f_refusal_text = opt_field "refusal_text" get_string j;
      f_given_up_by = opt_field "given_up_by" get_handle j;
      f_turn = opt_field "turn" get_int j;
      f_compared = opt_field "compared" get_int j;
      f_collecting = Option.value ~default:false (opt_field "collecting" get_bool j);
      f_resetting = Option.value ~default:false (opt_field "resetting" get_bool j);
      f_occupants = opt_field "occupants" (get_list get_id) j;
      f_occupants_at = opt_field "occupants_at" get_int j;
      f_session = opt_field "session" get_string j;
      f_pin = opt_field "pin" get_id j;
      f_verdicts = list_field "verdicts" get_string j;
      f_told = list_field "told" get_string j;
    }

  let to_json h = flat_to_json (Hosted.to_flat h)
  let of_json j = J.of_result (Hosted.of_flat (flat_of_json j))

  (* A work alone: the flat record's work keys. *)
  let work_to_json w = to_json (Hosted.with_work w Hosted.empty)
  let work_of_json j =
    only "work" work_keys j;
    (of_json j).work

  let told_to_json k = J.string (Hosted.Told.key_to_string k)
  let told_of_json j = J.of_result (Hosted.Told.key_of_string (J.get_string j))

  let update_to_json (u : Hosted.update) =
    let op = Hosted.update_name u in
    J.obj
      J.(
        ("op" @: string op)
        ::
        (match u with
        | Set_work { expected; next } -> [ "expected" @: work_to_json expected; "next" @: work_to_json next ]
        | Turn { expected } -> [ opt "expected" int expected ]
        | Occupants { turn; occupants } -> [ "turn" @: int turn; "occupants" @: list id (Id.Set.elements occupants) ]
        | Compared { turn } | Collecting { turn } | Resetting { turn } | Collected { turn } | Not_collected { turn } -> [ "turn" @: int turn ]
        | Add_told k | Remove_told k -> [ "key" @: told_to_json k ]
        | Set_session s -> [ opt "session" string (Option.map (fun (l : Hosted.line) -> (l :> string)) s) ]
        | Set_pin { expected; next } -> [ opt "expected" id expected; opt "pin" id next ]
        | Set_verdict (r, v) ->
            [ "round" @: int (r :> int); "verdict" @: string (Hosted.pr_verdict_to_string v) ]))

  let update_of_json j : Hosted.update =
    let open J in
    let args =
      match opt_field "op" get_string j with
      | Some "set_work" -> [ "expected"; "next" ]
      | Some "turn" -> [ "expected" ]
      | Some "occupants" -> [ "turn"; "occupants" ]
      | Some ("compared" | "collecting" | "resetting" | "collected" | "not_collected") -> [ "turn" ]
      | Some ("add_told" | "remove_told") -> [ "key" ]
      | Some "set_session" -> [ "session" ]
      | Some "set_pin" -> [ "expected"; "pin" ]
      | Some "set_verdict" -> [ "round"; "verdict" ]
      | _ -> []
    in
    only "update" ("op" :: args) j;
    match req "op" get_string j with
    | "set_work" -> Set_work { expected = req "expected" work_of_json j; next = req "next" work_of_json j }
    | "turn" -> Turn { expected = opt_field "expected" get_int j }
    | "occupants" -> Occupants { turn = req "turn" get_int j; occupants = Id.Set.of_list (req "occupants" (get_list get_id) j) }
    | "compared" -> Compared { turn = req "turn" get_int j }
    | "collecting" -> Collecting { turn = req "turn" get_int j }
    | "resetting" -> Resetting { turn = req "turn" get_int j }
    | "collected" -> Collected { turn = req "turn" get_int j }
    | "not_collected" -> Not_collected { turn = req "turn" get_int j }
    | "add_told" -> Add_told (req "key" told_of_json j)
    | "remove_told" -> Remove_told (req "key" told_of_json j)
    | "set_session" ->
        Set_session (opt_field "session" (fun v -> of_result (Hosted.line_of_string (get_string v))) j)
    | "set_pin" -> Set_pin { expected = opt_field "expected" get_id j; next = opt_field "pin" get_id j }
    | "set_verdict" ->
        Set_verdict
          ( req "round" (fun v -> of_result (Hosted.round_of_int (get_int v))) j,
            req "verdict" (fun v -> of_result (Hosted.pr_verdict_of_string (get_string v))) j )
    | o -> fail "%S is not an update of the host's value" o

  let updates_to_json us = J.obj J.[ "updates" @: list update_to_json us ]
  let updates_of_json j = J.req "updates" (J.get_list update_of_json) j
end

(* ---------- Tasks ---------- *)

module Task_view = struct
  type readiness = Known of State.Readiness.t | Unknown of string

  let readiness_to_string = function Known r -> State.Readiness.to_string r | Unknown s -> s
  let readiness_of_string s = match State.Readiness.of_string s with Some r -> Known r | None -> Unknown s

  let is_ready = function
    | Some (Known State.Readiness.Ready) -> true
    | Some (Known (Blocked | Broken)) | Some (Unknown _) | None -> false

  type t = {
    task : Task.t;
    effective_status : Eff.t;
    readiness : readiness option;
        (** extensible: [Unknown], a newer server's, is never taken for
            ready (rgt4g15b) *)
    leaf : bool;
    prerequisites : (Id.t * string) list;  (** state is extensible *)
    children : Id.t list;
    dependents : Id.t list;
    etag : string;
  }

  let of_state st ~etag id =
    {
      task = State.get st id;
      effective_status = State.eff st id;
      readiness = Option.map (fun r -> Known r) (State.readiness st id);
      leaf = State.is_leaf st id;
      prerequisites = List.map (fun (p, s) -> (p, State.Prereq.to_string s)) (State.prereqs st id);
      children = Id.Set.elements (State.children st id);
      dependents = Id.Set.elements (State.dependents st id);
      etag;
    }

  let link_to_json (l : Task.link) =
    J.obj J.[ "rel" @: string (Task.link_rel_to_string l.rel); "target" @: string l.target ]

  (* A response's link: a rel this client does not know is read as other
     (a newer server may add some). *)
  let link_of_json j =
    let rel =
      match Task.link_rel_of_string (J.req "rel" J.get_string j) with
      | Ok r -> r
      | Error _ -> Task.Other (* extensible *)
    in
    { Task.rel; target = J.req "target" J.get_string j }

  (* A request's link (7qc1qcd7): one of the rels, other included, as the
     task file reads them (a push takes no other); any other refused,
     never stored as other. *)
  let link_of_request j =
    let rel = J.req "rel" J.get_string j in
    match Task.link_rel_of_string rel with
    | Ok rel -> { Task.rel; target = J.req "target" J.get_string j }
    | Error _ ->
        raise
          (J.Error
             (Printf.sprintf "links: rel %S is none of %s" rel
                (String.concat ", " (List.map Task.link_rel_to_string Task.link_rels))))

  (* A task's open question, as the views and the bounded bundle give it. *)
  let waiting_to_json (w : Task.waiting) =
    J.(
      obj
        [
          "on" @: list handle (Handle.Set.elements w.on);
          "by" @: handle w.by;
          "since" @: timestamp w.since;
          "entry" @: string (Entry.Key.to_string w.entry);
          "turn" @: string (Task.turn_to_string w.turn);
          "waiting_for" @: list handle (Handle.Set.elements (Task.waiting_for w));
          (if w.choices = [] then None else "choices" @: list string w.choices);
        ])

  let waiting_of_json w =
    let open J in
    {
      Task.on = Handle.Set.of_list (list_field "on" get_handle w);
      by = req "by" get_handle w;
      since = req "since" get_timestamp w;
      entry = req "entry" (fun v -> of_result (Entry.Key.of_string (get_string v))) w;
      turn = Option.value ~default:Task.On (opt_field "turn" (fun v -> of_result (Task.turn_of_string (get_string v))) w);
      choices = list_field "choices" get_string w;
    }

  let to_json v =
    let t = v.task in
    J.obj
      J.
        [
          "id" @: id t.id;
          "title" @: string t.title;
          "description" @: string t.description;
          "owner" @: handle t.owner;
          opt "parent" id t.parent;
          "depends_on" @: ids t.depends_on;
          "status" @: string (Task.status_to_string (Task.status t));
          "effective_status" @: string (Eff.to_string v.effective_status);
          opt "readiness" (fun r -> string (readiness_to_string r)) v.readiness;
          "leaf" @: bool v.leaf;
          "prerequisites"
          @: list (fun (p, s) -> obj [ "id" @: id p; "state" @: string s ]) v.prerequisites;
          "children" @: list id v.children;
          "dependents" @: list id v.dependents;
          "priority" @: string (Task.priority_to_string t.priority);
          "labels" @: list string (Task.String_set.elements t.labels);
          opt "due" date t.due;
          "links" @: list link_to_json t.links;
          opt "acceptance" string t.acceptance;
          "watchers" @: list handle (Handle.Set.elements t.watchers);
          "fields" @: `Assoc (List.map (fun (k, v) -> (k, string v)) (Task.String_map.bindings (Task.Host.drop t.fields)));
          (* The agent host's state, apart from the user's fields (SPEC
             §10.4): keys without their "host." prefix. *)
          "host"
          @: `Assoc
               (List.map
                  (fun (k, v) -> (String.sub k (String.length Task.Host.prefix) (String.length k - String.length Task.Host.prefix), string v))
                  (Task.String_map.bindings (Task.Host.only t.fields)));
          (* The host's typed value (O14), read-only here: absent when
             empty. *)
          opt "hosted" Hosted_json.to_json (if Hosted.is_empty t.hosted then None else Some t.hosted);
          "created_at" @: timestamp t.created_at;
          "created_by" @: handle t.created_by;
          opt "closed_at" timestamp (Option.map (fun (c : Task.closure) -> c.at) (Task.closed t));
          opt "closed_by" handle (Option.map (fun (c : Task.closure) -> c.by) (Task.closed t));
          opt "close_reason" string (Task.close_reason t);
          opt "cancelled_via" id (Task.cancelled_via t);
          "forced_over" @: ids (Task.forced_over t);
          opt "waiting" waiting_to_json t.waiting;
          "reviewers" @: list handle (Handle.Set.elements t.reviewers);
          "verdicts"
          @: list
               (fun (x : Task.verdict) ->
                 obj [ "reviewer" @: handle x.reviewer; "approve" @: bool x.approve; "at" @: timestamp x.at ])
               t.verdicts;
          "round" @: int t.round;
          "etag" @: string v.etag;
        ]

  let eff_of_string = function
    | "todo" -> Eff.Todo
    | "in_progress" -> Eff.In_progress
    | "in_review" -> Eff.In_review
    | "done" -> Eff.Done
    | "cancelled" -> Eff.Cancelled
    | s -> J.fail "invalid effective status %S" s

  let of_json j =
    let open J in
    let enum k f = req k (fun v -> of_result (f (get_string v))) j in
    let closed =
      match (opt_field "closed_at" get_timestamp j, opt_field "closed_by" get_handle j) with
      | Some at, Some by -> Some { Task.at; by }
      | _ -> None
    in
    let fields =
      match member "fields" j with
      | None -> Task.String_map.empty
      | Some f ->
          List.fold_left
            (fun m (k, v) -> Task.String_map.add k (in_field k get_string v) m)
            Task.String_map.empty (assoc "fields" f)
    in
    let fields =
      match member "host" j with
      | None -> fields
      | Some h ->
          List.fold_left
            (fun m (k, v) -> Task.String_map.add (Task.Host.prefix ^ k) (in_field k get_string v) m)
            fields (assoc "host" h)
    in
    (* The flat fields into a state (fn442ta6); a server never sends one
       that makes none, which would be a decoding error, with the
       violations Validate gave it before the type. *)
    let id_ = req "id" get_id j in
    let state =
      match
        Task.state_of_flat ~status:(enum "status" Task.status_of_string) ~closed
          ~close_reason:(opt_field "close_reason" get_string j)
          ~cancelled_via:(opt_field "cancelled_via" get_id j)
          ~forced_over:(Id.Set.of_list (list_field "forced_over" get_id j))
      with
      | Ok s -> s
      | Error es ->
          fail "%s" (String.concat "; " (List.map (fun e -> Format.asprintf "%a" Invariants.pp_violation (Invariants.of_flat_error id_ e)) es))
    in
    let task =
      Task.make ~id:id_ ~title:(req "title" get_string j)
        ~description:(req "description" get_string j) ~owner:(req "owner" get_handle j)
        ?parent:(opt_field "parent" get_id j)
        ~depends_on:(Id.Set.of_list (list_field "depends_on" get_id j))
        ~state
        ~priority:(enum "priority" Task.priority_of_string)
        ~labels:(Task.String_set.of_list (list_field "labels" get_string j))
        ?due:(opt_field "due" get_date j)
        ~links:(list_field "links" link_of_json j)
        ?acceptance:(opt_field "acceptance" get_string j)
        ~watchers:(Handle.Set.of_list (list_field "watchers" get_handle j))
        ~fields ~created_at:(req "created_at" get_timestamp j)
        ~created_by:(req "created_by" get_handle j)
        ~reviewers:(Handle.Set.of_list (list_field "reviewers" get_handle j))
        ~verdicts:
          (list_field "verdicts"
             (fun x ->
               { Task.reviewer = req "reviewer" get_handle x; approve = req "approve" get_bool x; at = req "at" get_timestamp x })
             j)
        ~round:(default "round" get_int 0 j)
        ?waiting:
          (opt_field "waiting" waiting_of_json j)
        ?hosted:(opt_field "hosted" Hosted_json.of_json j)
        ()
    in
    {
      task;
      effective_status = req "effective_status" (fun v -> eff_of_string (get_string v)) j;
      readiness = Option.map readiness_of_string (opt_field "readiness" get_string j);
      leaf = default "leaf" get_bool true j;
      prerequisites =
        list_field "prerequisites"
          (fun p -> (req "id" get_id p, req "state" get_string p))
          j;
      children = list_field "children" get_id j;
      dependents = list_field "dependents" get_id j;
      etag = default "etag" get_string "" j;
    }
end

module Write_result = struct
  type t = { revision : string option; task : Task_view.t option }

  let to_json r =
    J.obj
      J.
        [
          "revision" @: (match r.revision with Some c -> string c | None -> `Null);
          "task" @: (match r.task with Some t -> Task_view.to_json t | None -> `Null);
        ]

  let of_json j =
    {
      revision = J.opt_field "revision" J.get_string j;
      task = J.opt_field "task" Task_view.of_json j;
    }
end

(* ---------- Errors ---------- *)

module Api_error = struct
  type t = { status : int; code : string; message : string; details : (string * J.t) list }

  let make ?(details = []) status code message = { status; code; message; details }

  let to_json e =
    J.obj
      J.
        [
          "error"
          @: obj
               [
                 "code" @: string e.code;
                 "message" @: string e.message;
                 "details" @: `Assoc e.details;
               ];
        ]

  let of_json ~status j =
    let e = J.req "error" Fun.id j in
    {
      status;
      code = J.req "code" J.get_string e;
      message = J.default "message" J.get_string "" e;
      details = (match J.member "details" e with Some d -> J.assoc "details" d | None -> []);
    }

  let bad_request ?field msg =
    make ~details:(match field with Some f -> [ ("field", J.string f) ] | None -> []) 400 "bad_request" msg

  let unauthenticated msg = make 401 "unauthenticated" msg

  let forbidden required =
    make ~details:[ ("required_role", J.string required) ] 403 "forbidden"
      ("this requires the " ^ required ^ " role")

  (* [what]: what was not found, for a client to act on (not the message,
     written for people): "task", "project", ... *)
  type missing = Project | Task | Other of string

  let missing_to_string = function Project -> "project" | Task -> "task" | Other s -> s
  let missing_of_string = function "project" -> Project | "task" -> Task | s -> Other s

  let not_found ?what msg =
    make ~details:(match what with Some w -> [ ("what", J.string (missing_to_string w)) ] | None -> []) 404 "not_found" msg

  (** What a 404 says was not found ([details.what]), if it says. *)
  let not_found_what (e : t) =
    if e.status <> 404 then None else match List.assoc_opt "what" e.details with Some (`String w) -> Some (missing_of_string w) | _ -> None
end

(* ---------- Log ---------- *)

module Entry_json = struct
  let to_json (e : Entry.t) =
    J.obj
      J.
        [
          "author" @: handle e.author;
          "at" @: timestamp e.at;
          "kind" @: string (Entry.kind_to_string e.kind);
          "body" @: string e.body;
          (if e.choices = [] then None else "choices" @: list string e.choices);
          (if e.resolves then "resolves" @: bool true else None);
          (if e.via_host then "via_host" @: bool true else None);
        ]

  (* An entry with its key in its log (what the API returns): "key" beside
     the entry's fields. *)
  let logged_to_json (l : Entry.logged) =
    match to_json l.entry with `Assoc fields -> `Assoc (("key", `String (Entry.Key.to_string l.key)) :: fields) | j -> j

  let of_json j : Entry.t =
    Entry.stored
      ~via_host:(Option.value ~default:false (J.opt_field "via_host" J.get_bool j))
      ~author:(J.req "author" J.get_handle j) ~at:(J.req "at" J.get_timestamp j)
      ~kind:(J.req "kind" (fun v -> J.of_result (Entry.kind_of_string (J.get_string v))) j)
      ~choices:(J.list_field "choices" J.get_string j)
      ~resolves:(Option.value ~default:false (J.opt_field "resolves" J.get_bool j))
      (J.req "body" J.get_string j)

  let logged_of_json j : Entry.logged =
    { key = J.req "key" (fun v -> J.of_result (Entry.Key.of_string (J.get_string v))) j; entry = of_json j }
end

module Timeline = struct
  type revision = {
    revision : string;
    at : Timestamp.t;
    actor : string;  (** commit author; not necessarily a handle *)
    op : string option;
    summary : string;
    reason : string option;
  }

  type item = Entry of Entry.t | Revision of revision

  let at = function Entry e -> e.at | Revision r -> r.at

  let to_json = function
    | Entry e -> J.obj J.[ "type" @: string "entry"; "entry" @: Entry_json.to_json e ]
    | Revision r ->
        J.obj
          J.
            [
              "type" @: string "revision";
              "revision" @: string r.revision;
              "at" @: timestamp r.at;
              "actor" @: string r.actor;
              opt "op" string r.op;
              "summary" @: string r.summary;
              opt "reason" string r.reason;
            ]

  let of_json j =
    match J.req "type" J.get_string j with
    | "entry" -> Some (Entry (J.req "entry" Entry_json.of_json j))
    | "revision" ->
        Some
          (Revision
             {
               revision = J.req "revision" J.get_string j;
               at = J.req "at" J.get_timestamp j;
               actor = J.req "actor" J.get_string j;
               op = J.opt_field "op" J.get_string j;
               summary = J.req "summary" J.get_string j;
               reason = J.opt_field "reason" J.get_string j;
             })
    | _ -> None (* extensible *)

  let list_of_json j = List.filter_map Fun.id (J.get_list of_json j)
end

(* ---------- Notifications ---------- *)

module Notification = struct
  (** Its event's kind: one this version knows, or a newer server's
      (extensible: kept, by name). *)
  type kind = Known of Event.Name.t | Unknown of string

  let kind_to_string = function Known n -> Event.Name.to_string n | Unknown s -> s
  let kind_of_string s = match Event.Name.of_string s with Some n -> Known n | None -> Unknown s

  type t = {
    id : string;  (** <commit>-<n> *)
    project : string;
    revision : string;
    at : Timestamp.t;
    kind : kind;
    message : string;
    fields : (string * string) list;  (** kind-specific: task, prereq, ... *)
  }

  let target_string = function Entry.Project -> "project" | Entry.Task id -> Id.to_string id

  let entry n = Option.bind (List.assoc_opt "entry" n.fields) (fun s -> Result.to_option (Entry.Key.of_string s))

  let of_event ~project ~revision ~at ~index (e : Event.t) =
    let s = Id.to_string and hs = Handle.to_string in
    let entry k = ("entry", Entry.Key.to_string k) in
    let fields =
      match e.kind with
      | Prereq_done { prereq; dependent }
      | Prereq_cancelled { prereq; dependent }
      | Prereq_reopened { prereq; dependent } ->
          [ ("task", s dependent); ("dependent", s dependent); ("prereq", s prereq) ]
      | Task_ready id -> [ ("task", s id) ]
      | Task_done { task; owner } -> [ ("task", s task); ("owner", hs owner) ]
      | Task_cancelled { task; via } -> ("task", s task) :: Option.to_list (Option.map (fun v -> ("via", s v)) via)
      | Task_edited { task; fields } -> [ ("task", s task); ("fields", String.concat "," fields) ]
      | Replied { task; by; entry = k } ->
          (("task", s task) :: Option.to_list (Option.map (fun h -> ("author", hs h)) by)) @ Option.to_list (Option.map entry k)
      | Closed { task; by; choice; entry = k } ->
          (("task", s task) :: Option.to_list (Option.map (fun h -> ("author", hs h)) by))
          @ Option.to_list (Option.map (fun c -> ("choice", c)) choice)
          @ Option.to_list (Option.map entry k)
      | Owner_changed { task; previous; owner } ->
          [ ("task", s task); ("owner", hs owner) ]
          @ Option.to_list (Option.map (fun p -> ("previous", hs p)) previous)
      | Message_posted { target; author; entry = k } | Mentioned { target; author; entry = k } ->
          (match target with Entry.Task id -> [ ("task", s id) ] | Entry.Project -> [])
          @ [ ("target", target_string target); ("author", hs author); entry k ]
      | Asked { task; author; entry = k } -> [ ("task", s task); ("author", hs author); entry k ]
      | Review_requested { task; round } -> [ ("task", s task); ("round", string_of_int round) ]
      | Review_task_changed { task; fields } -> [ ("task", s task); ("fields", String.concat "," fields) ]
    in
    {
      id = Printf.sprintf "%s-%d" revision index;
      project;
      revision;
      at;
      kind = Known (Event.name_of_kind e.kind);
      message = Format.asprintf "%a" Event.pp_kind e.kind;
      fields;
    }

  let to_json n =
    J.obj
      (J.
         [
           "id" @: string n.id;
           "project" @: string n.project;
           "revision" @: string n.revision;
           "at" @: timestamp n.at;
           "kind" @: string (kind_to_string n.kind);
           "message" @: string n.message;
         ]
      @ List.map (fun (k, v) -> J.(k @: string v)) n.fields)

  let known = [ "id"; "project"; "revision"; "at"; "kind"; "message" ]

  let of_json j =
    {
      id = J.req "id" J.get_string j;
      project = J.req "project" J.get_string j;
      revision = J.req "revision" J.get_string j;
      at = J.req "at" J.get_timestamp j;
      kind = kind_of_string (J.req "kind" J.get_string j);
      message = J.default "message" J.get_string "" j;
      fields =
        List.filter_map
          (fun (k, v) ->
            match v with `String s when not (List.mem k known) -> Some (k, s) | _ -> None)
          (J.assoc "notification" j);
    }
end

(* ---------- Live updates (GET /api/v1/events, SPEC §6.3) ---------- *)

module Live = struct
  let keepalive = 15.0

  type head = { project : string; revision : string }

  type revision = {
    project : string;
    revision : string;  (** the new head *)
    actor : Handle.t option;  (** commit author, when it is a handle *)
    op : string option;
        (** the server's operation (["host"]: an agent host's own writes,
            O14), absent for a push; a host skips its own principal's
            ["host"] revisions *)
    tasks : Id.t list;  (** tasks whose files (task.md, entries, artifacts) changed, sorted *)
    project_changed : bool;  (** coalesce.toml or the project log changed *)
  }

  (** One event of the stream; the SSE event name is in parentheses.
      Event names are extensible: [Unknown] keeps the others verbatim. *)
  type t =
    | Hello of head list  (** (hello) first event: the heads of the projects in scope *)
    | Revision of revision  (** (revision) a new revision of a project *)
    | Notification of Notification.t  (** (notification) unread, or newly delivered *)
    | Unknown of Sse.event

  let head_to_json (h : head) = J.obj J.[ "project" @: string h.project; "revision" @: string h.revision ]

  let head_of_json j : head =
    { project = J.req "project" J.get_string j; revision = J.req "revision" J.get_string j }

  let revision_to_json r =
    J.obj
      J.
        [
          "project" @: string r.project;
          "revision" @: string r.revision;
          opt "actor" handle r.actor;
          opt "op" string r.op;
          "tasks" @: list id r.tasks;
          "project_changed" @: bool r.project_changed;
        ]

  let revision_of_json j =
    {
      project = J.req "project" J.get_string j;
      revision = J.req "revision" J.get_string j;
      actor = J.opt_field "actor" J.get_handle j;
      op = J.opt_field "op" J.get_string j;
      tasks = J.list_field "tasks" J.get_id j;
      project_changed = J.default "project_changed" J.get_bool false j;
    }

  let to_sse = function
    | Hello heads ->
        { Sse.event = "hello"; data = J.to_string (J.obj J.[ "projects" @: list head_to_json heads ]) }
    | Revision r -> { event = "revision"; data = J.to_string (revision_to_json r) }
    | Notification n -> { event = "notification"; data = J.to_string (Notification.to_json n) }
    | Unknown e -> e

  let of_sse (e : Sse.event) =
    match e.event with
    | "hello" -> J.decode (fun j -> Hello (J.list_field "projects" head_of_json j)) e.data
    | "revision" -> J.decode (fun j -> Revision (revision_of_json j)) e.data
    | "notification" -> J.decode (fun j -> Notification (Notification.of_json j)) e.data
    | _ -> Ok (Unknown e)
end

(* ---------- Principals, members, projects ---------- *)

module Principal = struct
  type kind = Human | Agent

  type t = {
    handle : Handle.t;
    kind : kind;
    display_name : string;
    sponsor : Handle.t option;
    disabled : bool;
    server_admin : bool;
    profile : string option;  (** an agent's profile (§9.2, Profiles): how it runs *)
    github : string option;
        (** its GitHub login (§9.2): whose reviews are whose, and whom to
            ask for one *)
  }

  let kind_to_string = function Human -> "human" | Agent -> "agent"

  (** GitHub's rule for logins: 1 to 39 letters, digits and single hyphens,
      not at either end. *)
  let check_github s =
    let n = String.length s in
    let ok_char = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' -> true | _ -> false in
    if n = 0 || n > 39 then Error "a GitHub login has 1 to 39 characters"
    else if not (String.for_all ok_char s) then Error "a GitHub login has only letters, digits and hyphens"
    else if s.[0] = '-' || s.[n - 1] = '-' then Error "a GitHub login neither starts nor ends with a hyphen"
    else
      let rec double i = i + 1 < n && ((s.[i] = '-' && s.[i + 1] = '-') || double (i + 1)) in
      if double 0 then Error "a GitHub login has no two hyphens in a row" else Ok s

  let kind_of_string = function
    | "human" -> Ok Human
    | "agent" -> Ok Agent
    | s -> Error (Printf.sprintf "invalid principal kind %S" s)

  let to_json p =
    J.obj
      J.
        [
          "handle" @: handle p.handle;
          "kind" @: string (kind_to_string p.kind);
          "display_name" @: string p.display_name;
          opt "sponsor" handle p.sponsor;
          "disabled" @: bool p.disabled;
          "server_admin" @: bool p.server_admin;
          opt "profile" string p.profile;
          opt "github" string p.github;
        ]

  let of_json j =
    {
      handle = J.req "handle" J.get_handle j;
      kind = J.req "kind" (fun v -> J.of_result (kind_of_string (J.get_string v))) j;
      display_name = J.default "display_name" J.get_string "" j;
      sponsor = J.opt_field "sponsor" J.get_handle j;
      disabled = J.default "disabled" J.get_bool false j;
      server_admin = J.default "server_admin" J.get_bool false j;
      profile = J.opt_field "profile" J.get_string j;
      github = J.opt_field "github" J.get_string j;
    }

  (** What disabling left in one project (SPEC §1.3), in the answer to the
      PATCH that disabled: open tasks still its own, the project skipped
      (left for later, and why), no enabled admin left there. *)
  type left = { project : string; kept_tasks : string list; skipped : string option; no_admin : bool }

  let left_of_json j =
    {
      project = J.req "project" J.get_string j;
      kept_tasks = J.list_field "kept_tasks" J.get_string j;
      skipped = J.opt_field "skipped" J.get_string j;
      no_admin = J.default "no_admin" J.get_bool false j;
    }

  let left_to_json l =
    J.obj
      J.
        [
          "project" @: string l.project;
          "kept_tasks" @: list string l.kept_tasks;
          opt "skipped" string l.skipped;
          "no_admin" @: bool l.no_admin;
        ]

  (** The principal, what disabling it left in each project, and the
      agents it sponsored, now without an enabled sponsor (a server admin
      can give them another). *)
  let disabled_of_json j =
    (of_json j, J.list_field "disabling" left_of_json j, J.list_field "agents_without_sponsor" J.get_handle j)

  let describe_unsponsored = function
    | [] -> None
    | l ->
        Some
          (Printf.sprintf "agents without an enabled sponsor: %s (a server admin can give them another)"
             (String.concat ", " (List.map Handle.to_string l)))

  let describe_left l =
    String.concat "; "
      (List.concat
         [
           (match l.kept_tasks with
           | [] -> []
           | ts -> [ Printf.sprintf "its open tasks %s stay its own: assign them" (String.concat ", " ts) ]);
           (match l.skipped with Some why -> [ "skipped (" ^ why ^ "): remove it from the project later" ] | None -> []);
           (if l.no_admin then [ "no enabled admin left" ] else []);
         ])
    |> Printf.sprintf "%s: %s" l.project
end

(** An agent profile (§9.2, Profiles): how an agent runs, set by server
    admins and named by agent principals; its host follows it. *)
module Profile = struct
  type runtime = Sandbox | Local

  (** The tool-call policy (§10.4): one type for profiles, the host's
      configuration and its answers. *)
  type policy = [ `Auto | `Ask | `Allow | `Deny ]

  type t = {
    name : string;
    runtime : runtime;  (** in a sandbox of a control plane, or a local process *)
    agent : string;  (** the agent kind in a sandbox (abscind's spec [agent]) *)
    image : string option;  (** the sandbox image; default: the control plane's *)
    command : string option;  (** a local agent's ACP command (runtime [Local]), run with /bin/sh -c *)
    permissions : policy;
    egress_allow : string list;  (** hosts its sandboxes may reach besides the model API ([host[:port]], [*.domain[:port]]) *)
    open_egress : bool;
        (** accept sandboxes whose egress is not an allow-list (the model API
            reachable with any credential); off by default *)
    model : string option;  (** the model its sessions run on; none (or "default"): the agent's own *)
  }

  let runtime_to_string = function Sandbox -> "sandbox" | Local -> "local"

  let runtime_of_string = function
    | "sandbox" -> Ok Sandbox
    | "local" -> Ok Local
    | s -> Error (Printf.sprintf "invalid runtime %S (sandbox or local)" s)

  let policies : (string * policy) list = [ ("auto", `Auto); ("ask", `Ask); ("allow", `Allow); ("deny", `Deny) ]
  let policy_to_string (p : policy) = fst (List.find (fun (_, q) -> q = p) policies)

  let policy_of_string s =
    match List.assoc_opt s policies with
    | Some p -> Ok p
    | None -> Error ("permissions: one of " ^ String.concat ", " (List.map fst policies))

  (* What a permission policy is (dcx2smsd, SPEC §10.4): said where one
     is chosen (the CLI's two --permissions, the profile editor), one
     text so that they cannot drift. *)
  let permissions_courtesy =
    "Permission questions are a courtesy, not a boundary: the agent's own software asks them, and an agent steered \
     into it can stop asking. What holds is the sandbox (its egress, its volumes); a local agent runs as the \
     host's user, with nothing but these questions in its way."

  let is_name s =
    String.length s >= 1 && String.length s <= 40
    && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) s

  (* An egress pattern as abscind takes it: a host name or [*.] a domain,
     and an optional port. Checked loosely here; the control plane checks
     it fully when a sandbox is created. *)
  let is_pattern s =
    s <> "" && String.length s <= 260
    && String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '*' | ':' -> true | _ -> false) s

  (* A one-line identifier-like value (csdm1w1t): the model, the image, the
     agent kind, which go into a JSON spec: no blank or control character,
     not starting with '-', at most 200 bytes. *)
  let is_identifier s = s <> "" && s.[0] <> '-' && String.length s <= 200 && String.for_all (fun c -> c > ' ' && c <> '\127') s

  let check p =
    if not (is_name p.name) then Error "name: 1 to 40 lowercase letters, digits and dashes"
    else if p.runtime = Local && Option.value p.command ~default:"" = "" then Error "a local runtime needs a command"
    else if
      match p.command with Some c -> String.contains c '\000' || String.contains c '\n' || String.contains c '\r' | None -> false
    then Error "command: one line (no NUL, no line break)"
    else if not (is_identifier p.agent) then Error "agent: an agent kind (no spaces, not starting with -, at most 200 characters)"
    else if match p.image with Some i -> not (is_identifier i) | None -> false then
      Error "image: an image name (no spaces, not starting with -, at most 200 characters)"
    else if match p.model with Some m -> not (is_identifier m) | None -> false then
      Error "model: a model name (no spaces, not starting with -, at most 200 characters)"
    else
      match List.find_opt (fun x -> not (is_pattern x)) p.egress_allow with
      | Some x -> Error ("egress_allow: not a host pattern: " ^ x)
      | None -> Ok p

  let make ~name ~runtime ~agent ?image ?command ~permissions ?(egress_allow = []) ?(open_egress = false) ?model () =
    check { name; runtime; agent; image; command; permissions; egress_allow; open_egress; model }

  let to_json p =
    J.obj
      J.
        [
          "name" @: string p.name;
          "runtime" @: string (runtime_to_string p.runtime);
          "agent" @: string p.agent;
          opt "image" string p.image;
          opt "command" string p.command;
          "permissions" @: string (policy_to_string p.permissions);
          "egress_allow" @: list string p.egress_allow;
          "open_egress" @: bool p.open_egress;
          opt "model" string p.model;
        ]

  (* Decoded through make: a profile that fails the check is an error. *)
  let of_json j =
    J.of_result
      (make ~name:(J.req "name" J.get_string j)
         ~runtime:(J.default "runtime" (fun v -> J.of_result (runtime_of_string (J.get_string v))) Sandbox j)
         ~agent:(J.default "agent" J.get_string "claude" j)
         ?image:(J.opt_field "image" J.get_string j)
         ?command:(J.opt_field "command" J.get_string j)
         ~permissions:(J.default "permissions" (fun v -> J.of_result (policy_of_string (J.get_string v))) `Auto j)
         ~egress_allow:(J.list_field "egress_allow" J.get_string j)
         ~open_egress:(J.default "open_egress" J.get_bool false j)
         ?model:(J.opt_field "model" J.get_string j)
         ())

  (* A listing's entry (csdm1w1t): a profile, or one stored before a rule
     it now breaks, with why: never handed to a host. *)
  type entry = { entry_name : string; profile : (t, string) result }

  let entry_to_json e =
    match e.profile with
    | Ok p -> to_json p
    | Error why -> J.obj J.[ "name" @: string e.entry_name; "invalid" @: string why ]

  let entry_of_json j =
    match J.member "invalid" j with
    | Some (`String why) -> { entry_name = J.req "name" J.get_string j; profile = Error why }
    | _ -> (
        match J.decode_json of_json j with
        | Ok p -> { entry_name = p.name; profile = Ok p }
        | Error why -> { entry_name = J.default "name" J.get_string "" j; profile = Error why })
end

(** A principal's presence (§9.2, "Leases and presence"): whether an agent
    host holds its lease, which one ([host], as the host describes itself),
    since when, and when it was last renewed. *)
(** What an agent host's control plane offers (§9.2, "Leases and
    presence"), as the host reports it with its lease: the agent kinds with
    their models, the default image and the images available. For the
    profile editor's lists. *)
module Offers = struct
  type model = { id : string; name : string }

  type agent = {
    name : string;
    models : model list option;  (** [None]: not known *)
    default_model : string option;
    models_source : string option;  (** "api" or "aliases" *)
    injectable : string list;  (** the credentials that give an allow-list sandbox *)
  }

  type t = { image : string option; images : string list; agents : agent list }

  let model_to_json m = J.obj J.[ "id" @: string m.id; "name" @: string m.name ]
  let model_of_json j = { id = J.req "id" J.get_string j; name = J.default "name" J.get_string (J.req "id" J.get_string j) j }

  let agent_to_json a =
    J.obj
      J.
        [
          "name" @: string a.name;
          opt "models" (list model_to_json) a.models;
          opt "default_model" string a.default_model;
          opt "models_source" string a.models_source;
          "injectable" @: list string a.injectable;
        ]

  let agent_of_json j =
    {
      name = J.req "name" J.get_string j;
      models = J.opt_field "models" (J.get_list model_of_json) j;
      default_model = J.opt_field "default_model" J.get_string j;
      models_source = J.opt_field "models_source" J.get_string j;
      injectable = J.list_field "injectable" J.get_string j;
    }

  let to_json o = J.obj J.[ opt "image" string o.image; "images" @: list string o.images; "agents" @: list agent_to_json o.agents ]

  let of_json j =
    { image = J.opt_field "image" J.get_string j; images = J.list_field "images" J.get_string j; agents = J.list_field "agents" agent_of_json j }
end

module Presence = struct
  type t = {
    handle : Handle.t;
    online : bool;
    host : string;
    since : Timestamp.t;
    last_seen : Timestamp.t;
    offers : Offers.t option;  (** what its host's control plane offers, if reported *)
  }

  let to_json p =
    J.obj
      J.
        [
          "handle" @: handle p.handle;
          "online" @: bool p.online;
          "host" @: string p.host;
          "since" @: timestamp p.since;
          "last_seen" @: timestamp p.last_seen;
          opt "offers" Offers.to_json p.offers;
        ]

  let of_json j =
    {
      handle = J.req "handle" J.get_handle j;
      online = J.req "online" J.get_bool j;
      host = J.default "host" J.get_string "" j;
      since = J.req "since" J.get_timestamp j;
      last_seen = J.req "last_seen" J.get_timestamp j;
      offers = J.opt_field "offers" Offers.of_json j;
    }
end

(** A web session (§9.2, "Web sessions"): the body of POST and GET
    /api/v1/session. The session id itself travels only in the cookie. *)
module Session = struct
  type t = { principal : Principal.t; page_token : string option; expires_at : Timestamp.t }

  let to_json s =
    J.obj
      J.
        [
          "principal" @: Principal.to_json s.principal;
          opt "page_token" string s.page_token;
          "expires_at" @: timestamp s.expires_at;
        ]

  let of_json j =
    {
      principal = J.req "principal" Principal.of_json j;
      page_token = J.opt_field "page_token" J.get_string j;
      expires_at = J.req "expires_at" J.get_timestamp j;
    }
end

module Member = struct
  type t = { handle : Handle.t; role : Role.t }

  let to_json m = J.obj J.[ "handle" @: handle m.handle; "role" @: Role.to_json m.role ]
  let of_json j = { handle = J.req "handle" J.get_handle j; role = J.req "role" Role.of_json j }
  let works ~role ~disabled = (not disabled) && Role.at_least role ~required:Role.Member
  let may_take_tasks ~leaving h ~role ~disabled = (not (Handle.equal h leaving)) && works ~role ~disabled
end

module Project_info = struct
  (** The project's code repository (SPEC §7). [kind]: "git". *)
  type repository = { kind : string; url : string; branch : string }

  type t = {
    id : string;
    name : string;
    role : Role.t;
    revision : string option;
    problems : string list;
    warnings : string list;  (** W1–W3 (SPEC §3.6): allowed, said *)
    repository : repository option;
    reviewers : Handle.t list;  (** asked to review every pull request (SPEC §10.4) *)
    max_artifacts : int;  (** artifacts a task (or the project) may have at most (ydc9why4) *)
  }

  let repository_to_json r = J.obj J.[ "kind" @: string r.kind; "url" @: string r.url; "branch" @: string r.branch ]

  let repository_of_json j =
    { kind = J.req "kind" J.get_string j; url = J.req "url" J.get_string j; branch = J.req "branch" J.get_string j }

  let to_json p =
    J.obj
      J.
        [
          "id" @: string p.id;
          "name" @: string p.name;
          "role" @: Role.to_json p.role;
          opt "revision" string p.revision;
          "problems" @: list string p.problems;
          "warnings" @: list string p.warnings;
          opt "repository" repository_to_json p.repository;
          "reviewers" @: list handle p.reviewers;
          "max_artifacts" @: int p.max_artifacts;
        ]

  let of_json j =
    {
      id = J.req "id" J.get_string j;
      name = J.req "name" J.get_string j;
      role = J.req "role" Role.of_json j;
      revision = J.opt_field "revision" J.get_string j;
      problems = J.list_field "problems" J.get_string j;
      warnings = J.list_field "warnings" J.get_string j;
      repository = J.opt_field "repository" repository_of_json j;
      reviewers = J.list_field "reviewers" J.get_handle j;
      max_artifacts = J.default "max_artifacts" J.get_int 1000 j;
    }
end

module Token_info = struct
  type t = {
    id : string;
    name : string;
    created_at : Timestamp.t;
    expires_at : Timestamp.t option;
    issued_by : Handle.t option;  (** who created it (a token from before: unknown) *)
    projects : string list option;  (** restricted to these projects (wq8n4gkc); absent: every one *)
    role_cap : Role.t option;  (** its role in a project at most *)
  }

  let to_json t =
    J.obj
      J.
        [
          "id" @: string t.id;
          "name" @: string t.name;
          "created_at" @: timestamp t.created_at;
          opt "expires_at" timestamp t.expires_at;
          opt "issued_by" handle t.issued_by;
          opt "projects" (list string) t.projects;
          opt "role_cap" Role.to_json t.role_cap;
        ]

  let of_json j =
    {
      id = J.req "id" J.get_string j;
      name = J.default "name" J.get_string "" j;
      created_at = J.req "created_at" J.get_timestamp j;
      expires_at = J.opt_field "expires_at" J.get_timestamp j;
      issued_by = J.opt_field "issued_by" J.get_handle j;
      projects = J.opt_field "projects" (J.get_list J.get_string) j;
      role_cap = J.opt_field "role_cap" Role.of_json j;
    }

  (* Its restriction, said (wq8n4gkc): where tokens are listed (the CLI,
     the web), so that a restricted and an unrestricted token never look
     alike. [None]: unrestricted. *)
  let restriction t =
    match (t.projects, t.role_cap) with
    | None, None -> None
    | ps, cap ->
        Some
          ("restricted to "
          ^ (match ps with Some l -> "projects " ^ String.concat ", " l | None -> "every project")
          ^ match cap with Some r -> ", at most " ^ Role.to_string r | None -> "")
end

(* ---------- Context bundle (§5.3) ---------- *)

module Context = struct
  type t = {
    task : Task_view.t;
    ancestors : Task_view.t list;
        (** root first; with [bounded], the nearest ones only, by title
            beyond the [ancestors_described] nearest (description empty) *)
    ancestors_total : int;  (** j8kjmqq1: how many there are *)
    ancestors_described : int;  (** the nearest ones given with their description *)
    prerequisites : Task_view.t list;
        (** with [bounded], each list: its first ones, by title (description
            and acceptance empty); [*_total]: how many there are *)
    prerequisites_total : int;
    dependents : Task_view.t list;
    dependents_total : int;
    children : Task_view.t list;
    children_total : int;
    timeline : Timeline.item list;
    timeline_total : int;  (** items in the whole timeline (j8kjmqq1) *)
    timeline_earlier : string option;
        (** when items come before those given: the cursor to ask for the
            page before them ([before]) *)
    timeline_pinned : Timeline.item list;
        (** with [pinned]: the latest handoff, the latest decision and the
            open question's entry, when older than the page *)
    artifacts : (string * string option) list;  (** path, inlined content *)
    artifacts_total : int;  (** with [bounded], the first ones only are given *)
  }

  let to_json c =
    let views = J.list Task_view.to_json in
    J.obj
      J.
        [
          "task" @: Task_view.to_json c.task;
          "ancestors" @: views c.ancestors;
          "ancestors_total" @: int c.ancestors_total;
          "ancestors_described" @: int c.ancestors_described;
          "prerequisites" @: views c.prerequisites;
          "prerequisites_total" @: int c.prerequisites_total;
          "dependents" @: views c.dependents;
          "dependents_total" @: int c.dependents_total;
          "children" @: views c.children;
          "children_total" @: int c.children_total;
          "timeline" @: list Timeline.to_json c.timeline;
          "timeline_total" @: int c.timeline_total;
          opt "timeline_earlier" string c.timeline_earlier;
          nonempty "timeline_pinned" Timeline.to_json c.timeline_pinned;
          "artifacts"
          @: list (fun (path, content) -> obj [ "path" @: string path; opt "content" string content ]) c.artifacts;
          "artifacts_total" @: int c.artifacts_total;
        ]

  let of_json j =
    let views k = J.list_field k Task_view.of_json j in
    (* A server from before the totals: what it gave is all there is. *)
    let total k l = J.default k J.get_int (List.length l) j in
    let ancestors = views "ancestors" and prerequisites = views "prerequisites" in
    let dependents = views "dependents" and children = views "children" in
    let artifacts =
      J.list_field "artifacts" (fun a -> (J.req "path" J.get_string a, J.opt_field "content" J.get_string a)) j
    in
    {
      task = J.req "task" Task_view.of_json j;
      ancestors;
      ancestors_total = total "ancestors_total" ancestors;
      ancestors_described = total "ancestors_described" ancestors;
      prerequisites;
      prerequisites_total = total "prerequisites_total" prerequisites;
      dependents;
      dependents_total = total "dependents_total" dependents;
      children;
      children_total = total "children_total" children;
      timeline = (match J.member "timeline" j with Some t -> Timeline.list_of_json t | None -> []);
      timeline_total =
        J.default "timeline_total" J.get_int
          (match J.member "timeline" j with Some (`List l) -> List.length l | _ -> 0)
          j;
      timeline_earlier = J.opt_field "timeline_earlier" J.get_string j;
      timeline_pinned = (match J.member "timeline_pinned" j with Some t -> Timeline.list_of_json t | None -> []);
      artifacts;
      artifacts_total = total "artifacts_total" artifacts;
    }
end

(* The agents' bundle (SPEC §5.3, [bounded=true]; vebfwbj9): narrow
   types, holding what the tools show and nothing else, so that what it
   leaves out is absent, never an empty value read as "none". *)
module Bundle = struct
  type line = {
    id : Id.t;
    title : string;
    owner : Handle.t;
    effective_status : Eff.t;
    readiness : Task_view.readiness option;
    leaf : bool;
    priority : Task.priority;
  }

  type task = { line : line; description : string; acceptance : string option; waiting : Task.waiting option }
  type ancestor = { of_ : line; description_ : string option  (** given for the nearest ones *) }

  type t = {
    task : task;
    ancestors : ancestor list;  (** root first: the nearest ones *)
    ancestors_total : int;
    prerequisites : line list;
    prerequisites_total : int;
    dependents : line list;
    dependents_total : int;
    children : line list;
    children_total : int;
    timeline : Timeline.item list;
    timeline_total : int;
    timeline_earlier : string option;
    timeline_pinned : Timeline.item list;
    artifacts : (string * string option) list;
    artifacts_total : int;
  }

  let line_of_view (v : Task_view.t) =
    {
      id = v.task.id;
      title = v.task.title;
      owner = v.task.owner;
      effective_status = v.effective_status;
      readiness = v.readiness;
      leaf = v.leaf;
      priority = v.task.priority;
    }

  let task_of_view (v : Task_view.t) = { line = line_of_view v; description = v.task.description; acceptance = v.task.acceptance; waiting = v.task.waiting }

  let line_fields l =
    J.
      [
        "id" @: id l.id;
        "title" @: string l.title;
        "owner" @: handle l.owner;
        "effective_status" @: string (Eff.to_string l.effective_status);
        opt "readiness" (fun r -> string (Task_view.readiness_to_string r)) l.readiness;
        "leaf" @: bool l.leaf;
        "priority" @: string (Task.priority_to_string l.priority);
      ]

  let line_to_json l = J.obj (line_fields l)

  let line_of_json j =
    let open J in
    {
      id = req "id" get_id j;
      title = req "title" get_string j;
      owner = req "owner" get_handle j;
      effective_status = req "effective_status" (fun v -> Task_view.eff_of_string (get_string v)) j;
      readiness = Option.map Task_view.readiness_of_string (opt_field "readiness" get_string j);
      leaf = default "leaf" get_bool true j;
      priority = req "priority" (fun v -> of_result (Task.priority_of_string (get_string v))) j;
    }

  let to_json b =
    let lines = J.list line_to_json in
    J.obj
      J.
        [
          "task"
          @: obj
               (line_fields b.task.line
               @ [
                   "description" @: string b.task.description;
                   opt "acceptance" string b.task.acceptance;
                   opt "waiting" Task_view.waiting_to_json b.task.waiting;
                 ]);
          "ancestors" @: list (fun a -> obj (line_fields a.of_ @ [ opt "description" string a.description_ ])) b.ancestors;
          "ancestors_total" @: int b.ancestors_total;
          "prerequisites" @: lines b.prerequisites;
          "prerequisites_total" @: int b.prerequisites_total;
          "dependents" @: lines b.dependents;
          "dependents_total" @: int b.dependents_total;
          "children" @: lines b.children;
          "children_total" @: int b.children_total;
          "timeline" @: list Timeline.to_json b.timeline;
          "timeline_total" @: int b.timeline_total;
          opt "timeline_earlier" string b.timeline_earlier;
          nonempty "timeline_pinned" Timeline.to_json b.timeline_pinned;
          "artifacts" @: list (fun (path, content) -> obj [ "path" @: string path; opt "content" string content ]) b.artifacts;
          "artifacts_total" @: int b.artifacts_total;
        ]

  let of_json j =
    let open J in
    let lines k = list_field k line_of_json j in
    let t = req "task" (fun t -> t) j in
    {
      task =
        {
          line = line_of_json t;
          description = req "description" get_string t;
          acceptance = opt_field "acceptance" get_string t;
          waiting = opt_field "waiting" Task_view.waiting_of_json t;
        };
      ancestors = list_field "ancestors" (fun a -> { of_ = line_of_json a; description_ = opt_field "description" get_string a }) j;
      ancestors_total = req "ancestors_total" get_int j;
      prerequisites = lines "prerequisites";
      prerequisites_total = req "prerequisites_total" get_int j;
      dependents = lines "dependents";
      dependents_total = req "dependents_total" get_int j;
      children = lines "children";
      children_total = req "children_total" get_int j;
      timeline = (match member "timeline" j with Some t -> Timeline.list_of_json t | None -> []);
      timeline_total = req "timeline_total" get_int j;
      timeline_earlier = opt_field "timeline_earlier" get_string j;
      timeline_pinned = (match member "timeline_pinned" j with Some t -> Timeline.list_of_json t | None -> []);
      artifacts = list_field "artifacts" (fun a -> (req "path" get_string a, opt_field "content" get_string a)) j;
      artifacts_total = req "artifacts_total" get_int j;
    }
end

(* ---------- Request bodies ---------- *)

module Request = struct
  (* POST /tasks: O1. The id is chosen by the server. *)
  let create_to_json (c : Op.create) =
    J.obj
      J.
        [
          "title" @: string c.title;
          "description" @: string c.description;
          opt "owner" handle c.owner;
          opt "parent" id c.parent;
          nonempty "depends_on" id (Id.Set.elements c.depends_on);
          opt "priority" (fun p -> string (Task.priority_to_string p)) c.priority;
          nonempty "labels" string (Task.String_set.elements c.labels);
          opt "due" date c.due;
          nonempty "links" Task_view.link_to_json c.links;
          opt "acceptance" string c.acceptance;
          nonempty "watchers" handle (Handle.Set.elements c.watchers);
          opt "reviewers" (fun r -> list handle (Handle.Set.elements r)) c.reviewers;
          (if Task.String_map.is_empty c.fields then None
           else "fields" @: `Assoc (List.map (fun (k, v) -> (k, string v)) (Task.String_map.bindings c.fields)));
        ]

  let priority j = J.of_result (Task.priority_of_string (J.get_string j))

  let create_of_json j : Op.create =
    let open J in
    Op.create ~title:(req "title" get_string j) ~description:(req "description" get_string j)
      ?owner:(opt_field "owner" get_handle j) ?parent:(opt_field "parent" get_id j)
      ~depends_on:(Id.Set.of_list (list_field "depends_on" get_id j))
      ?priority:(opt_field "priority" priority j)
      ~labels:(Task.String_set.of_list (list_field "labels" get_string j))
      ?due:(opt_field "due" get_date j)
      ~links:(list_field "links" Task_view.link_of_request j)
      ?acceptance:(opt_field "acceptance" get_string j)
      ~watchers:(Handle.Set.of_list (list_field "watchers" get_handle j))
      ?reviewers:(Option.map Handle.Set.of_list (opt_field "reviewers" (get_list get_handle) j))
      ~fields:
        (match member "fields" j with
        | None -> Task.String_map.empty
        | Some f ->
            List.fold_left
              (fun m (k, v) -> Task.String_map.add k (in_field k get_string v) m)
              Task.String_map.empty (assoc "fields" f))
      ()

  (* PATCH /tasks/{id}: O2. *)
  let patch_to_json (p : Op.patch) =
    J.obj
      (J.
         [
           opt "title" string p.title;
           opt "description" string p.description;
           opt "priority" (fun p -> string (Task.priority_to_string p)) p.priority;
           opt "labels" (fun l -> list string (Task.String_set.elements l)) p.labels;
           opt "due" (function None -> `Null | Some d -> date d) p.due;
           opt "links" (list Task_view.link_to_json) p.links;
           opt "acceptance" (function None -> `Null | Some a -> string a) p.acceptance;
           opt "watchers" (fun w -> list handle (Handle.Set.elements w)) p.watchers;
           opt "reviewers" (fun w -> list handle (Handle.Set.elements w)) p.reviewers;
         ]
      @ [
          (match (p.set_fields, p.unset_fields) with
          | [], [] -> None
          | set, unset ->
              Some
                ( "fields",
                  `Assoc
                    (List.map (fun (k, v) -> (k, J.string v)) set
                    @ List.map (fun k -> (k, `Null)) unset) ));
        ])

  let patch_of_json j : Op.patch =
    let open J in
    let nullable k f =
      match presence k j with `Absent -> None | `Null -> Some None | `Value v -> Some (Some (in_field k f v))
    in
    let set_fields, unset_fields =
      match member "fields" j with
      | None -> ([], [])
      | Some f ->
          List.fold_left
            (fun (set, unset) (k, v) ->
              match v with
              | `Null -> (set, k :: unset)
              | v -> ((k, in_field k get_string v) :: set, unset))
            ([], []) (assoc "fields" f)
          |> fun (s, u) -> (List.rev s, List.rev u)
    in
    {
      title = opt_field "title" get_string j;
      description = opt_field "description" get_string j;
      priority = opt_field "priority" priority j;
      labels = Option.map Task.String_set.of_list (opt_field "labels" (get_list get_string) j);
      due = nullable "due" get_date;
      links = opt_field "links" (get_list Task_view.link_of_request) j;
      acceptance = nullable "acceptance" get_string;
      watchers = Option.map Handle.Set.of_list (opt_field "watchers" (get_list get_handle) j);
      set_fields;
      unset_fields;
      reviewers = Option.map Handle.Set.of_list (opt_field "reviewers" (get_list get_handle) j);
    }
end
