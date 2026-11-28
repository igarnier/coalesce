(* tasks/<xx>/<id>/task.md (SPEC §7). The id is not stored in the file: it
   is the name of the task's directory. *)

open Coalesce_core

let print (t : Task.t) =
  let open Toml_out in
  let b = create () in
  let ids s = List.map Id.to_string (Id.Set.elements s) in
  str b "title" t.title;
  str b "owner" (Handle.to_string t.owner);
  str_opt b "parent" (Option.map Id.to_string t.parent);
  str_list b "depends_on" (ids t.depends_on);
  str b "status" (Task.status_to_string (Task.status t));
  str b "priority" (Task.priority_to_string t.priority);
  str_list b "labels" (Task.String_set.elements t.labels);
  Option.iter (fun d -> raw b "due" (Date.to_string d)) t.due;
  str_opt b "acceptance" t.acceptance;
  str_list b "watchers" (List.map Handle.to_string (Handle.Set.elements t.watchers));
  str_list b "reviewers" (List.map Handle.to_string (Handle.Set.elements t.reviewers));
  if t.round > 0 then raw b "round" (string_of_int t.round);
  raw b "created_at" (Timestamp.to_string t.created_at);
  str b "created_by" (Handle.to_string t.created_by);
  Option.iter
    (fun (c : Task.closure) ->
      raw b "closed_at" (Timestamp.to_string c.at);
      str b "closed_by" (Handle.to_string c.by))
    (Task.closed t);
  str_opt b "close_reason" (Task.close_reason t);
  str_opt b "cancelled_via" (Option.map Id.to_string (Task.cancelled_via t));
  str_list b "forced_over" (ids (Task.forced_over t));
  Option.iter
    (fun (w : Task.waiting) ->
      str_list b "waiting_on" (List.map Handle.to_string (Handle.Set.elements w.on));
      str b "waiting_by" (Handle.to_string w.by);
      raw b "waiting_since" (Timestamp.to_string w.since);
      str b "waiting_entry" (Entry.Key.to_string w.entry);
      if w.turn <> Task.On then str b "waiting_turn" (Task.turn_to_string w.turn);
      str_list b "waiting_choices" w.choices)
    t.waiting;
  List.iter
    (fun (l : Task.link) ->
      array_section b "links";
      str b "rel" (Task.link_rel_to_string l.rel);
      str b "target" l.target)
    t.links;
  List.iter
    (fun (v : Task.verdict) ->
      array_section b "verdicts";
      str b "reviewer" (Handle.to_string v.reviewer);
      raw b "approve" (if v.approve then "true" else "false");
      raw b "at" (Timestamp.to_string v.at))
    t.verdicts;
  if not (Task.String_map.is_empty t.fields) then begin
    section b "fields";
    Task.String_map.iter (fun k v -> str b k v) t.fields
  end;
  if not (Hosted.is_empty t.hosted) then begin
    let f = Hosted.to_flat t.hosted in
    let int k = Option.iter (fun n -> raw b k (string_of_int n)) in
    section b "hosted";
    str b "work" f.f_work;
    str_opt b "head" f.f_head;
    int "round" f.f_round;
    Option.iter (fun s -> raw b "since" (Timestamp.to_string s)) f.f_since;
    str_opt b "refusal" f.f_refusal;
    str_opt b "refusal_text" f.f_refusal_text;
    str_opt b "given_up_by" (Option.map Handle.to_string f.f_given_up_by);
    int "turn" f.f_turn;
    int "compared" f.f_compared;
    if f.f_collecting then raw b "collecting" "true";
    if f.f_resetting then raw b "resetting" "true";
    (* Absent: never recorded; [] recorded empty (kept apart). *)
    (match Option.map (List.map Id.to_string) f.f_occupants with
    | None -> ()
    | Some [] -> raw b "occupants" "[]"
    | Some l -> str_list b "occupants" l);
    int "occupants_at" f.f_occupants_at;
    str_opt b "session" f.f_session;
    str_opt b "pin" (Option.map Id.to_string f.f_pin);
    str_list b "verdicts" f.f_verdicts;
    str_list b "told" f.f_told
  end;
  Front_matter.join ~toml:(contents b) ~body:t.description

(* Flat fields that make no state (fn442ta6): refused with the violations
   Validate gave them before the type. *)
exception Refused of Invariants.violation list

let decode ~resolve_waiting ~id toml body : Task.t =
  let open Toml_in in
  let t = table "task" (parse toml) in
  let enum k of_string = req t k (fun k v -> check k (of_string (string_value k v))) in
  let title = string t "title" in
  let owner = req t "owner" handle in
  let parent = opt t "parent" task_id in
  let depends_on = Id.Set.of_list (list t "depends_on" task_id) in
  let status = enum "status" Task.status_of_string in
  let priority =
    match find t "priority" with
    | None -> Task.default_priority
    | Some v -> check "priority" (Task.priority_of_string (string_value "priority" v))
  in
  let labels = Task.String_set.of_list (list t "labels" string_value) in
  let due = opt t "due" date in
  let acceptance = string_opt t "acceptance" in
  let watchers = Handle.Set.of_list (list t "watchers" handle) in
  let reviewers = Handle.Set.of_list (list t "reviewers" handle) in
  let round =
    Option.value ~default:0
      (opt t "round" (fun k -> function Otoml.TomlInteger n when n >= 0 -> n | _ -> fail "%s must be a natural number" k))
  in
  let created_at = req t "created_at" timestamp in
  let created_by = req t "created_by" handle in
  let closed =
    match (opt t "closed_at" timestamp, opt t "closed_by" handle) with
    | Some at, Some by -> Some { Task.at; by }
    | None, None -> None
    | _ -> fail "closed_at and closed_by must be given together"
  in
  let close_reason = string_opt t "close_reason" in
  let cancelled_via = opt t "cancelled_via" task_id in
  let forced_over = Id.Set.of_list (list t "forced_over" task_id) in
  let waiting =
    match (list t "waiting_on" handle, opt t "waiting_by" handle, opt t "waiting_since" timestamp) with
    | [], None, None -> None
    | (_ :: _ as on), Some by, Some since ->
        let turn =
          Option.value ~default:Task.On (opt t "waiting_turn" (fun k v -> check k (Task.turn_of_string (string_value k v))))
        in
        let given = opt t "waiting_entry" (fun k v -> check k (Entry.Key.of_string (string_value k v))) in
        let entry = match resolve_waiting ~by ~since given with Ok k -> k | Error e -> fail "waiting_entry: %s" e in
        Some { Task.on = Handle.Set.of_list on; by; since; entry; turn; choices = list t "waiting_choices" string_value }
    | _ -> fail "waiting_on (non-empty), waiting_by and waiting_since must be given together"
  in
  let links =
    List.map
      (fun kvs ->
        let l = table "links" kvs in
        let rel = req l "rel" (fun k v -> check k (Task.link_rel_of_string (string_value k v))) in
        let target = string l "target" in
        finish l;
        { Task.rel; target })
      (table_list t "links")
  in
  let verdicts =
    List.map
      (fun kvs ->
        let l = table "verdicts" kvs in
        let reviewer = req l "reviewer" handle in
        let approve = req l "approve" (fun k -> function Otoml.TomlBoolean b -> b | _ -> fail "%s must be a boolean" k) in
        let at = req l "at" timestamp in
        finish l;
        { Task.reviewer; approve; at })
      (table_list t "verdicts")
  in
  let fields =
    match find t "fields" with
    | None -> Task.String_map.empty
    | Some v ->
        List.fold_left
          (fun m (k, v) -> Task.String_map.add k (string_value ("fields." ^ k) v) m)
          Task.String_map.empty (sub_table "fields" v)
  in
  let hosted =
    match find t "hosted" with
    | None -> Hosted.empty
    | Some v ->
        let h = table "hosted" (sub_table "hosted" v) in
        let nat k = function Otoml.TomlInteger n when n >= 0 -> n | _ -> fail "hosted.%s must be a natural number" k in
        let f : Hosted.flat =
          {
            f_work = string h "work";
            f_head = string_opt h "head";
            f_round = opt h "round" nat;
            f_since = opt h "since" timestamp;
            f_refusal = string_opt h "refusal";
            f_refusal_text = string_opt h "refusal_text";
            f_given_up_by = opt h "given_up_by" handle;
            f_turn = opt h "turn" nat;
            f_compared = opt h "compared" nat;
            f_collecting = Option.value ~default:false (opt h "collecting" (fun k -> function Otoml.TomlBoolean b -> b | _ -> fail "hosted.%s must be a boolean" k));
            f_resetting = Option.value ~default:false (opt h "resetting" (fun k -> function Otoml.TomlBoolean b -> b | _ -> fail "hosted.%s must be a boolean" k));
            f_occupants =
              opt h "occupants" (fun k -> function
                | Otoml.TomlArray l -> List.map (task_id k) l
                | _ -> fail "hosted.%s must be an array" k);
            f_occupants_at = opt h "occupants_at" nat;
            f_session = string_opt h "session";
            f_pin = opt h "pin" task_id;
            f_verdicts = list h "verdicts" string_value;
            f_told = list h "told" string_value;
          }
        in
        finish h;
        (match Hosted.of_flat f with Ok v -> v | Error e -> fail "hosted: %s" e)
  in
  finish t;
  let state =
    match Task.state_of_flat ~status ~closed ~close_reason ~cancelled_via ~forced_over with
    | Ok s -> s
    | Error es -> raise (Refused (List.map (Invariants.of_flat_error id) es))
  in
  Task.make ~id ~title ~description:(Text.normalize_body body) ~owner ~created_at ~created_by
    ?parent ~depends_on ~state ~priority ~labels ?due ~links ?acceptance ~watchers ~fields
    ?waiting ~reviewers ~verdicts ~round ~hosted ()

(* By default a waiting must name its question's entry. *)
let named ~by:_ ~since:_ = function Some k -> Ok k | None -> Error "missing (the question's entry)"

type error = Syntax of string | Refused of Invariants.violation list

let error_to_string = function
  | Syntax e -> e
  | Refused vs -> String.concat "; " (List.map (Format.asprintf "%a" Invariants.pp_violation) vs)

let parse ?(resolve_waiting = named) ~id src =
  match Front_matter.split src with
  | Error e -> Error (Syntax e)
  | Ok (toml, body) -> (
      match decode ~resolve_waiting ~id toml body with
      | t -> Ok t
      | exception Toml_in.Error e -> Error (Syntax e)
      | exception Refused vs -> Error (Refused vs))
