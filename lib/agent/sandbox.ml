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

include Control_plane

(** The reviews [me] does now ({!Owed.reviews}): a verdict owed this round
    on a leaf whose round's work is pushed, or which no host will push. *)
let reviewing ~expects_push ~me (views : Task_view.t Id.Map.t) =
  Id.Map.fold (fun id v acc -> if Owed.reviews ~expects_push ~me v then id :: acc else acc) views []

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
  collect_volumes : bool;
      (** the agent host destroys the kept volumes it finds collectable;
          without it, it only reports them (xjqryv5a) *)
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

(* What the reconciler does with kept volumes (xjqryv5a). *)
type collect_mode = [ `Off | `Report | `On ]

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
  push : Push_expected.t;  (** whose rounds a host will push (refreshed each pass) *)
  mutable reviews : Id.Set.t;  (** the tasks it reviews now: their sandboxes are review ones *)
  mutable answers : Id.Set.t;  (** the tasks it answers on now: their sandboxes are answer ones *)
  ended : Task_view.t -> bool;
      (** a visit on that task given up by the host (Visits): no sandbox for
          it until something new is owed there. Asked only of tasks in
          [reviewing] or [answering]. *)
  collect_mode : collect_mode;
  collect_hold : float;  (** how long a reason must hold before it acts ([hold]) *)
      (** kept volumes: not looked at, reported (what would be destroyed,
          and why: the default in the host), or collected *)
  collecting : (string * reason, float) Hashtbl.t;
      (** kept volumes found collectable: their reason, and since when it
          has held (a volume is destroyed only once it held [hold] seconds,
          over two passes at least); in memory *)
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
  | Ok ((Created _ | Existing _) as made) when not (egress_ok t (match made with Created o -> (Owned.record o).egress | Existing r -> r.egress | _ -> "")) ->
      (* The control plane did not say beforehand (GET /v1/info). Deleted
         (volumes kept) only if ours: what this call created, or an existing
         one carrying this server's identity; otherwise left, and said. *)
      let r = match made with Created o -> Owned.record o | Existing r -> r | _ -> assert false in
      let why = refusal r.egress in
      let owned =
        match made with
        | Created o -> Some o
        | _ -> ( match Owned.classify ~server:t.server ~own_key:(fun _ -> false) r with `Ours o -> Some o | _ -> None)
      in
      (match owned with
      | Some o -> ignore (delete t.control o)
      | None -> t.log (Printf.sprintf "%s: refused for its egress, and not ours by its label: left as it is" r.id));
      t.refused <- Some why;
      t.log why;
      refuse t v why
  | Ok (Created o) ->
      let r = Owned.record o in
      t.log (Format.asprintf "%a: sandbox %s %s" Id.pp v.task.id r.id r.state);
      set_field t v (Some "running")
  | Ok (Existing r) ->
      t.log (Format.asprintf "%a: sandbox %s %s" Id.pp v.task.id r.id r.state);
      set_field t v (Some "running")

let remove t ?(why = "removed") (o : Owned.t) =
  let r = Owned.record o in
  (* A review's volumes are of no use once its verdict is given. *)
  match if is_visit r then destroy t.control ~log:t.log Visit_over o else delete t.control o with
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
      (match suspend t.control (Suspendable.of_owned o) with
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

(* ---------- Kept volumes (xjqryv5a) ---------- *)

(* A kept volume is destroyed when its reason has held [hold] seconds
   (over two passes at least: a task just done whose export still runs, a
   read briefly wrong), at most [max_destroyed] a pass, after the pass's
   plan is carried out, on a fresh listing. Only this server's (its label,
   set when the volume was first made: abscind never relabels one), never
   in use, never of a task this pass acts on or with a session, never a
   cancelled workstream's (its unpushed work is only there). *)
let hold = 600.

type collecting = (string * reason, float) Hashtbl.t

let new_collecting () : collecting = Hashtbl.create 8
let collecting = new_collecting
let max_destroyed = 3

(* An export's head (40 or 12+ hex digits), not "none" or "failed". *)
let is_head s = String.length s >= 12 && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s

(* Why [r]'s volumes may go, if they may; [Error ()] when a read failed
   (the pass then changes nothing). *)
let collectable t (views : Task_view.t Id.Map.t) ~acted (r : record) : (reason option, unit) result =
  match task_of r with
  | None -> Ok None
  | Some task when Id.Set.mem task acted || t.attached task || t.busy task -> Ok None
  | Some task when is_visit r ->
      (* A visit's, left behind (the host stopped before removing it): over
         when nothing is owed there any more. *)
      Ok (if Id.Set.mem task t.reviews || Id.Set.mem task t.answers then None else Some Visit_over)
  | Some task -> (
      match Id.Map.find_opt task views with
      | Some v ->
          Ok
            (match Task.String_map.find_opt Task.Host.export v.task.fields with
            | Some head
              when v.effective_status = Eff.Done && is_head head && not (unexported_under ~me:t.me views task) ->
                Some (Exported { task; head })
            | _ -> None)
      | None -> (
          (* Not in the list read this pass: asked for itself. Only a 404
             saying the task is what was not found (details.what = task)
             says it is gone; a project we cannot see says project (and its
             tasks were just read); an older server says neither, and
             nothing is collected. *)
          match C.task t.client t.config.project task with
          | Error (C.Api e) when Api_error.not_found_what e = Some "task" ->
              Ok (Some (Task_gone { task; answer = "404 " ^ e.message }))
          | Ok _ -> Ok None
          | Error _ -> Error ()))

let collect ~mode t views ~acted =
  if mode = `Off then ()
  else
    match volumes t.control ~labels:(labels ~project:t.config.project ~me:t.me ()) with
    | Error e -> t.log ("volumes: " ^ e)
    | Ok vs -> (
        let candidates =
          List.fold_left
            (fun acc (v : volume) ->
              match acc with
              | Error () -> acc
              | Ok l -> (
                  if v.in_use then acc
                  else
                    match Owned.classify ~server:t.server ~own_key:(fun _ -> false) (record_of_volume v) with
                    | `Ours o -> (
                        match collectable t views ~acted (Owned.record o) with
                        | Error () -> Error ()
                        | Ok None -> acc
                        | Ok (Some reason) -> Ok ((v.vid, o, reason) :: l))
                    | `Adoptable _ | `Not_ours _ -> acc))
            (Ok []) vs
        in
        match candidates with
        | Error () -> t.log "volumes: a read failed: nothing collected this pass"
        | Ok found ->
            let found = List.rev found in
            let now = Unix.gettimeofday () in
            (* Keyed by the volume and its reason: a reason that changes (gone,
               then exported; a head that moves) starts again; one that no
               longer holds is forgotten. *)
            let key (id, _, reason) = (id, reason) in
            let keys = List.map key found in
            Hashtbl.filter_map_inplace (fun k since -> if List.mem k keys then Some since else None) t.collecting;
            let ripe =
              List.filter
                (fun c ->
                  match Hashtbl.find_opt t.collecting (key c) with
                  | Some since -> now -. since >= t.collect_hold
                  | None ->
                      Hashtbl.replace t.collecting (key c) now;
                      false)
                found
            in
            List.iteri
              (fun i ((id, o, reason) as c) ->
                if i >= max_destroyed then ()
                else if mode = `Report then
                  t.log (Printf.sprintf "would destroy %s's volumes (collection reports only): %s" id (reason_to_string reason))
                else
                  match destroy t.control ~log:t.log reason o with
                  | Ok () -> Hashtbl.remove t.collecting (key c)
                  | Error e -> t.log (Printf.sprintf "%s: %s" id e))
              ripe)

(** One pass: read both states, compare, act. With [dry_run], only says
    what it would do. *)
let pass ?(dry_run = false) t =
  Push_expected.refresh t.push;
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
           without suspend). Unlabelled ones under this project's keys are
           suspended too, without being checkable against tasks (the board
           refuses us): this can suspend another server's sandbox made
           before the label, of a project with the same id. Deliberately:
           a principal cut off must have its agents stopped, a suspension
           keeps everything, and it lasts only while unlabelled sandboxes
           of the project remain. Never deleted for that
           (Suspendable.cut_off; SPEC §10.4). Another server's (its
           label) left alone. *)
        if not dry_run then
          List.iter
            (fun r ->
              match Suspendable.cut_off ~server:t.server ~project:t.config.project r with
              | None -> ()
              | Some s -> (
                  let ours = match Owned.classify ~server:t.server ~own_key:(fun _ -> false) r with `Ours o -> Some o | _ -> None in
                  match (suspend t.control s, ours) with
                  | Ok (), _ -> t.log (Printf.sprintf "%s: suspended (cut off)" r.id)
                  | Error `Unsupported, Some o -> remove t ~why:"cut off (volumes kept)" o
                  | Error `Unsupported, None -> t.log (Printf.sprintf "%s: cut off, not ours by label: left running" r.id)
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
      let reviews = List.filter (fun id -> live id && none_of answer_recs id) (reviewing ~expects_push:(Push_expected.expects t.push) ~me:t.me views) in
      (* A review it does covers the question; one given up is [ended]
         above, and its question turned back with no visit. *)
      let answers =
        List.filter (fun id -> live id && none_of review_recs id) (answering ~review_runs:(Owed.reviews ~expects_push:(Push_expected.expects t.push) ~me:t.me) ~me:t.me views)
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
      (* The tasks this pass acts on: no volume of theirs is collected now. *)
      let acted =
        Id.Set.of_list
          (List.filter_map
             (function
               | Create t | Recreate (t, _) | Suspend (t, _) | Resume (t, _) -> Some t
               | Remove o -> task_of (Owned.record o))
             actions)
      in
      if dry_run then begin
        Option.iter (fun why -> t.log ("creating nothing: " ^ why)) refused;
        List.iter (fun a -> t.log (Format.asprintf "would %a" pp_action a)) actions;
        collect ~mode:(if t.collect_mode = `Off then `Off else `Report) t views ~acted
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
          views;
        (* Kept volumes, after the plan, on a fresh listing. *)
        collect ~mode:t.collect_mode t views ~acted
      end

let default_log msg = prerr_endline ("coalesce agent sandboxes: " ^ msg)

(** Reconcile until killed (or once, with [once]). [wake] (capacity 1)
    lets the caller ask for a pass; [busy] and [attached] say which tasks
    have a session in a turn, or open (see {!desired}). *)
(* [collecting]: the memory of collectable volumes, for a caller that runs
   single passes ([once]) and wants it kept across them (tests); a run
   otherwise keeps its own. *)
let run ?(collect = `Off) ?(collect_hold = hold) ?collecting ?(log = default_log) ?(once = false) ?(dry_run = false) ?(busy = fun _ -> false) ?(attached = fun _ -> false) ?(code = fun () -> false) ?(ended = fun _ -> false) ?push ?wake ?current ~sw ~clock ~client ~control config =
  let collecting = match collecting with Some c -> c | None -> new_collecting () in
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
  (* Whose rounds a host will push: the host's own (shared with its
     sessions), or one read from this client. *)
  let push = match push with Some p -> p | None -> Push_expected.create client ~project:config.project in
  let t = { config; server; client; poster; control; me; busy; attached; code; push; refused = None; reviews = Id.Set.empty; answers = Id.Set.empty; ended; collect_mode = collect; collect_hold; collecting; log } in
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
