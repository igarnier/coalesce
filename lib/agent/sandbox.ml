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

open Control_plane
open Sandbox_rules

(* ---------- Carrying a plan out ---------- *)

type config = {
  project : string;
  agent : string;  (** the control plane's agent kind: "claude", "mock" *)
  credentials : string list;  (** variables the control plane supplies as secrets *)
  settings : Ceiling.settings;  (** image, open egress, egress.allow: under the operator's ceilings (d1pma4vc) *)
  model : string option;  (** the model sessions start on (the spec's [model]); none or "default": the agent's own *)
  interval : float;  (** seconds between passes without events *)
  collect_volumes : bool;
      (** the agent host destroys the kept volumes it finds collectable;
          without it, it only reports them (xjqryv5a) *)
}

(** The spec sent for [task]'s sandbox. It is the same on every pass (the
    control plane compares specs as sent). *)
(* Whether a revision wakes the reconciler: this host's own writes of its
   value (O14, op "host" by its principal) change nothing it acts on, and
   a turn's mark and its comparison would wake two passes for nothing.
   Others' writes, people's operations and pushes do wake it. *)
let wakes ~me (r : Live.revision) =
  match (r.op, r.actor) with Some "host", Some a when Handle.equal a me -> false | _ -> true

let spec ?server config ~me task : Yojson.Safe.t =
  let s x = `String x and h = Handle.to_string me in
  `Assoc
    ([ ("agent", s config.agent) ]
    (* Relay mode, always (80f2dfbq, B1b): the host attaches to the
       agent, and the control plane can say whether it is busy (http
       mode never can, so its sandbox would never be compared). *)
    @ [ ("mode", s "relay") ]
    (* A refused image creates nothing ([refused]): never sent. *)
    @ (match Ceiling.image config.settings with Ok (Some i) -> [ ("image", s i) ] | Ok None | Error _ -> [])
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
    let egress_allow = Ceiling.egress_allow config.settings in
    let allow = if egress_allow = [] then [] else [ ("allow", `List (List.map s egress_allow)) ] in
    let require = if Ceiling.open_egress config.settings then [] else [ ("require", s "allowlist") ] in
    if allow @ require = [] then [] else [ ("egress", `Assoc (allow @ require)) ])

(* What the reconciler does with kept volumes (xjqryv5a). *)
type collect_mode = [ `Off | `Report | `On ]

(* Step 3.0's shadow's gate on a destroy (Shadow.collect, closed over the
   host's reads). *)
type gate = {
  collect : root:Id.t -> destroy:(unit -> (unit, string) result) -> Shadow.collected;
  keep : root:Id.t -> turn:int option -> suspended:bool -> Shadow.hold;  (** SH-1: what holds [root]'s sandbox *)
  candidate : root:Id.t -> bool;  (** the last pass found it collectable: tried (else not, and no read) *)
  sweep : unit -> Id.t option;  (** SH-2: the slot to make, to be read *)
}

(* The outages of GET /v1/info (g9sbk5yf; the invariant: sandbox.mli). *)
type info_outage = {
  mutable failing : bool;  (** in an outage *)
  mutable told : bool;  (** this outage was told: its end is told too *)
  mutable last_note : float option;  (** when the last outage was told *)
}

let info_outage () = { failing = false; told = false; last_note = None }
let info_outage_create = info_outage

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
  attached : Sandbox_rules.slot -> bool;
      (** a session open in it, or a turn left running in it: not removed
          meanwhile. By slot: another purpose's session, or another round's
          review, does not keep it (s1f4mb1t) *)
  code : unit -> bool;
      (** the project has code the host pushes: a done task's sandbox stays
          until its work is exported *)
  unanswered : ([ `Create of string | `Resume of string ], float) Hashtbl.t;
      (** the creates (by key) and resumes (by id) without an answer, yet or at
          all, and when they were sent: the control plane may go on with them,
          whatever the record says (pxeh5qns), for [start_takes] *)
  start_takes : float;  (** longer than the control plane needs for a start *)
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
  recreates : Recreate_log.t;  (** the recreates for problems, across runs (w22czbnj) *)
  starts : Sandbox_rules.slot Start_hold.t;  (** the resumes and creates that failed (6qbky6sc) *)
  mutable again : bool;  (** a pass is wanted right after this one *)
  mutable sizes : Sizes.t;  (** the server's, read at each pass (vebfwbj9) *)
  mutable sizes_error : string option;  (** the last error reading them, said once *)
  acts_on_problems : bool;
      (** given a recreate log ([run ?recreates]: the host's); a reconciler
          without one (the CLI's) does not recreate for problems: each run
          would forget the last one's recreates *)
  info_outage : info_outage;  (** /v1/info's outages, told (g9sbk5yf) *)
  now : unit -> float;
      (** [run]'s clock, for a duration kept in memory (an outage's floor,
          the collector's hold). A time kept across runs (the recreate
          log's) is the wall clock's, [Unix.gettimeofday]. *)
  code_in : root:Id.t -> record -> Seed_hold.known;
      (** what is known of the code in a sandbox of the root's, asked once a
          pass of each of ours ({!Attach_links.code_in}) *)
  held_said : float;  (** how long its code is not given before it is said *)
  visit_said : (Id.t * int, string list) Hashtbl.t;
      (** a visit sandbox's problems said on the visited task, by its task
          and round, oldest first, at most [Hosted.Told.problems_max]
          (fzjz78pg): in memory, so once per host run *)
  log : string -> unit;
  gate : gate option;
      (** step 3.0's shadow: the collection's protocol around a destroy
          (model 2.3), both records needed *)
}

(* The task fields, by name (for log lines): Host_fields's. *)
let field = Host_fields.Sandbox_state.key

(* The host's fields, through its marked client (vsvf20m2) when the
   principal is an agent; a human's (it has no host) through the plain
   one. *)
let edit_fields t id patch =
  match t.poster with
  | Some h -> C.As_host.edit_task h t.config.project id patch
  | None -> C.edit_task t.client t.config.project id patch

(* What was said, as told marks (80f2dfbq, B4c-2): written through the
   host's marked client, after the post. A person's host has none, and
   runs no sandbox under the typed rules (its Turn is refused since B1):
   nothing is marked then, and that is logged. *)
let tell t id updates =
  match t.poster with
  | Some h -> (
      match C.As_host.update_hosted h t.config.project id updates with
      | Ok _ -> true
      | Error e ->
          t.log (Format.asprintf "%a: %s: %a" Id.pp id (String.concat "," (List.map Hosted.update_name updates)) C.pp_error e);
          false)
  | None ->
      t.log (Format.asprintf "%a: no host's client: nothing told marked" Id.pp id);
      false

let told (v : Task_view.t) k = Hosted.Told.mem k v.task.hosted.told

(* The states said once on entering them, each its told mark [Sandbox
   <state>], taken back when the state set (from the record) leaves it
   (so said again if it comes back). The field stays, for display only (Ilias's 2(a)): the
   passes that read it (unreadable mended, the carrier) keep what it
   shows right. *)
(* A told state's field value: an exhaustive match, so that a state
   added to the told type is the compiler's to place (coalesce-e8's nit on
   b3ab88e). The scan below iterates the marks held, so no list of states
   is kept. *)
let field_state : Hosted.Told.sandbox_state -> Host_fields.Sandbox_state.t = function
  | Refused -> Refused
  | Failed -> Failed
  | Unreadable -> Unreadable
  | Conflict -> Conflict

(* What host.sandbox shows (1dqpgk8y; coalesce-e8's point 2), on the task
   that carries a workstream's sandbox ([carrier]): its record's state,
   running or suspended, or a problem state (refused, failed, unreadable,
   conflict) an action sets and the paths below clear. The two halves
   have their own writers. The problem states are the actions'. Running
   and suspended are the record's: an action writes them early, from its
   outcome only (never from what it asked for), and the end of each pass
   rewrites them from the listing whenever they differ, so that a sandbox
   paused or resumed outside the host does not drift for ever. *)
let record_field (r : Control_plane.record) : Host_fields.Sandbox_state.t option =
  match (r.state, r.suspended) with
  | (Creating | Running), _ -> Some Running
  (* Set aside on purpose (abscind's suspend: stopped or paused), or
     paused outside the host: not running. *)
  | (Paused | Exited), Some _ | Paused, None -> Some Suspended
  (* Ended by itself, going, gone, not known: the next pass's actions'
     (a recreate, a removal), not the record's to say. *)
  | (Exited | Deleting | Gone | Unknown _), _ -> None

let set_field t (v : Task_view.t) (value : Host_fields.Sandbox_state.t option) =
  (* Only its own tasks: a task it reviews is someone else's. *)
  if Handle.equal v.task.owner t.me then begin
    (if not (Host_fields.Sandbox_state.is v value) then
       match edit_fields t v.task.id (Host_fields.Sandbox_state.patch value) with
       | Ok _ -> ()
       | Error e -> t.log (Format.asprintf "%a: setting %s: %a" Id.pp v.task.id field C.pp_error e));
    (* The state marks it holds whose state the field is not in now. *)
    let stale =
      List.filter_map
        (function Hosted.Told.Sandbox s when Some (field_state s) <> value -> Some (Hosted.Remove_told (Sandbox s)) | _ -> None)
        (Hosted.Told.elements v.task.hosted.told)
    in
    if stale <> [] then ignore (tell t v.task.id stale)
  end

(* Said once on entering [s]: the note, then its told mark. *)
let said_state (v : Task_view.t) (s : Hosted.Told.sandbox_state) = told v (Sandbox s)

let mark_state t (v : Task_view.t) (s : Hosted.Told.sandbox_state) =
  if Handle.equal v.task.owner t.me then ignore (tell t v.task.id [ Hosted.Add_told (Sandbox s) ])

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

(* The problems of its sandbox, shown in their field (their keys); what
   was said is the told marks' (B4c-2: [told_problems] below), never this
   field's. *)
let problems_field = Host_fields.Sandbox_problems.key

(** How a problem is said, by {!Problem_kind.handling} (the plan's
    classification too):
    - needing a person: reported to the sponsor, and again when it
      clears, by a message on the project log (an agent's message there
      reaches its sponsor, §6.2; one on the task would pass the turn of an
      open question back to the sponsor, §5.1), with a note on the task;
    - recreated by the host: said by the recreate itself (its note), and
      to the sponsor only if it comes back within the period (Persists);
    - the rest: notes on the task, as it appears and as it clears (but
      a refused host, which expires: nothing then). *)
(* First in the field: those that stop the agent's work. *)
let serious k = match Problem_kind.handling k with Needs_person -> true | Recreate r -> Problem_kind.urgent r | Note_only -> false

(* The told marks [Sandbox_problem] hold two kinds of keys: a sandbox's own
   problems (report_problems, from its record) and the host's own
   (say_root_reassigned, [root-reassigned:<root>], which no record carries). Each
   reads its own kind of key from the marks, says what changed, and marks
   it; one step of the pass (write_problems) writes the display field,
   once a task, from both: neither can undo the other from a view older
   than its write (coalesce-4c). *)
let reassigned_prefix = "root-reassigned:"
let is_reassigned_key k = String.starts_with ~prefix:reassigned_prefix k

(* A problem that appeared, said on task [on] (and, needing a person, on
   the project log, for [whose]: the task, or a visit of it). *)
let say_appeared t ~on ~whose ?refused p =
  let message = if p.message = "" then p.pkey else p.message in
  match Problem_kind.handling p.pkind with
  | Needs_person ->
      post t (Entry.Task on) Entry.Note (Printf.sprintf "**Sandbox problem** (`%s`): %s" p.pkey message);
      post t Entry.Project Entry.Message (Printf.sprintf "**Sandbox problem** for %s (`%s`): %s" whose p.pkey message)
  (* Said by the recreate's note (or Persists'). One the plan cannot
     recreate now: a suspended sandbox's waits for its resume, and is
     recreated then; an urgent one while creating is refused would be
     said nowhere, so it is said here. *)
  | Recreate k -> (
      match refused with
      | Some why when Problem_kind.urgent k ->
          post t (Entry.Task on) Entry.Note
            (Printf.sprintf "**Sandbox problem** (`%s`): %s. The host recreates a sandbox for this, and none is created now (%s)." p.pkey message why)
      | Some _ | None -> ())
  | Note_only -> post t (Entry.Task on) Entry.Note (Printf.sprintf "**Sandbox:** %s (`%s`)" message p.pkey)

(* The problems said on a task: its told marks [Sandbox_problem key]
   (80f2dfbq, B4c-2), the one record of what was said; the field
   [host.sandbox.problems] is written from the same keys, for display
   only. *)
let told_problems (v : Task_view.t) =
  List.filter_map (function Hosted.Told.Sandbox_problem p -> Some (p :> string) | _ -> None) (Hosted.Told.elements v.task.hosted.told)

let tell_problem t (v : Task_view.t) add k =
  match Hosted.Told.problem_of_string k with
  | Ok p -> ignore (tell t v.task.id [ (if add then Hosted.Add_told (Sandbox_problem p) else Hosted.Remove_told (Sandbox_problem p)) ])
  | Error e -> t.log (Printf.sprintf "%s: sandbox problem not told: %s" (Id.to_string v.task.id) e)

(* The host's own problem of a sandbox whose code cannot be given
   (53fz0s4n), before the record's: the first of those tracked. Only once it
   has been held for [held_said]: most are over within a minute. [standing]:
   it was said and not cleared, so it stands until the code is in, whatever
   is known meanwhile (nothing yet after a restart, a hold that began
   again). *)
let with_not_seeded t ~standing (r : record) =
  match Sandbox_rules.slot_of r with
  | None -> r
  | Some s ->
      let key = Problem_kind.to_string Not_seeded in
      let add message = { r with problems = { pkey = key; pkind = Not_seeded; message; count = None } :: r.problems } in
      let root = Id.to_string s.task in
      let whose =
        match s.purpose with
        | Work -> Printf.sprintf "no session of the workstream of %s can start" root
        | Review _ -> Printf.sprintf "the review of %s cannot start" root
        | Answer -> Printf.sprintf "the answer on %s cannot start" root
      in
      match t.code_in ~root:s.task r with
      | Seed_hold.Held { since; why } when t.now () -. since >= t.held_said ->
          add (Printf.sprintf "%s: %s. The host goes on trying." whose why)
      | Held _ | Not_known -> if standing key then add "" else r
      | Handed_out -> r

(* [proxy-dns] is said from this count on (mrkr3h4j), a little over four
   minutes after the first failed lookup: control looks again 10 s after
   that one and raises it (count 1), then adds one at each failed lookup,
   one a minute. Most are over before, as when a laptop wakes or changes
   network. By the count, not its [since]: a machine asleep is not looking,
   and an old [since] would have it said as it wakes. Control counts for
   each sandbox: one made meanwhile waits from its own first. *)
let dns_said_from = 5

(* [r] without the problems that have not lasted long enough to be said.
   [standing]: said already and not cleared, so it stays, whatever its count
   (control restarted counts from 1). Control sends no event as a count
   grows: only the timer's passes see it, never events alone. *)
let without_early ~standing (r : record) =
  let early p =
    match (p.pkind, p.count) with
    | Problem_kind.Proxy_dns, Some n -> n < dns_said_from && not (standing p.pkey)
    | _ -> false
  in
  { r with problems = List.filter (fun p -> not (early p)) r.problems }

(* What changed in [r]'s problems since they were last reported on [v],
   the work sandbox's carrier (the invariant in sandbox.mli, fzjz78pg):
   said on it. Returns the keys tracked now, for write_problems; writes
   nothing else. *)
let report_problems t ?refused (v : Task_view.t) (r : record) =
  let reported = List.filter (fun k -> not (is_reassigned_key k)) (told_problems v) in
  let standing k = List.mem k reported in
  (* Before the bound below: an early one takes no other's place. *)
  let r = with_not_seeded t ~standing (without_early ~standing r) in
  (* Those tracked: at most the told set's bound for them, less one for
     the host's own (say_root_reassigned's, one a task), the blocking ones first;
     only keys a told mark can hold (bounded text: Hosted.Told.problem).
     The keys can name hosts the agent tried: a flood of them is neither
     said nor recorded beyond that, so nothing is said twice. *)
  let tracked =
    let blocking_first = List.stable_sort (fun a b -> compare (not (serious a.pkind)) (not (serious b.pkind))) r.problems in
    let blocking_first = List.filter (fun p -> Result.is_ok (Hosted.Told.problem_of_string p.pkey)) blocking_first in
    let chosen = List.filteri (fun i _ -> i < Hosted.Told.problems_max - 1) blocking_first in
    (* In the control plane's order. *)
    List.filter (fun p -> List.memq p chosen) r.problems
  in
  if List.length tracked < List.length r.problems then
    t.log
      (Printf.sprintf "%s: %d sandbox problems not tracked (over the told bound, or a key a mark cannot hold)" (Id.to_string v.task.id)
         (List.length r.problems - List.length tracked));
  (* Each said, then its told mark: a stop between says it twice, never
     not at all. *)
  let current = List.map (fun p -> p.pkey) tracked in
  let appeared = List.filter (fun p -> not (List.mem p.pkey reported)) tracked in
  let gone = List.filter (fun k -> not (List.mem k current)) reported in
  (* The cleared first, then the new: the told set then never holds more
     than the tracked count plus the host's one, so a record whose problems
     all turn over is told in one pass, within core's bound (coalesce-e8
     on 632bdbb). *)
  List.iter
    (fun k ->
      (match Problem_kind.handling (Problem_kind.of_key k) with
      | Needs_person ->
          post t (Entry.Task v.task.id) Entry.Note (Printf.sprintf "**Sandbox problem cleared** (`%s`)." k);
          post t Entry.Project Entry.Message (Printf.sprintf "**Sandbox problem cleared** for %s (`%s`)." (Id.to_string v.task.id) k)
      | Recreate _ -> ()
      (* A refused host expires: nothing said. The rest (a stale policy, a
         kind not known yet) would otherwise leave a reader of the task a
         problem standing (coalesce-4c). *)
      | Note_only -> (
          match Problem_kind.of_key k with
          | Egress_refused | Egress_refused_more -> ()
          | _ -> post t (Entry.Task v.task.id) Entry.Note (Printf.sprintf "**Sandbox:** cleared (`%s`)." k)));
      tell_problem t v false k)
    gone;
  List.iter
    (fun p ->
      say_appeared t ~on:v.task.id ~whose:(Id.to_string v.task.id) ?refused p;
      tell_problem t v true p.pkey)
    appeared;
  current

(* The field written once a task, from the record's keys (for a root whose
   record was reported this pass; otherwise the record's part as it is)
   and the host's own ([reassigned]). *)
let write_problems t views ~recs ~reassigned =
  Id.Map.iter
    (fun id (v : Task_view.t) ->
      if Handle.equal v.task.owner t.me then
        let field = Host_fields.Sandbox_problems.get v in
        let record_part = match List.assoc_opt id recs with Some k -> k | None -> List.filter (fun k -> not (is_reassigned_key k)) field in
        let want = record_part @ Option.value (List.assoc_opt id reassigned) ~default:[] in
        if want <> field then
          match edit_fields t id (Host_fields.Sandbox_problems.patch want) with
          | Ok _ -> ()
          | Error e -> t.log (Format.asprintf "%a: setting %s: %a" Id.pp id problems_field C.pp_error e))
    views

(* An unknown egress is taken for open (rgt4g15b): refused unless open
   egress is accepted. *)
(* The left-alone sandboxes already said (rgt4g15b). *)
let left_alone_said : (string, unit) Hashtbl.t = Hashtbl.create 4

let egress_ok t (e : Control_plane.Egress.t) =
  match e with Allowlist -> true | Open | Unknown _ -> Ceiling.open_egress t.config.settings

let refusal e =
  Printf.sprintf
    "the control plane gives sandboxes egress %S, not an allow-list (run with --allow-open-egress to accept it)"
    (Control_plane.Egress.to_string e)

(* A task that should have a sandbox but will not get one: said once. *)
let refuse t (v : Task_view.t) why =
  if not (said_state v Refused) then begin
    note t v.task.id ("**Sandbox refused:** " ^ why ^ ".");
    mark_state t v Refused;
    set_field t v (Some Refused)
  end

(* Over, done or not: the listing says what there is. *)
let drop_old_starts t = Hashtbl.filter_map_inplace (fun _ sent -> if t.now () -. sent < t.start_takes then Some sent else None) t.unanswered

(* A create or a resume: without an answer until it has one. Ended with its
   pass, or not answered in time, it stays so for [start_takes]. *)
let starting t what f =
  drop_old_starts t;
  Hashtbl.replace t.unanswered what (t.now ());
  let answer = f () in
  (match answer with Error (Not_answered _) -> () | Ok _ | Error (Start_failed _ | Start_refused _) -> Hashtbl.remove t.unanswered what);
  answer

(* [root]: the sandbox's task, when it is not [v]'s (a root known only by
   a pin, twfe5hap: done, deleted or another's): its key, spec and labels
   are the root's, its notes and fields go to [v], a member. *)
let create t ?root ?(holders = []) ~(purpose : Sandbox_rules.purpose) (v : Task_view.t) =
  let id = Option.value root ~default:v.task.id in
  let slot = { Sandbox_rules.purpose; task = id } in
  (* Its key and labels from its purpose (the slot's, twfe5hap row 11),
     never from whether the task is one it visits. *)
  let visit =
    match purpose with
    | Sandbox_rules.Review round -> Some ((fun ~project ~me id -> review_key ~project ~me ?round id), label_review)
    | Answer -> Some (answer_key, label_answer)
    | Work -> None
  in
  let key =
    match visit with
    | Some (key_of, _) -> key_of ~project:t.config.project ~me:t.me id
    | None -> key ~project:t.config.project id
  in
  let spec =
    let s = spec ?server:t.server t.config ~me:t.me id in
    match (visit, s) with
    | Some (_, label), `Assoc l ->
        `Assoc
          (List.map
             (function
               | "labels", `Assoc ls -> ("labels", `Assoc (ls @ [ (label, `String (Id.to_string id)) ]))
               | kv -> kv)
             l)
    | _, s -> s
  in
  let note t task body = if Handle.equal v.task.owner t.me then note t task body else t.log (Id.to_string task ^ ": " ^ body) in
  match starting t (`Create key) (fun () -> put t.control ~key spec) with
  | Error error ->
      let e = start_error error in
      t.log (Format.asprintf "%a: %s" Id.pp v.task.id e);
      (* Tried again after a wait (6qbky6sc), except one refused as asked,
         which starts nothing: a corrected profile is taken at once. *)
      (match error with
      | Start_failed e -> ignore (Start_hold.failed t.starts slot Create ~counted:true e)
      | Not_answered e -> ignore (Start_hold.failed t.starts slot Create ~counted:false e)
      | Start_refused _ -> ());
      (* Said on the task, once (not at each retry): e.g. an agent kind or
         image the control plane does not know. *)
      if not (said_state v Failed) then begin
        note t v.task.id ("**Sandbox creation failed:** " ^ e ^ ". The host tries again, every 5 minutes at most; check the agent's profile and its image.");
        mark_state t v Failed
      end;
      set_field t v (Some Failed)
  | Ok (Unreadable why) ->
      (* There, but its record unreadable (the listing skipped it, so the
         plan wanted one): not a failed creation, and nothing to do here
         but wait for control to say it in a form this host reads; said
         once (coalesce-4c). *)
      t.log (Format.asprintf "%a: its sandbox exists, its record unreadable: %s" Id.pp v.task.id why);
      if not (said_state v Unreadable) then begin
        note t v.task.id
          ("**Sandbox unreadable:** the control plane has this task's sandbox, but its record cannot be read (" ^ why
         ^ "). The host leaves it as it is and keeps looking; the control plane's version may be newer than this host's.");
        mark_state t v Unreadable
      end;
      set_field t v (Some Unreadable)
  | Ok (Conflict e) ->
      (* A sandbox of this key with another spec: ours from an earlier
         configuration, or someone else's. Left to a person. *)
      t.log (Format.asprintf "%a: %s" Id.pp v.task.id e);
      (* In use by another principal's task pinned to it (twfe5hap, row
         6): said once, naming who, so that nobody looks in the wrong
         place. *)
      if holders <> [] && not (said_state v Conflict) then begin
        note t v.task.id
          (Printf.sprintf
             "**Sandbox in use:** this task's sandbox is in use by %s, worked there before %s moved, until %s done and exported (or cancelled, or given to another). This host makes its sandbox at its next pass after that."
             (String.concat ", "
                (List.map (fun (h : Task_view.t) -> Printf.sprintf "%s's task %s" (Handle.to_string h.task.owner) (Id.to_string h.task.id)) holders))
             (if List.length holders = 1 then "it" else "they")
             (if List.length holders = 1 then "it is" else "they are"));
        mark_state t v Conflict
      end
      else if holders = [] && purpose = Work && not (said_state v Conflict) then begin
        (* No holder known (fzjz78pg): said all the same, on the carrier
           (create's [v]), once. *)
        note t v.task.id
          "**Sandbox conflict:** the control plane has a sandbox under this task's key with another spec (an earlier configuration's, or not this host's). The host leaves it alone; a person deletes it, or its volume, to let the host make it again.";
        mark_state t v Conflict
      end;
      set_field t v (Some Conflict)
  | Ok (Egress_refused why) ->
      t.log (Format.asprintf "%a: no allow-list for its sandbox: %s" Id.pp v.task.id why);
      refuse t v ("the control plane would not limit this sandbox's egress to an allow-list: " ^ why
        ^ " (or run the host with --allow-open-egress to accept it)")
  | Ok ((Created _ | Existing _) as made) when not (egress_ok t (match made with Created o -> (Owned.record o).egress | Existing r -> r.egress | _ -> Unknown "")) ->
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
      t.log (Format.asprintf "%a: sandbox %s %s" Id.pp v.task.id r.id (Control_plane.State.to_string r.state));
      set_field t v (Some Running)
  | Ok (Existing r) ->
      t.log (Format.asprintf "%a: sandbox %s %s" Id.pp v.task.id r.id (Control_plane.State.to_string r.state));
      set_field t v (Some Running)

(* Its outcome, logged here and returned: a caller that writes the field
   writes it only when the deletion was done (1dqpgk8y). *)
let remove t ?(why = "removed") ?(keep = false) (o : Owned.t) =
  let r = Owned.record o in
  (* A review's volumes are of no use once its verdict is given ([keep]: it is
     not). *)
  let outcome = if is_visit r && not keep then Result.map_error delete_error (destroy t.control ~log:t.log Visit_over o) else delete t.control o in
  (match outcome with Ok () -> t.log (Printf.sprintf "%s: %s" r.id why) | Error e -> t.log (Printf.sprintf "%s: %s" r.id e));
  outcome

(* A11 (80f2dfbq, 7b2a): a work sandbox that makes a new volume (none
   under its key) on a root with no mark writes its first mark before
   the create ([Host_needs.first_mark]: clean at turn 1, no occupants),
   so that no work volume of this host's is ever without one. Clean, not
   a dirty Turn: no turn has run, and a create that fails or is not
   known would otherwise leave a dirty mark and no volume, said lost
   (seeds 57 and 2041845, coalesce-e8's finding on dd29b9c). (Until B5a
   the typed pins of this host's tasks pinned to it by today's field went
   first; the typed pin is the only one now, written by the runner's gate
   before a turn.)
   - A root with a mark: nothing written. Clean (after a collection), a
     new empty volume beside it is what it says; dirty with no volume (a
     real loss), it stays so and SH-3 says it; the new volume is read
     dirty and compared at the next pass.
   - Being collected or reset: nothing made this pass (a create now would
     race the destroy or the reset's Collected).
   - An existing volume (a recreate, the sweep's make, a leftover with no
     mark): nothing written. A kept volume has its mark (A11), and a
     leftover must stay markless, visible to the markless guard until its
     first comparison records its occupants.
   Refused (the root unreadable, a write refused): nothing made. *)
let marked_first t idx task =
  let log m = t.log (Printf.sprintf "%s: no sandbox made this pass: %s" (Id.to_string task) m) in
  let root = Id.Map.find_opt task (Workstreams.views idx) in
  match Option.bind root (fun (rv : Task_view.t) -> rv.task.hosted.slot) with
  (* Never on a volume being collected or reset, whoever's it is: since
     the hand-off another principal's collector may be between its
     Collecting and its destroy, which would take this sandbox with it
     (coalesce-e8 on 063945fb). *)
  | Some sl when Hosted.collecting sl -> log "its volume is being collected"; false
  | Some sl when Hosted.resetting sl -> log "a reset of its volume is under way"; false
  | slot -> (
      match volumes t.control ~labels:[] with
      | Error e -> log ("volumes: " ^ e); false
      (* An existing volume (this host's, or another principal's taken
         over: the hand-off), or a root with a mark: nothing written. A
         root known only by a pin (deleted, twfe5hap) is made again on its
         volume. *)
      | Ok vs when List.exists (fun (v : volume) -> v.vkey = key ~project:t.config.project task) vs -> true
      | Ok _ when slot <> None -> true
      | Ok _ -> (
          match root with
          | None -> log "its root is not readable"; false
          | Some _ -> (
              (* 7b2a's bridge from today's pin (host.workspace) went with
                 that field at B5a: the typed pin is the only one, written
                 by the runner's gate before a turn. *)
              let host = C.As_host.of_client t.client in
              match C.As_host.update_hosted host t.config.project task Coalesce_api.Host_needs.first_mark with
              | Ok _ -> true
              | Error e -> log (Format.asprintf "its first mark refused: %a" C.pp_error e); false)))

(* The sandbox of [slot] made: a visit's on its own task; a workstream's
   on its carrier (its root if ours, else its first member: twfe5hap, rows
   5b, 6, 11). *)
let make t idx (slot : Sandbox_rules.slot) =
  let task = slot.task in
  let views = Workstreams.views idx in
  (* Other principals' tasks pinned to it: their sandbox under its key
     (row 6), named if its creation meets it. *)
  let holders =
    Id.Map.fold
      (fun _ (h : Task_view.t) acc ->
        if (not (Handle.equal h.task.owner t.me)) && h.task.hosted.pin = Some task then h :: acc else acc)
      views []
  in
  match slot.purpose with
  | (Review _ | Answer) as purpose -> Option.iter (create t ~purpose) (Id.Map.find_opt task views)
  | Work when not (marked_first t idx task) -> ()
  | Work -> (
      match Workstreams.carrier idx task with
      | Some v when Id.equal v.task.id task -> create t ~holders ~purpose:Work v
      | Some m -> create t ~root:task ~holders ~purpose:Work m
      | None -> ())

(* The other side of row 6: a workstream of ours whose root has become
   another principal's, in use for our tasks pinned to it. Kept as a problem
   of the host's own on each such task (the told mark [Sandbox_problem
   root-reassigned:<root>], B4c-2; shown in [host.sandbox.problems]):
   raised while it lasts, cleared when it ends (the task done, or the root
   back), each said once, across restarts, on the task and to its sponsor
   on the project log. *)
let say_root_reassigned t idx =
  let views = Workstreams.views idx in
  let reassigned =
    List.concat_map
      (fun (root, members) ->
        match Id.Map.find_opt root views with
        | Some (rv : Task_view.t) when not (Handle.equal rv.task.owner t.me) -> List.map (fun (m : Task_view.t) -> (m.task.id, (root, rv.task.owner))) members
        | _ -> [])
      (Workstreams.list idx)
  in
  Id.Map.fold
    (fun id (v : Task_view.t) acc ->
      if not (Handle.equal v.task.owner t.me) then acc
      else begin
        let ours = List.filter is_reassigned_key (told_problems v) in
        let now = match List.assoc_opt id reassigned with Some (root, _) -> [ reassigned_prefix ^ Id.to_string root ] | None -> [] in
        if ours <> now then begin
          List.iter
            (fun k ->
              if not (List.mem k ours) then begin
                let root, owner = List.assoc id reassigned in
                let text =
                  Printf.sprintf
                    "**Root reassigned:** this task's work is in the sandbox of %s (where it began, before it moved), now %s's task. Its new owner gets no sandbox for it until this task is done and exported."
                    (Id.to_string root) (Handle.to_string owner)
                in
                post t (Entry.Task id) Entry.Note text;
                post t Entry.Project Entry.Message (Printf.sprintf "%s: %s" (Id.to_string id) text);
                tell_problem t v true k
              end)
            now;
          List.iter
            (fun k ->
              if not (List.mem k now) then begin
                let text = Printf.sprintf "**Root reassignment over** (`%s`): its root's new owner may now have its sandbox." k in
                post t (Entry.Task id) Entry.Note text;
                post t Entry.Project Entry.Message (Printf.sprintf "%s: %s" (Id.to_string id) text);
                tell_problem t v false k
              end)
            ours
        end;
        if now <> [] then (id, now) :: acc else acc
      end)
    views []

(* Recreates for a problem (w22czbnj): at most one per sandbox and kind
   within [recreate_period], whatever the record shows in between
   (control re-raises a problem when it next checks: a cause still there
   would otherwise be a recreate at every check), and the sponsor told
   once if it comes back meanwhile. An hour: long enough that a cause the
   recreate does not remove costs one agent process an hour, not one a
   pass; short enough that a cause that came back once, by chance, is
   tried again the same day. At most [max_problem_recreates] a pass: a
   kind raised on every sandbox at once (log-unbounded, at control's
   start) recreates a few a pass, not all together. *)
let recreate_period = 3600.
let recreate_period_text = "an hour"
let max_problem_recreates = 2

(* The task a sandbox's notes go to: a workstream's carrier, a visit's
   own task (another's, so logged only by [note]'s rule). *)
let said_on t idx (slot : Sandbox_rules.slot) =
  match slot.purpose with
  | Work -> Option.fold ~none:slot.task ~some:(fun (v : Task_view.t) -> v.task.id) (Workstreams.carrier idx slot.task)
  | Review _ | Answer -> slot.task

let sandbox_name (r : record) = Option.value r.key ~default:r.id
let kind_name k = Problem_kind.to_string (Problem_kind.of_recreatable k)

let problem_message (r : record) k =
  match List.find_opt (fun p -> p.pkind = Problem_kind.of_recreatable k) r.problems with
  | Some p when p.message <> "" -> p.message
  | Some p -> p.pkey
  | None -> kind_name k

(* The plan's view of the recreate log and of what is idle. The wall
   clock (not the reconciler's): the log's times are kept across runs.
   The period is tested through [allowed] both ways in the pure plan's
   test, and the log across a restart in test_problem_recreate. *)
let problems_rules t : Sandbox_rules.problems =
  {
    (* One rule for every cause (x8bmhnqy): its budget within the window. *)
    allowed = (fun o cause -> Recreate_log.allowed t.recreates ~sandbox:(sandbox_name (Owned.record o)) cause ~now:(Unix.gettimeofday ()));
    egress_ok = (fun r -> egress_ok t r.egress);
    (* No turn running and no session open on it: a recreate kills the
       agent's process. *)
    idle = (fun (s : Sandbox_rules.slot) -> not (t.busy s.task || t.attached s));
    max_per_pass = max_problem_recreates;
  }

(* While a person's reset of its volumes is unfinished (n2epk78x), a sandbox is
   neither resumed nor recreated, as none is made ([marked_first]): the reset's
   next deletion takes it. *)
let held_by_reset t idx = function
  | Recreate (({ purpose = Work; _ } as slot : Sandbox_rules.slot), _, _) | Resume (({ purpose = Work; _ } as slot), _) -> (
      match Option.bind (Id.Map.find_opt slot.task (Workstreams.views idx)) (fun (v : Task_view.t) -> v.task.hosted.slot) with
      | Some sl when Hosted.resetting sl ->
          t.log (Id.to_string slot.task ^ ": its sandbox left as it is: a reset of its volume is under way");
          true
      | _ -> false)
  | _ -> false

let execute t idx = function
  | Create slot -> make t idx slot
  | Recreate (slot, o, why) ->
      let task = said_on t idx slot in
      let r = Owned.record o in
      (* Every recreate writes the log first (x8bmhnqy): a host that stops
         between the deletion and the creation does not recreate again
         past its budget, and the deletion holds what takes it back. *)
      let cause : Recreate_log.cause =
        match why with Stopped | Resume_failed -> Crashed | Problem k -> Problem k | Egress_not_accepted -> Egress_not_accepted
      in
      let recorded = Recreate_log.recreated t.recreates ~sandbox:(sandbox_name r) cause ~at:(Unix.gettimeofday ()) in
      (* Before the deletion, which may be long, so that a host stopped in it has
         said it; once, however often the deletion is tried (n2epk78x). *)
      let announce body = if Recreate_log.first_said t.recreates ~sandbox:(sandbox_name r) ~made:r.created cause then note t task body in
      (match why with
      | Stopped ->
          let count = match Recreate_log.find t.recreates ~sandbox:(sandbox_name r) Crashed with Some e -> e.count | None -> 1 in
          announce
            (Printf.sprintf "%s; recreating it on its volumes (%d of %d within the hour)."
               (match r.exit_status with
               | Some s ->
                   Printf.sprintf "**Sandbox ended by itself** (%s, %s: %s)" (Control_plane.State.to_string r.state)
                     (Control_plane.Exit_status.to_string s) r.detail
               (* Without one, nothing says that it ever ran: its creation may
                  not have finished (its detail). *)
               | None -> Printf.sprintf "**Sandbox not running** (%s: %s)" (Control_plane.State.to_string r.state) r.detail)
               count (Recreate_log.budget Crashed))
      | Resume_failed ->
          let start = Start_hold.Resume { made = r.created } in
          let count = match Recreate_log.find t.recreates ~sandbox:(sandbox_name r) Crashed with Some e -> e.count | None -> 1 in
          announce
            (Printf.sprintf
               "**Sandbox not resumed** (%d tries in a row; the last: %s); recreating it on its volumes, from its image as it is now (%d of %d within the hour)."
               (Start_hold.failures t.starts slot start)
               (Option.value (Start_hold.why t.starts slot start) ~default:"not known")
               count (Recreate_log.budget Crashed))
      | Egress_not_accepted ->
          announce
            (Printf.sprintf
               "**Recreating the sandbox** (egress): its egress is `%s`, not an allow-list, which this host does not accept (made before, or under other settings). It is made again on its volumes, with an allow-list required. The agent's process is a new one: its sessions are resumed as far as the agent can reload them, and a turn in progress is lost."
               (Control_plane.Egress.to_string r.egress))
      | Problem k ->
          (* Control's message on a CA tells a person to stop and resume it. *)
          let what =
            match k with
            | Ca_replaced -> "the control plane's CA was replaced since it started, so its agent's calls to the model failed. A recreate fixes it"
            | Token_lost | Policy_invalid | Log_unbounded -> problem_message r k ^ ". Only a recreate fixes it"
          in
          announce
            (Printf.sprintf
               "**Recreating the sandbox** (`%s`): %s. It is made again on its volumes. The agent's process is a new one: its sessions are resumed as far as the agent can reload them, and a turn in progress is over."
               (kind_name k) what));
      (* On its volumes, a visit's too (w22czbnj): [remove] destroys a
         visit's, which is for a visit that is over, not one recreated. *)
      (* Made again only once deleted: a create while the stopped one is
         still there would find it under its key and take it as existing
         (running); the next pass tries again. *)
      (match delete t.control o with
      | Ok () ->
          Recreate_log.deleted t.recreates recorded;
          t.log
            (Printf.sprintf "%s: %s, recreating" r.id
               (match why with Stopped -> "stopped" | Resume_failed -> "its resumes failed" | Problem k -> kind_name k | Egress_not_accepted -> "egress not accepted"));
          Start_hold.recreating t.starts slot ~made:r.created;
          make t idx slot
      | Error e -> (
          t.log (Printf.sprintf "%s: not recreated, its deletion failed: %s" r.id e);
          (* Not recreated after all: the next pass tries again, rather
             than take it for a recreate that came back (coalesce-4c). *)
          Recreate_log.forget t.recreates recorded;
          match Id.Map.find_opt task (Workstreams.views idx) with
          | Some v when slot.purpose = Work && Handle.equal v.task.owner t.me ->
              (* Not by the mark [Failed], which says that a start failed: each
                 would hide the other. *)
              if Recreate_log.first_not_deleted t.recreates recorded then
                note t task ("**Sandbox not recreated:** its deletion failed: " ^ e ^ ". The host tries again at each pass; if it goes on, look at the control plane.");
              set_field t v (Some Failed)
          | _ -> ()))
  | Refuse_egress (slot, o, again) -> (
      (* Never used: deleted, volumes kept. Again after its recreate: as
         for a sandbox created so (make), nothing more created until the
         host restarts. While nothing can be created anyway (a refused
         image), the refusal that holds says why on the task; it is made
         again from the current settings once that lifts. *)
      let r = Owned.record o in
      let why = refusal r.egress in
      let deleted =
        match delete t.control o with
        | Ok () ->
            t.log (Printf.sprintf "%s: its egress (%s) not accepted: deleted, volumes kept" r.id (Control_plane.Egress.to_string r.egress));
            true
        | Error e ->
            (* Kept as it is: the next pass tries again (nothing can be
               created then, so Nothing_created). *)
            t.log (Printf.sprintf "%s: its egress not accepted; its deletion failed: %s" r.id e);
            false
      in
      match again with
      | Sandbox_rules.Again ->
          t.refused <- Some why;
          t.log why;
          Option.iter (fun v -> refuse t v why) (Id.Map.find_opt (said_on t idx slot) (Workstreams.views idx))
      | Nothing_created ->
          (* Said once: on the deletion, which happens once. *)
          if deleted then
            note t (said_on t idx slot)
              (Printf.sprintf
                 "**Sandbox deleted** (egress): its egress is `%s`, not an allow-list, which this host does not accept, and no sandbox can be created now (see the refusal on this task). Deleted with its volumes kept: a turn in progress is lost. It is made again, on its volumes, once the refusal lifts."
                 (Control_plane.Egress.to_string r.egress)))
  | Persists (slot, o, cause) -> (
      let r = Owned.record o in
      let sandbox = sandbox_name r in
      let task = said_on t idx slot in
      (* Left down past its budget (a crash): the task's field says so. *)
      (if cause = Crashed then
         match Id.Map.find_opt task (Workstreams.views idx) with Some v -> set_field t v (Some Failed) | None -> ());
      (* Seen persisting in its window: what keeps told from being cleared
         at the next window while the loop goes on. *)
      Recreate_log.persisted t.recreates ~sandbox cause;
      match Recreate_log.find t.recreates ~sandbox cause with
      | Some e when not e.told -> (
          let title, text =
            match cause with
            | Problem k ->
                ( "**Sandbox problem again**",
                  Printf.sprintf "(`%s`): %s. It came back after the host recreated the sandbox %s; it is not recreated again within %s."
                    (kind_name k) (problem_message r k) (Timestamp.to_string (Timestamp.of_unix_seconds e.at)) recreate_period_text )
            | Crashed ->
                ( "**Sandbox left down**",
                  let last =
                    match Start_hold.why t.starts slot (Resume { made = r.created }) with
                    | Some why -> "not resumed: " ^ why
                    | None -> Control_plane.Exit_status.describe r.exit_status ^ ": " ^ r.detail
                  in
                  Printf.sprintf
                    "(ended by itself, or not resumed, %d times within the hour; the last, %s): not recreated before %s. To look at: the image, the agent, the sandbox's log on the control plane. Once the cause is fixed, wait: it is recreated then, on its volumes; or, to try at once, `coalesce agent reset TASK`, which destroys its volumes (push its work first). Said once while it goes on so."
                    e.count last
                    (Timestamp.to_string (Timestamp.of_unix_seconds (e.at +. Recreate_log.period))) )
            (* Not issued by the plan (egress has Refuse_egress Again); the
               type allows it, the text is there for it. *)
            | Egress_not_accepted -> ("**Sandbox egress again**", "its egress is not accepted again after its recreate.")
          in
          (* Said first, the mark after: a stop between them says it
             twice, never not at all. *)
          match post_entry t (Entry.Task task) Entry.Note (title ^ " " ^ text) with
          | Ok () ->
              post t Entry.Project Entry.Message (Printf.sprintf "%s for %s %s" title (Id.to_string task) text);
              Recreate_log.told t.recreates ~sandbox cause
          | Error e -> t.log (Format.asprintf "%a: note: %a" Id.pp task C.pp_error e))
      | Some _ | None -> ())
  | Suspend (slot, o) ->
      let task = slot.task in
      let r = Owned.record o in
      (* Stopped, volumes kept (abscind's suspend); deleted with its
         volumes kept by a control plane without it. *)
      let done_ =
        match suspend t.control (Suspendable.of_owned o) with
        | Ok () ->
            t.log (Printf.sprintf "%s: suspended (stopped, volumes kept)" r.id);
            true
        | Error `Unsupported -> Result.is_ok (remove t ~why:"suspended (volumes kept)" o)
        | Error (`Unfinished e) -> Result.is_ok (remove t ~keep:true ~why:("not suspended, removed (volumes kept): " ^ e) o)
        | Error (`Failed e) ->
            t.log (Printf.sprintf "%s: suspend: %s" r.id e);
            false
      in
      (* The task's field speaks of its workstream's sandbox only; from
         the outcome: a suspend not done leaves it as it is (1dqpgk8y),
         and the next pass's plan tries again. *)
      if done_ && slot.purpose = Work then Option.iter (fun v -> set_field t v (Some Suspended)) (Workstreams.carrier idx task)
  | Resume (slot, r) -> (
      let task = slot.task in
      match starting t (`Resume r.id) (fun () -> resume t.control r.id) with
      | Ok () ->
          t.log (Printf.sprintf "%s: resumed" r.id);
          if slot.purpose = Work then Option.iter (fun v -> set_field t v (Some Running)) (Workstreams.carrier idx task)
      | Error error ->
          let e = start_error error in
          let counted = match error with Start_failed _ -> true | Start_refused _ | Not_answered _ -> false in
          let count = Start_hold.failed t.starts slot (Resume { made = r.created }) ~counted e in
          t.log (Printf.sprintf "%s: resume: %s (%d failed in a row)" r.id e count);
          (* Recreated now, if it can be: not after a wait. *)
          if counted && count = Start_hold.max_resumes then t.again <- true;
          (* Tried again after so many: it can't be recreated (the plan's
             rule). Said once, across runs: its told mark. *)
          if count > Start_hold.max_resumes && slot.purpose = Work then
            Option.iter
              (fun (v : Task_view.t) ->
                if Handle.equal v.task.owner t.me && not (said_state v Failed) then begin
                  note t v.task.id
                    (Printf.sprintf
                       "**Sandbox not resumed** (%d tries in a row; the last: %s). It can't be recreated now, so the host tries again every 5 minutes. To look at: the sandbox's log on the control plane, its image, the agent."
                       count e);
                  mark_state t v Failed
                end;
                set_field t v (Some Failed))
              (Workstreams.carrier idx task))
  | Remove o -> (
      (* Cleared only once the deletion is done (1dqpgk8y): one refused
         leaves the sandbox there, and the field with it. *)
      match (remove t o, Sandbox_rules.slot_of (Owned.record o)) with
      | Ok (), Some { purpose = Work; task } -> Option.iter (fun v -> set_field t v None) (Workstreams.carrier idx task)
      | _ -> ())

(* ---------- Kept volumes (xjqryv5a) ---------- *)

(* A kept volume is destroyed when its reason has held [hold] seconds
   (over two passes at least: a task just done whose export still runs, a
   read briefly wrong), at most [max_destroyed] a pass, after the pass's
   plan is carried out, on a fresh listing. Only this server's (its label,
   set when the volume was first made: abscind never relabels one), never
   in use, never of a task this pass acts on or with a session, never a
   cancelled workstream's (its unpushed work is only there). *)
let hold = 600.

type visit_said = (Id.t * int, string list) Hashtbl.t

let visit_said () : visit_said = Hashtbl.create 4

type collecting = (string * reason, float) Hashtbl.t

let new_collecting () : collecting = Hashtbl.create 8
let collecting = new_collecting
let max_destroyed = 3


(* What the collector decides for one of our kept volumes: collected, for
   a reason (once it has held), or kept, and why. *)
type verdict = Collect of reason | Keep of string

(* What the verdict reads: the pass's state, or, for the listing, the same
   read afresh (no session known, nothing acted on). *)
type judge = {
  j_me : Handle.t;
  j_client : C.t;
  j_project : string;
  j_reviews : Id.Set.t;  (** the visits served now *)
  j_answers : Id.Set.t;
  j_attached : Sandbox_rules.slot -> bool;
  j_busy : Id.t -> bool;
}

(* The collector's verdict on [r]'s volumes; [Error ()] when a read failed
   (the pass then changes nothing). One function for the pass and the
   listing (coalesce agent volumes). *)
(* Over the index the pass built (twfe5hap): the collector sees the views
   the plan saw, and asks the one relation. *)
let verdict j (idx : Workstreams.t) ~acted (r : record) : (verdict, unit) result =
  let views = Workstreams.views idx in
  match task_of r with
  | None -> Ok (Keep "of no task")
  | Some task when Id.Set.mem task acted -> Ok (Keep "its task is acted on this pass")
  | Some task when Option.fold ~none:false ~some:j.j_attached (Sandbox_rules.slot_of r) || j.j_busy task -> Ok (Keep "a session is open on it")
  | Some task when is_visit r ->
      (* A visit's, left behind (the host stopped before removing it): over
         when nothing is owed there any more. *)
      Ok (if Id.Set.mem task j.j_reviews || Id.Set.mem task j.j_answers then Keep "its visit is still owed" else Collect Visit_over)
  (* A workstream's: an existing root's volume is the typed collector's
     (80f2dfbq, B1b; Shadow.collect: collectable, then Collecting, the
     re-read, the destroy, Collected): a candidate here, judged there.
     Today's reasons (a task open, done work not exported by host.export,
     a cancelled workstream) are its rules' business now (SH-4: an open,
     cancelled or unsettled member holds the volume). *)
  | Some task -> (
      match Id.Map.find_opt task views with
      | Some _ -> Ok (Collect (Settled { task }))
      | None -> (
          (* Not in the list read this pass: asked for itself. Only a 404
             saying the task is what was not found (details.what = task)
             says it is gone; a project we cannot see says project (and its
             tasks were just read); an older server says neither, and
             nothing is collected. *)
          match C.task j.j_client j.j_project task with
          | Error (C.Api e) when Api_error.not_found_what e = Some Api_error.Task ->
              Ok (Collect (Task_gone { task; answer = "404 " ^ e.message }))
          | Ok _ -> Ok (Keep "its task is not in this pass's list")
          | Error _ -> Error ()))

let listing_verdict ~client ~project ~me ~reviews ~answers idx r =
  verdict
    { j_me = me; j_client = client; j_project = project; j_reviews = reviews; j_answers = answers; j_attached = (fun _ -> false); j_busy = (fun _ -> false) }
    idx ~acted:Id.Set.empty r

let judge_of t =
  {
    j_me = t.me;
    j_client = t.client;
    j_project = t.config.project;
    j_reviews = t.reviews;
    j_answers = t.answers;
    j_attached = t.attached;
    j_busy = t.busy;
  }

(* The root's mark, collecting at its turn (step 3.0's shadow). *)
let collecting_mark idx (r : record) =
  match task_of r with
  | None -> None
  | Some root -> (
      match Id.Map.find_opt root (Workstreams.views idx) with
      | Some v -> ( match v.task.hosted.slot with Some s when Hosted.collecting s -> Some (root, s.turn) | _ -> None)
      | None -> None)

let collect ~mode t idx ~acted =
  if mode = `Off then ()
  else
    match volumes t.control ~labels:(labels ~project:t.config.project ~me:t.me ()) with
    | Error e -> t.log ("volumes: " ^ e)
    | Ok vs -> (
        (* A collecting mark no one will finish (today's verdict keeps its
           volume, or a sandbox is on it): given up, so that its prompts
           are not held (the finish is the collector's alone). *)
        let give_up (r : record) why =
          match (t.gate, mode, collecting_mark idx r) with
          | Some _, `On, Some (root, turn) -> (
              match Shadow.give_up_collection ~client:t.client ~project:t.config.project ~root ~turn with
              | Ok () -> t.log (Printf.sprintf "%s: the collection given up: %s" (Id.to_string root) why)
              | Error e -> t.log (Printf.sprintf "%s: the collection's give-up refused: %s" (Id.to_string root) e))
          | _ -> ()
        in
        let candidates =
          List.fold_left
            (fun acc (v : volume) ->
              match acc with
              | Error () -> acc
              | Ok l -> (
                  if v.in_use then (
                    give_up (record_of_volume v) "its volume is in use";
                    acc)
                  else
                    match Owned.classify ~server:t.server ~own_key:(fun _ -> false) (record_of_volume v) with
                    | `Ours o -> (
                        match verdict (judge_of t) idx ~acted (Owned.record o) with
                        | Error () -> Error ()
                        | Ok (Keep why) ->
                            give_up (Owned.record o) ("today's verdict keeps it: " ^ why);
                            acc
                        | Ok (Collect reason) -> Ok ((v.vid, o, reason) :: l))
                    | `Adoptable _ | `Not_ours _ -> acc))
            (Ok []) vs
        in
        match candidates with
        | Error () -> t.log "volumes: a read failed: nothing collected this pass"
        | Ok found ->
            let found = List.rev found in
            let now = t.now () in
            (* Keyed by the volume and its reason: a reason that changes (gone,
               then exported; a head that moves) starts again; one that no
               longer holds is forgotten. *)
            let key (id, _, reason) = (id, reason) in
            let keys = List.map key found in
            Hashtbl.filter_map_inplace (fun k since -> if List.mem k keys then Some since else None) t.collecting;
            let ripe =
              List.filter
                (fun c ->
                  (* A collecting mark (a stop's) served its hold before
                   [Collecting] was written. *)
                let _, o, _ = c in
                if t.gate <> None && collecting_mark idx (Owned.record o) <> None then true
                else
                match Hashtbl.find_opt t.collecting (key c) with
                  | Some since -> now -. since >= t.collect_hold
                  | None ->
                      Hashtbl.replace t.collecting (key c) now;
                      false)
                found
            in
            (* Without the typed collector, a work volume is kept, and
               takes no place among the pass's [max_destroyed]. *)
            let ripe =
              if t.gate <> None then ripe
              else
                List.filter
                  (fun (id, _, reason) ->
                    match reason with
                    | Settled _ ->
                        t.log (Printf.sprintf "%s: no typed collector: kept" id);
                        false
                    | _ -> true)
                  ripe
            in
            (* At most [max_destroyed] attempts a pass. A work volume is
               tried only when the shadow's last pass found its slot
               collectable (or its mark is collecting: a stop's, to finish),
               so that volumes the typed rules hold for good (a cancelled or
               open workstream's, SH-4) neither starve a collectable one nor
               cost a read each pass (coalesce-e8 on cd5b804 and 958333b). *)
            let went = ref 0 in
            List.iter
              (fun ((id, o, reason) as c) ->
                if !went >= max_destroyed then ()
                else if mode = `Report then begin
                  incr went;
                  t.log (Printf.sprintf "would destroy %s's volumes (collection reports only): %s" id (reason_to_string reason))
                end
                else
                  let bare () =
                    incr went;
                    match destroy t.control ~log:t.log reason o with
                    | Ok () -> Hashtbl.remove t.collecting (key c)
                    | Error e -> t.log (Printf.sprintf "%s: %s" id (delete_error e))
                  in
                  match (t.gate, reason, task_of (Owned.record o)) with
                  (* A work volume without the typed collector (a test's
                     reconciler): filtered above; kept. *)
                  | None, Settled _, _ -> ()
                  | None, _, _ -> bare ()
                  | Some _, Settled _, None -> t.log (Printf.sprintf "%s: of no task: kept" id)
                  | Some g, Settled _, Some root when not (g.candidate ~root || collecting_mark idx (Owned.record o) <> None) -> ()
                  | Some g, Settled _, Some root -> (
                      incr went;
                      match g.collect ~root ~destroy:(fun () -> Result.map_error delete_error (destroy t.control ~log:t.log reason o)) with
                      | `Destroyed -> Hashtbl.remove t.collecting (key c)
                      (* Said by the gate, once per volume and reason. *)
                      | `Kept _ -> ()
                      | `Unfinished why -> t.log (Printf.sprintf "%s: the collection unfinished: %s" id why))
                  (* No mark to write: a deleted root's went with it (a
                     person's delete, S1's exception, F5); a visit's volume
                     is never a slot (A6). *)
                  | Some _, Task_gone _, _ ->
                      t.log (Printf.sprintf "%s: no mark: today's verdict alone (%s)" id (reason_to_string reason));
                      bare ()
                  | Some _, Visit_over, _ -> bare ()
                  | Some _, Reset_by _, _ -> t.log (Printf.sprintf "%s: a reset is not the collector's: kept" id))
              ripe)

(** One pass: read both states, compare, act. With [dry_run], only says
    what it would do. *)
(* ---------- A pass, in its steps (xcg7qn0k) ----------

   What a pass decides is pure (classify, desired, plan, acted: values in,
   values out, testable without a control plane); what it does is the
   functions that take [t] (read and refused read; cut_off, execute,
   say_left_alone, after and collect write). Only [pass] changes the
   reconciler's state ([t.reviews], [t.answers]). *)

(* Read: the tasks and the listing of this principal's sandboxes. *)
let read t =
  match
    ( C.tasks t.client t.config.project C.no_filter,
      list t.control ~labels:(labels ~project:t.config.project ~me:t.me ()) )
  with
  | Error (C.Api { status = 401 | 403 | 404; _ } as e), Ok records -> `Cut_off (e, records)
  | Error e, _ ->
      t.log (Format.asprintf "tasks: %a" C.pp_error e);
      `Failed
  | _, Error e ->
      t.log e;
      `Failed
  | Ok views, Ok records -> `Read (views, records)

(* Cut off from the project (SPEC §1.3: removed, made a viewer, disabled,
   its token revoked): nothing it runs there may go on, a turn in
   progress included (forced: Suspendable). Its sandboxes are suspended (kept:
   someone else may take the work over). *)

(* Those it runs: every state but one being deleted, a state not known
   included: the one exception to leaving it alone, since it may be running
   the agent of a principal cut off (a suspension keeps its volumes). *)
let running_cut_off records =
  List.filter
    (fun r ->
      r.suspended = None
      && match r.state with Creating | Running | Paused | Exited | Gone | Unknown _ -> true | Deleting -> false)
    records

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
let stop_cut_off t (r : record) =
  match Suspendable.cut_off ~server:t.server ~project:t.config.project r with
  | None -> `Settled
  | Some s -> (
      let ours = match Owned.classify ~server:t.server ~own_key:(fun _ -> false) r with `Ours o -> Some o | _ -> None in
      match (suspend t.control s, ours) with
      | Ok (), _ ->
          t.log (Printf.sprintf "%s: suspended (cut off)" r.id);
          `Settled
      (* Its outcome logged by [remove]; no field to write: a cut-off
         sandbox is no workstream's of this host's to show. *)
      | Error `Unsupported, Some o -> if Result.is_ok (remove t ~why:"cut off (volumes kept)" o) then `Settled else `May_run
      | Error (`Unfinished _), Some o -> if Result.is_ok (remove t ~keep:true ~why:"cut off, its creation not finished: removed (volumes kept)" o) then `Settled else `May_run
      | Error (`Unsupported | `Unfinished _), None ->
          t.log (Printf.sprintf "%s: cut off, not ours by label: left running" r.id);
          `Not_ours
      | Error (`Failed e), _ ->
          t.log (Printf.sprintf "%s: suspend: %s" r.id e);
          `May_run)

let say_cut_off t why running =
  if running <> [] then t.log (Printf.sprintf "cut off from project %s (%s): suspending its %d sandbox(es)" t.config.project why (List.length running))

(* At once, so many: one that hangs holds no other. If so many hang, the ones
   after them wait for as long as a request may take ([Deadline.sandbox]), so for
   the whole cut-off: they are then among those that may still run. *)
let cut_off_at_once = 8

(* A pass's: what may still run is for the next one. *)
let cut_off ~dry_run t e records =
  let running = running_cut_off records in
  say_cut_off t (Format.asprintf "%a" C.pp_error e) running;
  if not dry_run then Eio.Fiber.List.iter ~max_fibers:cut_off_at_once (fun r -> ignore (stop_cut_off t r)) running

(* The host's, which then stops (pxeh5qns): until nothing may run. *)
module Cut_off = struct
  type left = { listed : bool; may_run : string list; not_ours : string list }

  type request = {
    asked : unit Eio.Promise.t;
    ask : unit Eio.Promise.u;
    left : left Eio.Promise.t;
    answer : left Eio.Promise.u;
    every : float;
    within : float;
  }

  let create ?(every = 5.) ?(within = 300.) () =
    let asked, ask = Eio.Promise.create () and left, answer = Eio.Promise.create () in
    { asked; ask; left; answer; every; within }

  let now c =
    ignore (Eio.Promise.try_resolve c.ask ());
    Eio.Promise.await c.left

  let asked c = Eio.Promise.await c.asked

  let serve ~clock t c =
    drop_old_starts t;
    let left = ref { listed = false; may_run = []; not_ours = [] } in
    let requests = Eio.Semaphore.make cut_off_at_once in
    let request f =
      Eio.Semaphore.acquire requests;
      Fun.protect ~finally:(fun () -> Eio.Semaphore.release requests) f
    in
    let records () = list t.control ~labels:(labels ~project:t.config.project ~me:t.me ()) in
    (* One whose resume has no answer still reads as suspended: suspended
       again, which the control plane does after the resume. *)
    let running l =
      let runs = running_cut_off l in
      List.filter (fun (r : record) -> List.memq r runs || (r.suspended <> None && Hashtbl.mem t.unanswered (`Resume r.id))) l
    in
    (* Each sandbox with its own tries, so that a slow one delays no other's. *)
    let rec stop (r : record) =
      let settled () =
        Hashtbl.remove t.unanswered (`Resume r.id);
        left := { !left with may_run = List.filter (( <> ) r.id) !left.may_run }
      in
      match request (fun () -> stop_cut_off t r) with
      | `Settled -> settled ()
      | `Not_ours ->
          settled ();
          left := { !left with not_ours = r.id :: !left.not_ours }
      | `May_run -> (
          Eio.Time.sleep clock c.every;
          (* Read again: an unanswered suspend may have been done, or the
             sandbox be gone. *)
          match request records with
          | Error e ->
              t.log e;
              stop r
          | Ok l -> ( match List.find_opt (fun (x : record) -> x.id = r.id) (running l) with Some r -> stop r | None -> settled ()))
    in
    (* A create without an answer, not listed yet: stopped once it is. *)
    let rec appear key =
      Eio.Time.sleep clock c.every;
      match request records with
      | Error e ->
          t.log e;
          appear key
      | Ok l -> (
          match List.find_opt (fun (r : record) -> r.key = Some key) l with
          | None -> appear key
          | Some r ->
              left := { !left with may_run = r.id :: List.filter (( <> ) key) !left.may_run };
              stop r)
    in
    let rec first () =
      match records () with
      | Ok l ->
          let running = running l in
          let unlisted =
            Hashtbl.fold
              (fun what _ keys ->
                match what with `Create key when not (List.exists (fun (r : record) -> r.key = Some key) l) -> key :: keys | _ -> keys)
              t.unanswered []
          in
          left := { listed = true; may_run = List.map (fun (r : record) -> r.id) running @ unlisted; not_ours = [] };
          say_cut_off t "its access is gone" running;
          Eio.Fiber.both (fun () -> Eio.Fiber.List.iter stop running) (fun () -> Eio.Fiber.List.iter appear unlisted)
      | Error e ->
          t.log e;
          Eio.Time.sleep clock c.every;
          first ()
    in
    ignore (Coalesce_request.Deadline.within c.within first : unit option);
    ignore (Eio.Promise.try_resolve c.answer !left)
end

(* Classify (pure): whose each sandbox is, once, here: a key ours when it
   is one of our tasks' (a workstream's, or this principal's visit to it).
   With the records ours or adoptable: another server's are not seen at all
   from here on. *)
let classify ~server ~project ~me (views : Task_view.t list) records =
  let own_key k =
    List.exists
      (fun (v : Task_view.t) ->
        let id = v.task.id in
        k = key ~project id || k = review_key ~project ~me id || k = answer_key ~project ~me id)
      views
  in
  let classified = List.map (Owned.classify ~server ~own_key) records in
  let records = List.filter_map (function `Ours o -> Some (Owned.record o) | `Adoptable a -> Some (Owned.Adoptable.record a) | `Not_ours _ -> None) classified in
  (classified, records)

(* At most one note of an outage in that many seconds. *)
let info_floor = 3600.

(* An outage of /v1/info: told once, at most once per [info_floor], with
   its end (the invariant: sandbox.mli). *)
let info_failed t why =
  let o = t.info_outage in
  if not o.failing then begin
    o.failing <- true;
    let now = t.now () in
    o.told <- (match o.last_note with Some at -> now -. at >= info_floor | None -> true);
    if o.told then begin
      o.last_note <- Some now;
      post t Entry.Project Entry.Message
        (Printf.sprintf
           "**The control plane's /v1/info cannot be read** (%s): this host creates no sandbox until it can. Said once an outage, at most once an hour; the host's log has each pass."
           why)
    end
  end

let info_read t =
  let o = t.info_outage in
  if o.failing then begin
    o.failing <- false;
    t.log "the control plane's /v1/info is readable again";
    if o.told then post t Entry.Project Entry.Message "**The control plane's /v1/info is readable again:** sandboxes are created.";
    o.told <- false
  end

(* Refused before creating anything when the control plane says its
   egress is open; checked on every pass, as it may change. "hosts"
   is only the least any sandbox gets: each is then created with
   egress.require, which the control plane checks for it. *)
let refused t =
  match (t.refused, Ceiling.image t.config.settings) with
  | (Some _ as r), _ -> r
  (* The image is outside the operator's ceiling (d1pma4vc): as long as
     the profile names it, nothing is created. *)
  | None, Error why -> Some why
  | None, Ok _ -> (
      match egress t.control with
      | Ok announced -> (
          info_read t;
          match announced with
          (* The control plane's policy (GET /v1/info): "hosts" too limits it. *)
          | Some e when not (egress_ok t (Control_plane.Egress.of_string e) || e = "hosts") ->
              Some (refusal (Control_plane.Egress.of_string e))
          | _ -> None)
      | Error e ->
          t.log e;
          info_failed t e;
          Some e)

type desired_state = {
  tasks : (Sandbox_rules.slot * desired) list;  (** what the plan makes the sandboxes match, by slot *)
  reviews : Id.t list;  (** the review visits wanted *)
  answers : Id.t list;  (** the answer visits wanted *)
}

(* Desired (pure, given its predicates): the tasks wanted, and how. [code]
   is asked only when a done task's unexported work would keep a
   sandbox. *)
let desired ?(shadow_hold = fun _ ~suspended:_ -> Shadow.Free) ?sweep ~me ~busy ~attached ~ended ~expects_push ~code idx records =
  (* The pass's index: every workstream question over its views. *)
  let views = Workstreams.views idx in
  let exists s = List.exists (fun r -> Sandbox_rules.slot_of r = Some s) records in
  (* One sandbox per workstream, keyed by its root; a sandbox whose
     root's session is still open, or in which an earlier run's turn is
     awaited, stays, even with nothing open left. Stays: none is made for
     that alone (the turn is awaited up to 30 minutes, its sandbox gone or
     not). *)
  let wanted =
    List.map
      (fun (r, members) ->
        let slot = Sandbox_rules.work r in
        (slot, desired_ws ~busy:(busy r) ~attached:(attached slot && exists slot) ~me members))
      (workstreams idx)
  in
  (* The visits (SPEC §10.4, Reviews; Questions on others' tasks): a
     sandbox each, while it owes the verdict or the answer (or a turn
     runs there), unless the host gave that visit up. *)
  let live id = match Id.Map.find_opt id views with Some v -> not (ended v) | None -> false in
  (* One visit sandbox per task at a time, never standing in for the
     other kind: a review is not wanted while the task's answer
     sandbox is there, nor an answer while its review sandbox is (no
     longer wanted itself, that one goes once its session ends; then
     the other is made, and seeded for what it is). *)
  let with_record kind = List.filter_map (fun r -> if kind r then task_of r else None) records in
  let answer_recs = with_record is_answer and review_recs = with_record is_review in
  let none_of l id = not (List.exists (Id.equal id) l) in
  (* A review's round is in its slot and its key (s1f4mb1t): another round's
     sandbox, left by a host that was down or whose deletion failed, is not
     wanted, and goes with its volumes once nothing is open in it
     ([attached]); this round's is made beside it. *)
  let round id = Option.map (fun (v : Task_view.t) -> v.task.round) (Id.Map.find_opt id views) in
  let reviews = List.filter (fun id -> live id && none_of answer_recs id) (reviewing ~expects_push ~me views) in
  (* A review it does covers the question; one given up is [ended]
     above, and its question turned back with no visit. *)
  let answers =
    List.filter (fun id -> live id && none_of review_recs id) (answering ~review_runs:(Owed.reviews ~expects_push ~me) ~me views)
  in
  let wanted =
    wanted
    @ List.map (fun task -> ({ Sandbox_rules.purpose = Review (round task); task }, Running)) reviews
    @ List.map (fun task -> ({ Sandbox_rules.purpose = Answer; task }, Running)) answers
  in
  (* An existing workstream sandbox with work to export is kept running by
     SH-1 below (shadow_hold): since 80f2dfbq's B2b-1 the typed comparison
     decides every export, and its slot is not releasable while one is
     due. The rule that held it on host.export unset (0s9a39pm, kx9s2vhk)
     is gone with it: that field is read for no decision. A sandbox made
     again on its kept volume for an export (W-3) or a comparison (U-2) is
     the sweep's (B2b-2a), below. *)
  let tasks =
    wanted
    @ List.filter_map
        (fun rec_ ->
          match Sandbox_rules.slot_of rec_ with
          | Some s when attached s && not (List.mem_assoc s wanted) -> Some (s, Running)
          | _ -> None)
        records
  in
  (* Step 3.0's shadow (7a). SH-1: a workstream's sandbox that exists is
     kept running while its slot is not releasable (not read since its
     last turn with nothing of this host's left to write, export or mark),
     whatever today's rule wants of it. A suspended one not judged yet is
     left so, unless today's rule wants it running. SH-2: the sweep's slot is
     made, on its kept volume, to be read. *)
  let held (s : Sandbox_rules.slot) d =
    match List.find_opt (fun r -> Sandbox_rules.slot_of r = Some s) records with
    | Some r when s.purpose = Work -> (
        match (shadow_hold s.task ~suspended:(r.Control_plane.suspended <> None), d) with
        | Shadow.Hold, _ | As_it_is, Some Running -> Some Running
        | As_it_is, (Some (Suspended | Absent) | None) -> Some Suspended
        | Free, d -> d)
    | _ -> d
  in
  let tasks =
    List.filter_map (fun (s, d) -> Option.map (fun d -> (s, d)) (held s (Some d))) tasks
    @ List.filter_map
        (fun rec_ ->
          match Sandbox_rules.slot_of rec_ with
          | Some s when not (List.mem_assoc s tasks) -> Option.map (fun d -> (s, d)) (held s None)
          | _ -> None)
        records
  in
  let tasks =
    match sweep with
    | Some r when not (List.mem_assoc (Sandbox_rules.work r) tasks) -> tasks @ [ (Sandbox_rules.work r, Running) ]
    | _ -> tasks
  in
  { tasks; reviews; answers }

(* Left alone by the plan (paused outside control, a state not known):
   said once per sandbox and state. *)
let say_left_alone t records =
  List.iter
    (fun (r : Control_plane.record) ->
      if Sandbox_rules.condition r = `Left_alone then begin
        let k = r.id ^ "\000" ^ Control_plane.State.to_string r.state in
        if not (Hashtbl.mem left_alone_said k) then begin
          Hashtbl.replace left_alone_said k ();
          t.log
            (Printf.sprintf "%s: %s%s: left alone (not recreated, not suspended; removed only when its task is gone)" r.id
               (Control_plane.State.to_string r.state)
               (if r.suspended = None then "" else ", suspended"))
        end
      end)
    records

(* The starts that failed, against the listing (6qbky6sc): forgotten once the
   sandbox runs (an answer may have been lost), is no longer wanted, is gone
   (a person's reset: the next one made at once), or is another. *)
let settle_starts t ~tasks records =
  Start_hold.keep t.starts (fun slot start ->
      List.assoc_opt slot tasks = Some Running
      &&
      match (start, List.find_opt (fun r -> Sandbox_rules.slot_of r = Some slot) records) with
      | Create, None -> true
      | Resume { made }, Some r -> Option.equal String.equal made r.created && r.suspended <> None
      | Create, Some _ | Resume _, None -> false)

(* Acted (pure): the tasks the plan acts on: no volume of theirs is
   collected in the same pass. By task, not slot (twfe5hap, row 11): an
   action on one of a task's sandboxes keeps the volumes of all of them
   for that pass, which only ever keeps more, never less. *)
let acted actions =
  Id.Set.of_list
    (List.filter_map
       (function
         | Create t | Recreate (t, _, _) | Refuse_egress (t, _, _) | Suspend (t, _) | Resume (t, _) -> Some t.Sandbox_rules.task
         (* Nothing done to the sandbox (the sponsor told, once): the pass
            settles its task's state and judges its volumes as for any
            other. *)
         | Persists _ -> None
         | Remove o -> task_of (Owned.record o))
       actions)

(* A visit sandbox's problems (fzjz78pg): no told mark on another's task
   (Told.visitor_key), so said on the visited task once per host run, by
   its task and round (a new round says a standing problem again), from
   [t.visit_said]. At most [Told.problems_max] of the record's tracked, and
   as many kept said: past it, the oldest not standing now go first (at
   worst a problem said again, never one said no more). Clearing is not
   said: a visit ends with its round. *)
let report_visit t ?refused (kind : [ `Review | `Answer ]) (v : Task_view.t) (r : record) =
  let max = Hosted.Told.problems_max in
  let key = (v.task.id, v.task.round) in
  let said = Option.value (Hashtbl.find_opt t.visit_said key) ~default:[] in
  let r = with_not_seeded t ~standing:(fun _ -> false) (without_early ~standing:(fun k -> List.mem k said) r) in
  let tracked = List.filteri (fun i _ -> i < max) r.problems in
  let current = List.map (fun p -> p.pkey) tracked in
  let appeared = List.filter (fun p -> not (List.mem p.pkey said)) tracked in
  let whose =
    match kind with
    | `Review -> Printf.sprintf "the review of %s (round %d)" (Id.to_string v.task.id) v.task.round
    | `Answer -> Printf.sprintf "the answer on %s" (Id.to_string v.task.id)
  in
  List.iter (fun p -> say_appeared t ~on:v.task.id ~whose ?refused p) appeared;
  let said = said @ List.map (fun p -> p.pkey) appeared in
  let excess = List.length said - max in
  let said =
    if excess <= 0 then said
    else
      let rec drop n = function
        | k :: rest when n > 0 && not (List.mem k current) -> drop (n - 1) rest
        | k :: rest -> k :: drop n rest
        | [] -> []
      in
      drop excess said
  in
  if appeared <> [] then Hashtbl.replace t.visit_said key said

(* After the actions: what the pass still says or clears. *)
let after t idx ~reassigned ~refused ~tasks ~acted records =
  let views = Workstreams.views idx in
  (match refused with
  | Some why when t.refused = None && not (String.starts_with ~prefix:"control plane" why) ->
      (* Workstreams that should run and have no sandbox. *)
      List.iter
        (fun ((s : Sandbox_rules.slot), d) ->
          if d = Running && not (List.exists (fun rec_ -> Sandbox_rules.slot_of rec_ = Some s) records) then
            Option.iter (fun v -> refuse t v why)
              (if s.purpose = Work then Workstreams.carrier idx s.task else Id.Map.find_opt s.task views))
        tasks
  | _ -> ());
  (* The sandboxes' problems, by the invariant (sandbox.mli, fzjz78pg): a
     work sandbox's on its workstream's carrier, and the host's own
     ([reassigned], from say_root_reassigned): the field written once a
     task. *)
  let reported =
    List.filter_map
      (fun rec_ ->
        match Sandbox_rules.slot_of rec_ with
        | Some s when s.purpose = Work -> (
            match Workstreams.carrier idx s.task with Some v when Handle.equal v.task.owner t.me -> Some (v, rec_) | _ -> None)
        | _ -> None)
      records
  in
  let recs = List.map (fun ((v : Task_view.t), rec_) -> (v.task.id, report_problems t ?refused v rec_)) reported in
  (* A task of ours that carries its workstream no more (its root ours
     again, or itself closed, moved, or before another member in the
     order): the problems it was told moved with the carrying, and were not
     fixed. Their marks taken back without a word; the new carrier says
     them once. *)
  let carrying = List.map (fun ((v : Task_view.t), _) -> v.task.id) reported in
  let moved =
    Id.Map.fold
      (fun id (v : Task_view.t) acc ->
        if Handle.equal v.task.owner t.me && not (List.exists (Id.equal id) carrying) then
          let keys = List.filter (fun k -> not (is_reassigned_key k)) (told_problems v) in
          let carries = match Workstreams.carrier idx (Sandbox_rules.root_of idx id) with Some c -> Id.equal c.task.id id | None -> false in
          if keys <> [] && not carries then begin
            t.log (Printf.sprintf "%s: carries its workstream no more: its sandbox problems' marks taken back (%d)" (Id.to_string id) (List.length keys));
            List.iter (tell_problem t v false) keys;
            (id, []) :: acc
          end
          else acc
        else acc)
      views []
  in
  write_problems t views ~recs:(recs @ moved) ~reassigned;
  (* A visit's sandbox: its problems on the visited task, once a run. *)
  let visiting =
    List.filter_map
      (fun rec_ ->
        let visit kind task =
          Option.iter (fun v -> report_visit t ?refused kind v rec_) (Id.Map.find_opt task views);
          Some task
        in
        match Sandbox_rules.slot_of rec_ with
        (* Another round's, still to go (s1f4mb1t): not this round's to say. *)
        | Some { purpose = Review r; task } when r <> Option.map (fun (v : Task_view.t) -> v.task.round) (Id.Map.find_opt task views) -> None
        | Some { purpose = Review _; task } -> visit `Review task
        | Some { purpose = Answer; task } -> visit `Answer task
        | Some { purpose = Work; _ } | None -> None)
      records
  in
  (* A visit whose sandbox is gone (its visit over): its memory dropped,
     so the table holds only the visits running (coalesce-e8 on ef757a9).
     A sandbox made again for the same round says a standing problem once
     more: the trade-off already made for a restart. *)
  Hashtbl.filter_map_inplace (fun (task, _) said -> if List.exists (Id.equal task) visiting then Some said else None) t.visit_said;
  (* host.sandbox is a display field (80f2dfbq, B6; Ilias's 2(a)):
     the reads of it below decide only what it shows (stale states
     cleared, the carrier's set from the record), never an action on a
     sandbox; what was said is the told marks' (B4c-2).
     A record readable again (control's version caught up, or the record
     mended): [unreadable] ends here, as no create will clear it
     (coalesce-4c). The field its state gives: running, suspended (paused
     by a suspension), or none, for a state an action of the next pass
     sees to (an action of this pass set it already). *)
  List.iter
    (fun (rec_ : Control_plane.record) ->
      (* The task's field speaks of its workstream's sandbox only. *)
      match Option.bind (Sandbox_rules.slot_of rec_) (fun s -> if s.purpose = Work then Id.Map.find_opt s.task views else None) with
      | Some v when Host_fields.Sandbox_state.is v (Some Unreadable) && not (Id.Set.mem v.task.id acted) -> set_field t v (record_field rec_)
      | _ -> ())
    records;
  (* The carrier moves (its first member done or gone, the next one
     carries it): the field off any task of ours that does not carry its
     root's state. On the carrier, its record's half ([record_field]):
     running or suspended, rewritten whenever it differs (empty, or the
     other one: a sandbox paused or resumed outside the host, an action's
     early write gone wrong), so that it never drifts for good; a problem
     state is left to its own writers, and a root acted on this pass to
     its action's write. *)
  List.iter
    (fun (rec_ : Control_plane.record) ->
      match Sandbox_rules.slot_of rec_ with
      | Some { purpose = Work; task = root } -> (
          match Workstreams.carrier idx root with
          | Some c when not (Id.Set.mem root acted) -> (
              match (Host_fields.Sandbox_state.get c, record_field rec_) with
              | (None | Some (Running | Suspended)), (Some _ as want) when not (Host_fields.Sandbox_state.is c want) -> set_field t c want
              (* A start that failed, over (6qbky6sc): it runs, or is set aside
                 and no longer wanted running. *)
              | Some Failed, (Some state as now)
                when match List.assoc_opt (Sandbox_rules.work root) tasks with
                     | Some Running -> state = Running
                     | Some Suspended -> state = Suspended
                     | Some Absent | None -> false ->
                  set_field t c now
              | _ -> ())
          | _ -> ())
      | _ -> ())
    records;
  Id.Map.iter
    (fun id (v : Task_view.t) ->
      let root = Workstreams.root_of idx id in
      if
        Handle.equal v.task.owner t.me
        && (not (Id.equal root id))
        && (not (Host_fields.Sandbox_state.is v None))
        && not (match Workstreams.carrier idx root with Some c -> Id.equal c.task.id id | None -> false)
      then set_field t v None)
    views;
  (* A task whose sandbox went away for a reason no action covers
     (its task was reassigned and the record is gone) keeps no stale
     state. *)
  Id.Map.iter
    (fun id (v : Task_view.t) ->
      if
        (not (Host_fields.Sandbox_state.is v None))
        (* The sandbox the field speaks of: its root's (a member carries
           it for a root known only by a pin, twfe5hap), not the task's. *)
        && (let root = Workstreams.root_of idx id in
            Option.value (List.assoc_opt (Sandbox_rules.work root) tasks) ~default:Absent = Absent
            && not (List.exists (fun r -> Sandbox_rules.slot_of r = Some (Sandbox_rules.work root)) records))
        && Handle.equal v.task.owner t.me
      then set_field t v None)
    views

let pass ?(dry_run = false) t =
  Push_expected.refresh t.push;
  (* The server's sizes, at each pass (vebfwbj9): a server restarted with
     others is followed from the next one. Unread: the last ones kept. *)
  (match C.server_sizes t.client with
  | Ok s ->
      t.sizes <- s;
      t.sizes_error <- None
  | Error e ->
      (* Said once per error, not every pass. *)
      let m = Format.asprintf "%a" C.pp_error e in
      if t.sizes_error <> Some m then begin
        t.sizes_error <- Some m;
        t.log (Printf.sprintf "the server's sizes: %s (the last ones kept)" m)
      end);
  match read t with
  | `Cut_off (e, records) -> cut_off ~dry_run t e records
  | `Failed -> ()
  | `Read (views, records) ->
      let classified, records = classify ~server:t.server ~project:t.config.project ~me:t.me views records in
      let refused = refused t in
      let views = List.fold_left (fun m (v : Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty views in
      (* One index of this pass's views (twfe5hap), for the plan and the
         collector alike. *)
      let idx = Workstreams.index ~me:t.me views in
      let d =
        let mark_turn r = Option.bind (Id.Map.find_opt r views) (fun (v : Task_view.t) -> Option.map (fun (s : Hosted.slot) -> s.turn) v.task.hosted.slot) in
        let shadow_hold r ~suspended = match t.gate with Some g -> g.keep ~root:r ~turn:(mark_turn r) ~suspended | None -> Shadow.Free in
        let sweep = Option.bind t.gate (fun g -> g.sweep ()) in
        desired ~shadow_hold ?sweep ~me:t.me ~busy:t.busy ~attached:t.attached ~ended:t.ended ~expects_push:(Push_expected.expects t.push)
          ~code:t.code idx records
      in
      (* The reconciler's state, set here only. *)
      t.reviews <- Id.Set.of_list (d.reviews @ List.filter_map (fun r -> if is_review r then task_of r else None) records);
      t.answers <- Id.Set.of_list (d.answers @ List.filter_map (fun r -> if is_answer r then task_of r else None) records);
      say_left_alone t records;
      (* Problems are acted on by the host only (it keeps the recreate log
         across runs: [t.acts_on_problems]); a dry run says what it would
         do. *)
      let problems = if t.acts_on_problems || dry_run then Some (problems_rules t) else None in
      settle_starts t ~tasks:d.tasks records;
      let starts = { Sandbox_rules.waits = Start_hold.waits t.starts; failures = Start_hold.failures t.starts } in
      let actions = plan ?problems ~starts ~can_create:(refused = None) ~tasks:d.tasks classified in
      let actions = List.filter (fun a -> not (held_by_reset t idx a)) actions in
      let acted = acted actions in
      if dry_run then begin
        Option.iter (fun why -> t.log ("creating nothing: " ^ why)) refused;
        List.iter (fun a -> t.log (Format.asprintf "would %a" pp_action a)) actions;
        collect ~mode:(if t.collect_mode = `Off then `Off else `Report) t idx ~acted
      end
      else begin
        List.iter (execute t idx) actions;
        let reassigned = say_root_reassigned t idx in
        after t idx ~reassigned ~refused ~tasks:d.tasks ~acted records;
        (* Kept volumes, after the plan, on a fresh listing. *)
        collect ~mode:t.collect_mode t idx ~acted
      end

(* The sink: escaped and bounded, one line (a837m2e8). *)
let default_log = Log_text.sink ~prefix:"coalesce agent sandboxes: "

(** Reconcile until killed (or once, with [once]). [wake] (capacity 1)
    lets the caller ask for a pass; [busy] and [attached] say which tasks
    have a session in a turn, or open (see {!desired}). *)
(* [collecting]: the memory of collectable volumes, for a caller that runs
   single passes ([once]) and wants it kept across them (tests); a run
   otherwise keeps its own. *)
let run ?gate ?(collect = `Off) ?(collect_hold = hold) ?collecting ?visit_said ?info_outage ?recreates ?(log = default_log) ?(once = false) ?(dry_run = false) ?(busy = fun _ -> false) ?(attached = fun _ -> false) ?(code = fun () -> false) ?(ended = fun _ -> false) ?(code_in = fun ~root:_ _ -> Seed_hold.Not_known) ?(held_said = 600.) ?(start_waits = Start_hold.default_waits) ?push ?wake ?current ?cut_off ?(start_takes = 600.) ~sw ~clock ~client ~control config =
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
  let acts_on_problems = recreates <> None in
  let recreates = match recreates with Some r -> r | None -> Recreate_log.create ~file:None ~log in
  let t = { now = (fun () -> Eio.Time.now clock); config; server; client; poster; control; me; busy; attached; code; push; unanswered = Hashtbl.create 4; start_takes; refused = None; reviews = Id.Set.empty; answers = Id.Set.empty; ended; collect_mode = collect; collect_hold; collecting; recreates; starts = Start_hold.create ~now:(fun () -> Eio.Time.now clock) ~waits:start_waits; again = false; acts_on_problems; sizes = Sizes.default; sizes_error = None; code_in; held_said; visit_said = (match visit_said with Some v -> v | None -> Hashtbl.create 4); info_outage = (match info_outage with Some o -> o | None -> info_outage_create ()); log; gate } in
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
               | Live.Revision r when wakes ~me r ->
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
      (* Before every pass, one that reads nothing too: a wait that ends while
         it runs brings the next one, once. *)
      let since = t.now () in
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
      (* The next one: at once if this one asks for it, else at a poke, or
         when a failed start may be tried again (6qbky6sc). *)
      if t.again then t.again <- false
      else begin
        match Start_hold.next t.starts ~since with
        | None -> Eio.Stream.take wake
        | Some wait -> Eio.Fiber.first (fun () -> Eio.Stream.take wake) (fun () -> Eio.Time.sleep clock wait)
      end;
      loop ()
    in
    (* Cut off by the host: the pass under way ends first, its request perhaps
       one that hangs. What it wanted was decided for an agent that has no
       rights any more, and beside the cut-off it would resume what that
       suspends. *)
    match cut_off with
    | None -> loop ()
    | Some c ->
        Eio.Fiber.first loop (fun () -> Cut_off.asked c);
        Cut_off.serve ~clock t c
  end

module For_tests = struct
  let classify = classify
  let acted = acted
end
