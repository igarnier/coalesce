(* The agent host's agents in sandboxes (SPEC §10.4, Sessions in sandboxes):
   one link per workstream, to the agent of its sandbox, attached on demand
   in the background; the project's code seeded into the sandbox and kept
   up to date. Over an explicit context: what the host does with a link's
   sessions are its functions. *)

open Coalesce_core
open Coalesce_api
open V1

type ctx = {
  control : Control_plane.control;
  connect : log:(string -> unit) -> state:Attach.State.t -> Attach.config -> (Attach.t, Attach.ending) result;
      (** a channel to a sandbox's agent through its relay ({!Attach.connect}) *)
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  sw : Eio.Switch.t;
  epochs : Epoch.generator;  (** the run's: each attach takes its own *)
  me : Handle.t;
  server : string option;  (** the server's identity: whose sandboxes are ours (Control_plane.Owned) *)
  project : string;
  tasks : unit -> (Task_view.t Id.Map.t, string) result;
      (** the project's tasks, read now. What decides a sandbox's code reads
          them once, and not read is not "none" (rtfvdnq5) *)
  views : unit -> Task_view.t Id.Map.t;  (** the same, none if not read *)
  may_be_in_turn : Id.t -> bool;  (** the reconciler's question (no suspension mid-turn) *)
  code : unit -> Code.t option;  (** the project's mirror, if it has code *)
  expects_push : Task_view.t -> bool;  (** a host will push the task's round ({!Push_expected}) *)
  open_acp : task:Id.t -> conn:string -> epoch:Epoch.t -> send:(Yojson.Safe.t -> unit) -> receive:(unit -> Yojson.Safe.t option) -> on_gone:(unit -> unit) -> Acp.t;
      (** the ACP client over a new channel, with the host's callbacks; its
          request ids carry the attach's [epoch], so that a late answer to
          an earlier attach's request is never taken for this one's *)
  prepare : root:Id.t -> purpose:Sandbox_rules.purpose -> conn:string -> unit;
      (** before a channel's first message: the tools of the workstream's
          sessions registered (a relay replays their calls at once), an
          earlier run's turns over if [conn] is another agent *)
  on_link_end : root:Id.t -> ended:Sessions.ending -> Sessions.link -> string -> unit;
      (** the link is over (already marked so and forgotten), how, and why:
          what becomes of its sessions *)
  on_no_agent : root:Id.t -> purpose:Sandbox_rules.purpose -> unit;
      (** an attach found the sandbox's agent exited, or not there: no link
          was made, so no {!on_link_end} says so *)
  held_wait : float * float;
      (** after an attach held by its seed, the wait before the next: the
          first and the longest ({!Seed_hold.create}) *)
  on_attached : unit -> unit;  (** an agent became reachable *)
  log : string -> unit;
}

let read_tasks ctx = Result.map_error (fun e -> "the project's tasks cannot be read: " ^ e) (ctx.tasks ())

(* What a sandbox is for: sessions of one kind (its own work, one round's
   review, an answer), as its labels and key say. One never stands in for
   another (Sandbox.pass), nor a round's review for the next one's
   (s1f4mb1t). *)
let purpose_of = Sandbox_rules.purpose_of

(* Keyed by slot (twfe5hap, row 11): a sandbox's purpose and its root. A
   task may have two of this host's live at once (its workstream's, and a
   review's or an answer's of the same task); the slot of a session's
   sandbox comes from the asking session's own kind, never from what its
   root happens to be for this host. *)
type slot = Sandbox_rules.purpose * Id.t

type t = {
  ctx : ctx;
  links : (slot, Sessions.link) Hashtbl.t;
  sandbox_of : (slot, string) Hashtbl.t;  (** a live link's sandbox, by id: set as it is handed out *)
  attached : (slot, Attach.t) Hashtbl.t;  (** a live link's attach, with it *)
  code_locks : (slot, Eio.Mutex.t) Hashtbl.t;
      (** a sandbox's code changed by one fiber at a time (ckp0nwm0): the
          attach's and the follow's seeds, and the gate's {!owed_in} *)
  fetched_absent : (Id.t * string, unit) Hashtbl.t;
      (** (task, head): a head the board records pushed that the mirror's
          branch lacked after a fetch that answered (merged, deleted,
          moved at the forge): not fetched for again this run *)
  attaching : (slot, unit) Hashtbl.t;
  seed_hold : slot Seed_hold.t;  (** what its attaches found of the code in each sandbox (53fz0s4n) *)
  states : (string, Attach.State.t) Hashtbl.t;
      (** each sandbox's, by id, for the run (Attach.State): never
          dropped, as few as the run's sandboxes; one made again under the
          same id is another agent process, which its first hello says *)
}

let create ctx =
  {
    ctx;
    links = Hashtbl.create 8;
    sandbox_of = Hashtbl.create 8;
    attached = Hashtbl.create 8;
    code_locks = Hashtbl.create 8;
    fetched_absent = Hashtbl.create 8;
    attaching = Hashtbl.create 4;
    seed_hold =
      (let first, longest = ctx.held_wait in
       Seed_hold.create ~now:(fun () -> Eio.Time.now ctx.clock) ~first ~longest);
    states = Hashtbl.create 8;
  }

(* The slot's code lock (ckp0nwm0): two imports of one ref racing on the
   control plane may fail one, which a prompt's gate would say on the
   board for nothing. Read-only use: an exception releases it. *)
let with_code_lock t slot f =
  let m =
    match Hashtbl.find_opt t.code_locks slot with
    | Some m -> m
    | None ->
        let m = Eio.Mutex.create () in
        Hashtbl.replace t.code_locks slot m;
        m
  in
  Eio.Mutex.use_ro m f

let state_of t id =
  match Hashtbl.find_opt t.states id with
  | Some s -> s
  | None ->
      let s = Attach.State.create () in
      Hashtbl.replace t.states id s;
      s

(* A task's sandboxes this server may use: its own, or made before the
   label under the task's keys; never another server's (bcne8w4x). *)
let sandboxes ctx task = Control_plane.of_task ctx.control ~server:ctx.server ~project:ctx.project ~me:ctx.me task

(* Over the views as they are now: an index built for this question, and
   dropped with it. *)
let index ctx = Workstreams.index ~me:ctx.me (ctx.views ())
let root_of ctx task = Sandbox_rules.root_of (index ctx) task

(* What the task's sandbox is for: its own work (a task of its own, or one
   it cannot see); for another's (a visit), what is owed there now (a
   review it does, SPEC §10.4, Reviews; a question it owes, Questions on
   others' tasks), or nothing. Not whether it should run. *)
let purpose_in ~expects_push ~me (views : Task_view.t Id.Map.t) task : Sandbox_rules.purpose option =
  match Id.Map.find_opt task views with
  | Some v when not (Handle.equal v.task.owner me) ->
      if Owed.reviews ~expects_push ~me v then Some (Review (Some v.task.round))
      (* The reconciler's rule (a review it does covers the question). *)
      else if Owed.owes_answer ~review_runs:(Owed.reviews ~expects_push ~me) ~me (fun i -> Id.Map.find_opt i views) v then Some Answer
      else None
  | _ -> Some Work

let purpose ctx task = purpose_in ~expects_push:ctx.expects_push ~me:ctx.me (ctx.views ()) task

(* Whether a sandbox for [purpose] should run now: a workstream's, as its
   desired state says; a visit's, while owed (its purpose says so). *)
let should_run ctx task (purpose : Sandbox_rules.purpose) =
  match purpose with
  (* A turn in it, this run's or an earlier one's still awaited, whatever
     its tasks' status (done: q54awap0): the agent's coalesce tools go
     through the host, so without a link a call of one never ends, nor its
     turn. *)
  | Work when ctx.may_be_in_turn task -> true
  | Work -> (
      match List.assoc_opt task (Sandbox_rules.workstreams (index ctx)) with
      | Some members -> Sandbox_rules.desired_ws ~me:ctx.me members = Sandbox_rules.Running
      | None -> false)
  | Review _ | Answer -> true

(* Running only: creating, paused, or a state not known, is not it; nor is
   a sandbox of another purpose for the task. *)
let fits purpose (r : Control_plane.record) = Control_plane.State.is_running r.state && purpose_of r = purpose

(* The task's sandbox for [purpose], once running, if it should run: waits
   a while for the reconciler to create it (a sandbox of another purpose
   for the task is not it). *)
let running ctx task purpose =
  let fits = fits purpose in
  let rec wait n =
    match sandboxes ctx task with
    | Ok rs when List.exists fits rs -> List.find_opt fits rs
    | r ->
        (match r with Error e -> ctx.log e | Ok _ -> ());
        if n = 0 then None
        else (
          Eio.Time.sleep ctx.clock 2.;
          wait (n - 1))
  in
  if should_run ctx task purpose then wait 60 else None

(* The project's code (SPEC §10.4, Code) in a sandbox: the base branch, kept
   up to date; for a review, the reviewed branch, checked out to read. *)
(* What a seed could not do. The link is not handed out (1zqf8d7w) when its
   sandbox's git state could not be read, or its code could not be given and
   it did not hold it already ([due]: the mirror's fetch is what failed, and
   in how many seconds it is tried again). It is when only a branch owed
   beside the code (a member's or a prerequisite's pushed work) was not
   brought in: the gate before each prompt holds for it, and says so
   ({!owed_in}, 53fz0s4n). *)
type held = No_status of string | Not_seeded of { checkout : string; why : string; due : float option } | Owed of string

let held_to_string = function
  | No_status e -> "its sandbox's git state cannot be read (" ^ e ^ "): its code cannot be told in it"
  | Not_seeded { checkout; why; _ } -> Printf.sprintf "its code is not in its sandbox yet (%s, with the base beside it): %s" checkout why
  | Owed e -> "a branch owed to its sandbox (a member's or a prerequisite's pushed work) is not in it yet: " ^ e

(* What a session needs in its sandbox (1zqf8d7w, coalesce-52): the branch
   it works on checked out (a local branch) and the base under upstream/,
   whatever the kind: its own work, a review, an answer. A repository
   alone is not it (a first import done, the base's failed). *)
let holds_code ~base ~checkout (g : Control_plane.git_state option) =
  match g with Some g -> List.mem_assoc base g.upstream && List.mem_assoc checkout g.branches | None -> false

(* Every branch a workstream's sandbox is owed beside its checkout
   (twfe5hap, esvbg7a3): each member's pushed work, the root's too if it is
   ours (hwxkwtg1: it may have been pushed further from elsewhere), and the
   pushed branch of each task a member depends on (the instructions
   say to start a subtask from it) that is not itself a member, whatever
   its owner and status: a member with an open prerequisite is not ready,
   so no session starts from it yet. And, of our closed tasks of the same
   root, those whose push was refused as not on top of what others pushed, or
   by the repository: their agent is told to merge that work, and that it is
   there ([Code.kept_pushed], coalesce-aa on 0d2dd12). Each with what it is,
   for the log, and its task. *)
let owed_set ctx ~views root =
  let idx = Workstreams.index ~me:ctx.me views in
  let ms = Workstreams.members idx root in
  let members = List.filter_map (fun (m : Task_view.t) -> if Id.equal m.task.id root then None else Some m.task.id) ms in
  let refused =
    Id.Map.fold
      (fun id (v : Task_view.t) acc ->
        match v.task.hosted.work with
        | Refused { refusal = Ours _ | Repositorys _; _ }
          when Handle.equal v.task.owner ctx.me && (not (Owed.open_ v)) && (not (Id.equal id root)) && Id.equal (Workstreams.root_of idx id) root ->
            id :: acc
        | _ -> acc)
      views []
    |> List.rev
  in
  let members = members @ refused in
  let member_ids = Id.Set.of_list (root :: members) in
  let own_root = match Id.Map.find_opt root views with Some (v : Task_view.t) when Handle.equal v.task.owner ctx.me -> [ root ] | _ -> [] in
  let deps =
    List.fold_left (fun acc (m : Task_view.t) -> Id.Set.union acc m.task.depends_on) Id.Set.empty ms
    |> fun s -> Id.Set.diff s member_ids |> Id.Set.elements
  in
  List.map (fun m -> ("its pushed work", m)) (own_root @ members) @ List.map (fun d -> ("a prerequisite's pushed work", d)) deps

(* The sandbox's own branches, by name: their heads. *)
let local_in (state : Control_plane.git_state option) name = Option.bind state (fun g -> List.assoc_opt name g.branches)

(* One owed branch into the sandbox, under upstream/, which is the host's
   to move: imported when missing, and brought to the mirror's head when
   it differs (pushed again since: reopened, fixed), so that an
   upstream/coalesce/<t> absent means "not pushed", never "not brought in
   yet", or that the sandbox's own branch of that name has it. Such a branch
   ([local]) is the sandbox's source only as far as it holds what was pushed:
   another may have pushed it further (hwxkwtg1). One once in follows the
   mirror all the same, as a task that depends on it starts from it. Not when
   [skip]: the branch just checked out, which [local] does not show yet. *)
let bring_in ctx c ~import ~root ~views ~upstream ~local ~skip what task =
  let ( let* ) = Result.bind in
  let b = Code.Task_branch.of_task task in
  let name = (b :> string) in
  if skip name then Ok ()
  else
    let* pushed = Result.map_error (fun e -> name ^ ": " ^ e) (Code.has_branch c b) in
    if not pushed then Ok ()
    else
      let* tip = Result.map_error (fun e -> name ^ ": " ^ e) (Code.tip ~branch:b c) in
      match List.assoc_opt name (Option.value upstream ~default:[]) with
      | Some h when h = tip -> Ok ()
      | None
        when match local name with
             | Some l -> Earlier_work.standing c ~me:ctx.me (Id.Map.find_opt task views) ~local:l ~pushed:tip = Has_it
             | None -> false ->
          Ok ()
      | had ->
          let* () = Result.map_error (fun e -> name ^ ": " ^ e) (Code.import_branch c ~import ~branch:b) in
          ctx.log
            (Printf.sprintf "%s: %s, %s, %s its sandbox" (Id.to_string root) name what
               (if had = None then "in" else "brought up to date in"));
          Ok ()

(* [Ok ()]: seeded, the link may be handed out (and with [Owed]: above). A
   fetch of the mirror that fails is logged, and the sandbox is seeded from
   the mirror as it is (the host's copy of the base): a forge down does not
   stop work from starting. But not a sandbox without code whose task was
   pushed at a commit the mirror lacks ([seen], 2yngrpsp): started from the
   base, its export would be no fast-forward of that work. A step that fails
   holds the link, unless the sandbox held its code already (then it is handed
   out as it is, logged). *)
let seed ctx ~(purpose : Sandbox_rules.purpose) ~root id =
  match ctx.code () with
  | None -> Ok ()
  | Some c -> (
      let taken_over = ref false in
      (* An owed branch not brought in: the code itself is. *)
      let member_failed = ref false in
      (* The mirror cannot tell, its fetch having failed ([seen]). *)
      let due = ref None in
      (* What is checked out, for the log: never another's branch named as
         ours (rows 6, 11). *)
      let checked_out = ref ((match purpose with Review _ -> "review/" | Answer -> "answer/" | Work -> "coalesce/") ^ Id.to_string root) in
      let owed = ref "" in
      (* The sandbox's state first: a fetch that fails must not stop a
         sandbox that holds its code. *)
      let status = Control_plane.git_status ctx.control id in
      let result =
        let ( let* ) = Result.bind in
        let* state = status in
        let* views = read_tasks ctx in
        let fetched = Code.fetch c in
        let upstream = Option.map (fun (g : Control_plane.git_state) -> g.upstream) state in
        (* Whether the mirror can tell what [task]'s branch is: it was just
           fetched, or it has the commit the board says was pushed (its
           branch gone then was pruned by a fetch that answered). [None]:
           the base alone is wanted. A sandbox without code that goes on
           after a failed fetch is said; why it failed is said by the
           mirror, once per fetch tried. *)
        let seen task =
          let pushed =
            let ( let* ) = Option.bind in
            let* task = task in
            let* v = Id.Map.find_opt task views in
            Option.map (fun head -> (Code.Task_branch.of_task task, head)) (Earlier_work.pushed_head v)
          in
          match (fetched, upstream, pushed) with
          | Ok (), _, _ | Error _, Some _, _ -> Ok ()
          | Error e, None, Some (b, head) when not (Code.has_commit c head) ->
              due := Code.fetch_due c;
              Error
                (Printf.sprintf "%s was pushed at %s, which the mirror lacks, and the mirror's fetch failed: %s" (b :> string) head
                   (Log_text.bounded ~max:1000 e))
          | Error _, None, _ ->
              ctx.log (Id.to_string root ^ ": the mirror's fetch failed, seeding from it as it is");
              Ok ()
        in
        let import ~branch ?start file = Control_plane.import ctx.control ~fs:ctx.fs id ~branch ?start file in
        let id = Id.to_string root and branch = Code.Task_branch.of_task root in
        (* By the sandbox's own purpose (its slot, twfe5hap row 11): a
           workstream's sandbox whose root is another's, or one this host
           also reviews, is seeded for its work all the same. *)
        let* () = match purpose with Review _ | Answer -> seen (Some root) | Work -> Ok () in
        match (purpose, Id.Map.find_opt root views) with
        (* A review: the reviewed branch, checked out to read. Gone from
           the repository (merged by hand, say: vqb3pgz0): at the commit its
           round was pushed at, if the mirror has it, its fetch answered or
           not; else the base alone, where a squash merge has the work (the
           prompt says so: Starts.where_the_work), from a mirror that can
           tell ([seen]). *)
        | Review _, Some v when Owed.pushed v -> (
            let* there = Code.has_branch c branch in
            match Earlier_work.pushed_head v with
            | Some head when (not there) && Code.has_commit c head ->
                Code.seed_branch ~at:head c ~upstream ~import ~branch ~start:("review/" ^ id)
            | Some _ when not there ->
                checked_out := Code.branch c;
                Code.seed ~log:(fun m -> ctx.log (Id.to_string root ^ ": " ^ m)) c ~upstream ~start:(Code.branch c) ~import
            | Some _ | None -> Code.seed_branch c ~upstream ~import ~branch ~start:("review/" ^ id))
        (* A review of a round no host pushes (e576j2md): the branch if
           someone pushed it by hand (then review/<task>, the work), else
           only the base branch (no review/<task>: no code to read). Only
           the branch's absence from a mirror that can tell ([seen]) falls back:
           another error leaves it unseeded, tried again by the attach. *)
        | Review _, _ ->
            let* pushed = Code.has_branch c branch in
            if pushed then Code.seed_branch c ~upstream ~import ~branch ~start:("review/" ^ id)
            else (
              checked_out := Code.branch c;
              Code.seed ~log:(fun m -> ctx.log (Id.to_string root ^ ": " ^ m)) c ~upstream ~start:(Code.branch c) ~import)
        (* An answer on someone's task: its pushed branch if it has one,
           else the base branch, checked out to read. Only the branch's
           absence from a mirror that can tell ([seen]) falls back: another
           error (an import refused) leaves it to the next seed, not
           tried twice in one. *)
        | Answer, _ ->
            let* pushed = Code.has_branch c branch in
            if pushed then Code.seed_branch c ~upstream ~import ~branch ~start:("answer/" ^ id)
            else Code.seed ~log:(fun m -> ctx.log (Id.to_string root ^ ": " ^ m)) c ~upstream ~start:("answer/" ^ id) ~import
        (* Its own work. A new sandbox starts on the task's branch as
           pushed, if it was (d9v64j5b: work taken over from a previous
           owner, a task reopened, a sandbox made again): from the base
           branch, its export would be no fast-forward of it. The branch
           is believed absent only from a mirror that can tell ([seen]),
           listed: any doubt leaves the sandbox unseeded, for the next
           attach. *)
        | Work, _ -> (
            (* The workstream's own branches (twfe5hap, row 8). Checked out
               in a new sandbox: the root's if the root is ours, else its
               first member's (another's branch is its work, not ours:
               rows 6, 11), else, with no member open, the base (never
               another's taken over). Beside it, under upstream/, what is
               owed (below). *)
            let idx = Workstreams.index ~me:ctx.me views in
            let first = Option.map (fun (v : Task_view.t) -> v.task.id) (Workstreams.carrier idx root) in
            let start = Option.map Code.Task_branch.of_task first in
            (match start with Some b -> checked_out := (b :> string) | None -> checked_out := Code.branch c);
            let* () = seen first in
            let* made =
              match start with
              | None -> Code.seed ~log:(fun m -> ctx.log (Id.to_string root ^ ": " ^ m)) c ~upstream ~start:(Code.branch c) ~import
              | Some start ->
                  let* pushed = if upstream = None then Code.has_branch c start else Ok false in
                  if pushed then (
                    taken_over := true;
                    Code.seed_branch c ~upstream ~import ~branch:start ~start:(start :> string))
                  else Code.seed ~log:(fun m -> ctx.log (Id.to_string root ^ ": " ^ m)) c ~upstream ~start:(start :> string) ~import
            in
            (* Every branch the seed owes the sandbox beside its checkout
               (owed_set, bring_in): by the sandbox's own refs, so a failed
               import is tried again, at the next seed or by the gate before
               the next prompt, which a failure holds, for a dep as for a
               member: an agent finding no ref would take it for "not
               pushed" and start from elsewhere. At a first seed its checkout
               is skipped by name: the state was read before the import made
               it. *)
            let skip name = upstream = None && Option.map (fun (b : Code.Task_branch.t) -> (b :> string)) start = Some name in
            let* () =
              List.fold_left
                (fun acc (what, task) ->
                  let* () = acc in
                  bring_in ctx c ~import ~root ~views ~upstream ~local:(local_in state) ~skip what task)
                (Ok ()) (owed_set ctx ~views root)
              |> Result.map_error (fun e -> member_failed := true; owed := e; e)
            in
            Ok made)
      in
      (match result with
      | Ok `Created when !taken_over ->
          ctx.log (Printf.sprintf "%s: the code is in its sandbox (branch %s, its pushed work)" (Id.to_string root) !checked_out)
      | Ok `Created -> ctx.log (Printf.sprintf "%s: the code is in its sandbox (branch %s)" (Id.to_string root) !checked_out)
      | Ok `Updated -> ctx.log (Printf.sprintf "%s: its sandbox's %s updated" (Id.to_string root) (Code.branch c))
      | Ok `Up_to_date -> ()
      | Error e -> ctx.log (Printf.sprintf "%s: the code: %s" (Id.to_string root) (Log_text.shown ~max:1000 e)));
      match (status, result) with
      | Error e, _ -> Error (No_status e)
      | Ok _, Error _ when !member_failed -> Error (Owed !owed)
      | Ok state, Error why ->
          if holds_code ~base:(Code.branch c) ~checkout:!checked_out state then (
            ctx.log (Printf.sprintf "%s: handed out with the code it held already" (Id.to_string root));
            Ok ())
          else Error (Not_seeded { checkout = !checked_out; why; due = !due })
      | Ok _, Ok _ -> Ok ())

let follow_main t =
  Hashtbl.iter
    (fun (purpose, root) (l : Sessions.link) ->
      if l.alive then
        match sandboxes t.ctx root with
        | Ok rs -> (
            match List.find_opt (fun (r : Control_plane.record) -> Control_plane.State.is_running r.state && purpose_of r = purpose) rs with
            | Some r -> (
                match with_code_lock t (purpose, root) (fun () -> seed t.ctx ~purpose ~root r.id) with
                | Ok () -> ()
                | Error h -> t.ctx.log (Id.to_string root ^ ": following: " ^ held_to_string h))
            | None -> ())
        | Error _ -> ())
    (Hashtbl.copy t.links)

(* Before each prompt of a session of the workstream's own work
   (ckp0nwm0, Ilias's choice "every prompt"): every branch owed is in its
   sandbox at the mirror's head. What is owed is the mirror's, as the
   seed's; the board only says when to fetch it first: a member or a
   prerequisite whose work the board records pushed by a host
   ([At_forge]) at a head the mirror's branch lacks (none, or not
   containing it: pushed after the mirror's last fetch); or, its owner
   changed since, only by its commit link (rtfvdnq5), at a commit the mirror
   lacks (it stays after a merge: the commit then says that the mirror saw
   the push). One fetch then;
   one that answered decides (a branch gone from it is merged or deleted
   at the forge: not owed), and the (task, head) it still lacked is
   remembered for the run, so not fetched for again; one that failed holds
   the prompt. The sandbox's own refs alone say what it has (its local
   branches, the checkout among them): its state is read now. *)
let owed_in t root =
  let ctx = t.ctx in
  let slot : slot = (Work, root) in
  match (ctx.code (), Hashtbl.find_opt t.sandbox_of slot) with
  | None, _ | _, None -> Ok ()
  | Some c, Some id ->
      with_code_lock t slot @@ fun () ->
      let ( let* ) = Result.bind in
      let* views = read_tasks ctx in
      (* Bounded by the tasks: a task gone from the views is forgotten. *)
      Hashtbl.filter_map_inplace (fun (task, _) () -> if Id.Map.mem task views then Some () else None) t.fetched_absent;
      let owed = owed_set ctx ~views root in
      (* The heads the board records pushed that the mirror's branch
         lacks, not already found lacking after a fetch. *)
      let lacking () =
        List.filter_map
          (fun (_, task) ->
            match Id.Map.find_opt task views with
            | Some (v : Task_view.t) -> (
                match Earlier_work.pushed_head v with
                | Some head ->
                    if Hashtbl.mem t.fetched_absent (task, head) then None
                    else
                      let typed = match v.task.hosted.work with At_forge _ -> true | _ -> false in
                      let has =
                        match Code.tip ~branch:(Code.Task_branch.of_task task) c with
                        | Ok tip -> Code.contains c ~ancestor:head ~descendant:tip
                        | Error _ -> false
                      in
                      if has || ((not typed) && Code.has_commit c head) then None else Some (task, head)
                | None -> None)
            | None -> None)
          owed
      in
      let* () =
        match lacking () with
        | [] -> Ok ()
        | (task, head) :: _ as l -> (
            let lacks = Printf.sprintf "%s is recorded pushed at %s, which the mirror lacks" (Code.Task_branch.of_task task :> string) head in
            match Code.fetch c with
            | Error e -> Error (Printf.sprintf "%s, and the mirror's fetch failed: %s" lacks (Log_text.shown ~max:1000 e))
            | Ok () ->
                ctx.log
                  (Printf.sprintf "%s: the mirror fetched for %s, recorded pushed at a head it lacked" (Id.to_string root)
                     (String.concat ", " (List.map (fun (t, _) -> Id.to_string t) l)));
                List.iter (fun k -> Hashtbl.replace t.fetched_absent k ()) (lacking ());
                Ok ())
      in
      let* state =
        Result.map_error (fun e -> "its sandbox's git state cannot be read: " ^ Log_text.shown ~max:1000 e) (Control_plane.git_status ctx.control id)
      in
      let upstream = Option.map (fun (g : Control_plane.git_state) -> g.upstream) state in
      let import ~branch ?start file = Control_plane.import ctx.control ~fs:ctx.fs id ~branch ?start file in
      List.fold_left
        (fun acc (what, task) ->
          let* () = acc in
          bring_in ctx c ~import ~root ~views ~upstream ~local:(local_in state) ~skip:(fun _ -> false) what task)
        (Ok ()) owed
      |> Result.map_error (Log_text.shown ~max:1000)

let attach t ((purpose, task) as slot : slot) =
  let ctx = t.ctx in
  match running ctx task purpose with
  | None -> None
  (* Held by its seed not long ago, the same sandbox (53fz0s4n). *)
  | Some r when Seed_hold.waits t.seed_hold slot ~made:r.created -> None
  | Some r -> (
      let cfg = { Attach.base = Uri.of_string (Control_plane.base ctx.control); token = Control_plane.token ctx.control; sandbox = r.id; epoch = Epoch.next ctx.epochs } in
      match ctx.connect ~log:(fun m -> ctx.log (Id.to_string task ^ ": " ^ m)) ~state:(state_of t r.id) cfg with
      | Error (Attach.Lost why) ->
          ctx.log (Printf.sprintf "%s: cannot attach: %s" (Id.to_string task) why);
          None
      | Error (Attach.Gone why) ->
          ctx.log (Printf.sprintf "%s: cannot attach: %s" (Id.to_string task) why);
          ctx.on_no_agent ~root:task ~purpose;
          None
      | Error (Attach.Exited status) ->
          ctx.log
            (Printf.sprintf "%s: the agent has exited (%s)" (Id.to_string task)
               (Exit_status.describe status));
          ctx.on_no_agent ~root:task ~purpose;
          None
      | Ok a -> (
          let conn = Option.value (Attach.channel a) ~default:(Secret.hex 16) in
          (* A channel not handed out as a link is closed, whatever stopped
             it: left open, it would hold its WebSocket, reattach, and queue
             what the relay sends, unread, for the life of the host. *)
          match
            ctx.prepare ~root:task ~purpose ~conn;
            let acp = ctx.open_acp ~task ~conn ~epoch:cfg.epoch ~send:(Attach.send a) ~receive:(fun () -> Attach.receive a) ~on_gone:(fun () -> Attach.close a) in
            match Acp.initialize acp with
            | exception Acp.Rpc_error { message; _ } ->
                ctx.log (Printf.sprintf "%s: initialize: %s" (Id.to_string task) message);
                None
            | info -> Some (acp, info)
          with
          | exception e ->
              Attach.close a;
              raise e
          | None ->
              Attach.close a;
              None
          | Some (acp, info) ->
              let mcp_mode = if info.mcp_acp then `Acp else `None in
              ctx.log
                (Printf.sprintf "%s: attached to sandbox %s (agent: %s; coalesce tools %s)" (Id.to_string task) r.id
                   (Host_text.reopening info) (Host_text.describe_mode mcp_mode));
              let link =
                Sessions.make_link ~conn ~acp ~load_session:info.load_session ~resume_session:info.resume_session ~mcp_mode
                  ~root:(Some task) ~confined:(Control_plane.Egress.confined r.egress)
                  ~own_tools:(if r.agent = Some "vibe" then By_start else By_title)
              in
              Eio.Fiber.fork_daemon ~sw:ctx.sw (fun () ->
                  let (ended : Sessions.ending), why =
                    match Eio.Promise.await (Attach.ending a) with
                    | Attach.Exited status -> (Exited, "the agent exited: " ^ Exit_status.describe status)
                    | Attach.Gone why -> (Gone, why)
                    | Attach.Lost why -> (Lost, why)
                  in
                  Sessions.link_gone link ended;
                  (match Hashtbl.find_opt t.links slot with
                  | Some l when l == link ->
                      Hashtbl.remove t.links slot;
                      Hashtbl.remove t.sandbox_of slot;
                      Hashtbl.remove t.attached slot
                  | _ -> ());
                  ctx.on_link_end ~root:task ~ended link why;
                  `Stop_daemon);
              (* The code, before any session starts in it: the link is
                 handed out (in the table, which link_for answers from) only
                 once seeded, so that no session starts in an empty
                 workspace or under an import. *)
              (* Not done (an import refused): tried again in place, a few
                 times, before the link is given up: cheaper than closing it
                 and attaching again. But not when the mirror's fetch is what
                 failed: it is not tried again so soon. *)
              let rec seeded n =
                match with_code_lock t slot (fun () -> seed ctx ~purpose ~root:task r.id) with
                | Error (No_status _ | Not_seeded { due = None; _ } | Owed _) when n > 0 ->
                    Eio.Time.sleep ctx.clock 2.;
                    seeded (n - 1)
                | r -> r
              in
              match seeded 3 with
              | exception e ->
                  Attach.close a;
                  raise e
              | Error ((No_status _ | Not_seeded _) as h) ->
                  let why = held_to_string h in
                  ctx.log (Printf.sprintf "%s: not handed out: %s" (Id.to_string task) why);
                  let due = match h with Not_seeded { due; _ } -> due | No_status _ | Owed _ -> None in
                  Seed_hold.held t.seed_hold slot ~made:r.created ?due (Log_text.shown ~max:1000 why);
                  Attach.close a;
                  None
              | (Ok () | Error (Owed _)) as seeded ->
                  (match seeded with
                  | Error h -> ctx.log (Printf.sprintf "%s: handed out, its prompts held: %s" (Id.to_string task) (held_to_string h))
                  | Ok () -> ());
                  Seed_hold.handed_out t.seed_hold slot ~made:r.created;
                  if link.alive then begin
                    Hashtbl.replace t.links slot link;
                    Hashtbl.replace t.sandbox_of slot r.id;
                    Hashtbl.replace t.attached slot a
                  end;
                  Some link))

(* Attaching (waiting for the sandbox, connecting, seeding the code) happens
   in the background, one at a time per workstream, so that the
   notification loop never waits on it: meanwhile the workstream's
   notifications are held, and handled again as soon as the agent is
   reachable. *)
(* The slot of a session's sandbox, from the session's own task: a task of
   its own works in its workstream's (Sandbox_rules.root_of); another's is
   a visit's, its own sandbox, for what is owed there now. Never the
   purpose of the root (a root it works in may be one it reviews). *)
let slot_for ctx task : slot option =
  match Id.Map.find_opt task (ctx.views ()) with
  | Some v when not (Handle.equal v.task.owner ctx.me) -> Option.map (fun p -> (p, task)) (purpose ctx task)
  | _ -> Some (Work, root_of ctx task)

let link_for t task =
  match slot_for t.ctx task with
  | None -> None
  | Some ((_, root) as slot) -> (
      (* A live link of that slot; whether it should run is not asked of a
         live one. *)
      match Hashtbl.find_opt t.links slot with
      | Some l when l.alive -> Some l
      | _ ->
          if not (Hashtbl.mem t.attaching slot) then begin
            Hashtbl.replace t.attaching slot ();
            Eio.Fiber.fork_daemon ~sw:t.ctx.sw (fun () ->
                (match attach t slot with
                | Some _ -> t.ctx.on_attached ()
                | None -> ()
                | exception e -> t.ctx.log (Printf.sprintf "%s: attaching: %s" (Id.to_string root) (Printexc.to_string e)));
                Hashtbl.remove t.attaching slot;
                `Stop_daemon)
          end;
          None)

let code_in t ~root (r : Control_plane.record) =
  let slot : slot = (purpose_of r, root) in
  if not (Control_plane.State.is_running r.state) then Seed_hold.set_aside t.seed_hold slot;
  Seed_hold.known t.seed_hold slot ~made:r.created

(* Only for a sandbox the listing shows running: [running] waits two minutes
   for one that is not, which asked for at each look would never stop. *)
let relink t task =
  match slot_for t.ctx task with
  | None -> ()
  | Some ((purpose, root) as slot) ->
      let live = match Hashtbl.find_opt t.links slot with Some l -> l.alive | None -> false in
      if not (live || Hashtbl.mem t.attaching slot) then (
        match sandboxes t.ctx root with
        | Ok rs when List.exists (fits purpose) rs -> ignore (link_for t task)
        | Ok _ | Error _ -> ())

(* The sandbox is the one the prompt went to only if its link is on that
   prompt's channel: the slot is the task's now, and may have changed. The
   connection up before the read and the same after it: while it is down,
   the relay keeps a response that this host has not seen.

   The prompt's own attach has ended, or was another run's, before its turn is
   awaited: with this one's hello, nothing sent on that one reaches the agent
   any more. Checked all the same, by the epoch in its id. *)
let idle t task ~prompt ~channel =
  let of_attach a =
    match Yojson.Safe.from_string prompt with
    | `String id -> String.starts_with ~prefix:(Epoch.to_string (Attach.epoch a) ^ ":") id
    | _ | (exception Yojson.Json_error _) -> false
  in
  match slot_for t.ctx task with
  | None -> `Not_idle
  | Some slot -> (
      match (Hashtbl.find_opt t.links slot, Hashtbl.find_opt t.sandbox_of slot, Hashtbl.find_opt t.attached slot) with
      | Some l, Some id, Some a when l.alive && l.conn = channel && not (of_attach a) -> (
          match Attach.connection a with
          | None -> `Not_idle
          | Some n -> (
              match Control_plane.activity t.ctx.control id with
              | `Activity _ when Attach.connection a <> Some n -> `Not_idle
              | `Activity { prompts = Some p; _ } ->
                  if p.channel <> channel then `Not_idle
                  else if List.mem prompt p.unanswered then `In_turn
                  else if Attach.handled a >= p.last_seq then `Never_comes
                  else `Not_idle
              (* An older image: what it says is the agent's, not the prompt's.
                 A response may be in our own queue. *)
              | `Activity { busy = Some false; in_turn = Some false; _ } when Attach.handled a = Attach.received a -> `Idle n
              | `Activity { in_turn = Some true; _ } -> `In_turn
              | `Activity _ | `Not_found | `Failed _ -> `Not_idle))
      | _ -> `Not_idle)
