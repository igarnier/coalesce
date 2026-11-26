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
  connect : log:(string -> unit) -> Attach.config -> (Attach.t, Attach.ending) result;
      (** a channel to a sandbox's agent through its relay ({!Attach.connect}) *)
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  sw : Eio.Switch.t;
  epoch : int;  (** this run's: higher than any earlier one's *)
  me : Handle.t;
  server : string option;  (** the server's identity: whose sandboxes are ours (Control_plane.Owned) *)
  project : string;
  views : unit -> Task_view.t Id.Map.t;
  may_be_in_turn : Id.t -> bool;  (** the reconciler's question (no suspension mid-turn) *)
  code : unit -> Code.t option;  (** the project's mirror, if it has code *)
  expects_push : Task_view.t -> bool;  (** a host will push the task's round ({!Push_expected}) *)
  open_acp : task:Id.t -> conn:string -> send:(Yojson.Safe.t -> unit) -> receive:(unit -> Yojson.Safe.t option) -> Acp.t;
      (** the ACP client over a new channel, with the host's callbacks *)
  prepare : root:Id.t -> conn:string -> unit;
      (** before a channel's first message: the tools of the workstream's
          sessions registered (a relay replays their calls at once), an
          earlier run's turns over if [conn] is another agent *)
  on_link_end : root:Id.t -> Sessions.link -> string -> unit;
      (** the link's agent is gone (the link already marked so and
          forgotten), and why: what becomes of its sessions *)
  on_attached : unit -> unit;  (** an agent became reachable *)
  log : string -> unit;
}

(* What a sandbox is for: sessions of one kind (Sessions.kind: its own
   work, a review, an answer), as its labels say. A task has at most one
   of each; one never stands in for another (Sandbox.pass). *)
let purpose_of (r : Control_plane.record) : Sessions.kind =
  if Control_plane.is_review r then Review else if Control_plane.is_answer r then Answer else Own

type t = {
  ctx : ctx;
  links : (Id.t, Sessions.link * Sessions.kind) Hashtbl.t;
  attaching : (Id.t, unit) Hashtbl.t;
}

let create ctx = { ctx; links = Hashtbl.create 8; attaching = Hashtbl.create 4 }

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
let purpose_in ~expects_push ~me (views : Task_view.t Id.Map.t) task : Sessions.kind option =
  match Id.Map.find_opt task views with
  | Some v when not (Handle.equal v.task.owner me) ->
      if Owed.reviews ~expects_push ~me v then Some Review
      (* The reconciler's rule (a review it does covers the question). *)
      else if Owed.owes_answer ~review_runs:(Owed.reviews ~expects_push ~me) ~me (fun i -> Id.Map.find_opt i views) v then Some Answer
      else None
  | _ -> Some Own

let purpose ctx task = purpose_in ~expects_push:ctx.expects_push ~me:ctx.me (ctx.views ()) task

(* Whether a sandbox for [purpose] should run now: a workstream's, as its
   desired state says; a visit's, while owed (its purpose says so). *)
let should_run ctx task (purpose : Sessions.kind) =
  match purpose with
  | Own -> (
      match List.assoc_opt task (Sandbox_rules.workstreams (index ctx)) with
      | Some members -> Sandbox_rules.desired_ws ~busy:(ctx.may_be_in_turn task) ~me:ctx.me members = Sandbox_rules.Running
      | None -> false)
  | Review | Answer -> true

(* The task's sandbox for [purpose], once running, if it should run: waits
   a while for the reconciler to create it (a sandbox of another purpose
   for the task is not it). *)
let running ctx task purpose =
  (* Running only: creating, paused, or a state not known, is waited for. *)
  let fits (r : Control_plane.record) = Control_plane.State.is_running r.state && purpose_of r = purpose in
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
let seed ctx ~root id =
  match ctx.code () with
  | None -> ()
  | Some c -> (
      let taken_over = ref false in
      let result =
        let ( let* ) = Result.bind in
        let* () = Code.fetch c in
        let* state = Control_plane.git_status ctx.control id in
        let upstream = Option.map (fun (g : Control_plane.git_state) -> g.upstream) state in
        let import ~branch ?start file = Control_plane.import ctx.control ~fs:ctx.fs id ~branch ?start file in
        let id = Id.to_string root and branch = Code.Task_branch.of_task root in
        match Id.Map.find_opt root (ctx.views ()) with
        (* A review: the reviewed branch, checked out to read. *)
        | Some v when Owed.reviews ~expects_push:ctx.expects_push ~me:ctx.me v && Owed.pushed v ->
            Code.seed_branch c ~upstream ~import ~branch ~start:("review/" ^ id)
        (* A review of a round no host pushes (e576j2md): the branch if
           someone pushed it by hand (then review/<task>, the work), else
           only the base branch (no review/<task>: no code to read). Only
           the branch's absence from the (just fetched) mirror falls back:
           another error leaves it unseeded, tried again by the attach. *)
        | Some v when Owed.reviews ~expects_push:ctx.expects_push ~me:ctx.me v ->
            let* pushed = Code.has_branch c branch in
            if pushed then Code.seed_branch c ~upstream ~import ~branch ~start:("review/" ^ id)
            else Code.seed ~log:(fun m -> ctx.log (Id.to_string root ^ ": " ^ m)) c ~upstream ~start:(Code.branch c) ~import
        (* An answer on someone's task: its pushed branch if it has one,
           else the base branch, checked out to read. *)
        | Some v when not (Handle.equal v.task.owner ctx.me) -> (
            match Code.seed_branch c ~upstream ~import ~branch ~start:("answer/" ^ id) with
            | Ok _ as r -> r
            | Error _ -> Code.seed ~log:(fun m -> ctx.log (Id.to_string root ^ ": " ^ m)) c ~upstream ~start:("answer/" ^ id) ~import)
        (* Its own work. A new sandbox starts on the task's branch as
           pushed, if it was (d9v64j5b: work taken over from a previous
           owner, a task reopened, a sandbox made again): from the base
           branch, its export would be no fast-forward of it. The branch
           is believed absent only from the mirror just fetched (above),
           listed: any doubt leaves the sandbox unseeded, for the next
           attach. *)
        | _ -> (
            let* pushed = if upstream = None then Code.has_branch c branch else Ok false in
            if pushed then (
              taken_over := true;
              Code.seed_branch c ~upstream ~import ~branch ~start:(branch :> string))
            else Code.seed ~log:(fun m -> ctx.log (Id.to_string root ^ ": " ^ m)) c ~upstream ~start:(branch :> string) ~import)
      in
      match result with
      | Ok `Created when !taken_over ->
          ctx.log (Printf.sprintf "%s: the code is in its sandbox (branch coalesce/%s, its pushed work)" (Id.to_string root) (Id.to_string root))
      | Ok `Created -> ctx.log (Printf.sprintf "%s: the code is in its sandbox (branch coalesce/%s)" (Id.to_string root) (Id.to_string root))
      | Ok `Updated -> ctx.log (Printf.sprintf "%s: its sandbox's %s updated" (Id.to_string root) (Code.branch c))
      | Ok `Up_to_date -> ()
      | Error e -> ctx.log (Printf.sprintf "%s: the code: %s" (Id.to_string root) e))

let follow_main t =
  Hashtbl.iter
    (fun root ((l : Sessions.link), purpose) ->
      if l.alive then
        match sandboxes t.ctx root with
        | Ok rs -> (
            match List.find_opt (fun (r : Control_plane.record) -> Control_plane.State.is_running r.state && purpose_of r = purpose) rs with
            | Some r -> seed t.ctx ~root r.id
            | None -> ())
        | Error _ -> ())
    (Hashtbl.copy t.links)

let attach t task =
  let ctx = t.ctx in
  match Option.bind (purpose ctx task) (fun p -> Option.map (fun r -> (r, p)) (running ctx task p)) with
  | None -> None
  | Some (r, purpose) -> (
      let cfg = { Attach.base = Uri.of_string (Control_plane.base ctx.control); token = Control_plane.token ctx.control; sandbox = r.id; epoch = ctx.epoch } in
      match ctx.connect ~log:(fun m -> ctx.log (Id.to_string task ^ ": " ^ m)) cfg with
      | Error (Attach.Lost why) ->
          ctx.log (Printf.sprintf "%s: cannot attach: %s" (Id.to_string task) why);
          None
      | Error (Attach.Exited status) ->
          ctx.log
            (Printf.sprintf "%s: the agent has exited (%s)" (Id.to_string task)
               (Exit_status.describe status));
          None
      | Ok a -> (
          let conn = Option.value (Attach.channel a) ~default:(Secret.hex 16) in
          (* A channel not handed out as a link is closed, whatever stopped
             it: left open, it would hold its WebSocket, reattach, and queue
             what the relay sends, unread, for the life of the host. *)
          match
            ctx.prepare ~root:task ~conn;
            let acp = ctx.open_acp ~task ~conn ~send:(Attach.send a) ~receive:(fun () -> Attach.receive a) in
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
              in
              Eio.Fiber.fork_daemon ~sw:ctx.sw (fun () ->
                  let why =
                    match Eio.Promise.await (Attach.ending a) with
                    | Attach.Exited status ->
                        "the agent exited: " ^ Exit_status.describe status
                    | Attach.Lost why -> why
                  in
                  Sessions.link_gone link;
                  (match Hashtbl.find_opt t.links task with Some (l, _) when l == link -> Hashtbl.remove t.links task | _ -> ());
                  ctx.on_link_end ~root:task link why;
                  `Stop_daemon);
              (* The code, before any session starts in it: the link is
                 handed out (in the table, which link_for answers from) only
                 once seeded, so that no session starts in an empty
                 workspace or under an import. *)
              (match seed ctx ~root:task r.id with
              | () -> ()
              | exception e ->
                  Attach.close a;
                  raise e);
              if link.alive then Hashtbl.replace t.links task (link, purpose);
              Some link))

(* Attaching (waiting for the sandbox, connecting, seeding the code) happens
   in the background, one at a time per workstream, so that the
   notification loop never waits on it: meanwhile the workstream's
   notifications are held, and handled again as soon as the agent is
   reachable. *)
let link_for t task =
  (* The task's sandbox (Sandbox_rules.root_of: its workstream's, or a visit's
     own). *)
  let root = root_of t.ctx task in
  (* A live link, if its sandbox is for what the task's sandbox is for (a
     review does not run in an answer's sandbox, nor the reverse); whether
     it should run is not asked of a live one. *)
  match Hashtbl.find_opt t.links root with
  | Some (l, p) when l.alive && purpose t.ctx root = Some p -> Some l
  | _ ->
      if not (Hashtbl.mem t.attaching root) then begin
        Hashtbl.replace t.attaching root ();
        Eio.Fiber.fork_daemon ~sw:t.ctx.sw (fun () ->
            (match attach t root with
            | Some _ -> t.ctx.on_attached ()
            | None -> ()
            | exception e -> t.ctx.log (Printf.sprintf "%s: attaching: %s" (Id.to_string root) (Printexc.to_string e)));
            Hashtbl.remove t.attaching root;
            `Stop_daemon)
      end;
      None
