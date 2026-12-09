(* The agent host (SPEC §10.4), behind [coalesce agent host]: one ACP agent
   process working for one agent principal, driven by that principal's
   notifications. Assigning a ready task to the principal starts a session
   for it (claimed, in its own git worktree); what happens on the board then
   reaches the session as prompts: messages, answers, edits, prerequisites;
   cancelling or reassigning the task ends the session.

   The agent is one local process for every session, or (with sandboxes)
   one per task, each in its relay-mode sandbox, reached over the attach
   transport; the host then also keeps the sandboxes (Sandbox.run). *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

(** Sessions in sandboxes (SPEC §10.4, Sandboxes): each task's agent runs
    in its own relay-mode sandbox on [control], reached over the attach
    transport; the host keeps the sandboxes too ([spec]). *)
type sandboxes = {
  control : Control_plane.control;
  forge : (url:string -> (Coalesce_forge.Forge.t, string) result) option;
      (** pull requests (SPEC §10.4): the forge client for the project's
          repository (its URL), or why there is none *)
  spec : Sandbox.config;
  state_file : string;
      (** where the host keeps, per task, its agent's channel, session and
          prompt in flight, for its next run (a restart while a turn runs) *)
  follow : float;  (** seconds between looks at the project's base branch (a fetch) *)
}

(* The state kept across runs (Host_state), its fields in scope here. *)
type config = {
  project : string;
  argv : string list;  (** the ACP agent command (without [sandboxes]) *)
  sandboxes : sandboxes option;
  repo : string option;  (** the code repository: a git worktree per task *)
  worktrees : string;  (** where worktrees go *)
  permissions : Ceiling.policy;
      (** how permission requests are answered: by asking the sponsor on the
          board, or always allowed, or always rejected; [`Auto]: allowed in
          a sandbox whose egress is an allow-list, asked otherwise; under
          [ceiling] *)
  ceiling : Ceiling.t;
      (** the operator's ceilings (d1pma4vc), applied to the profile followed
          ({!Ceiling.none}: none) *)
  env : (string * string) list;  (** added to the agent's environment *)
  profile : string option;
      (** the principal's profile this configuration comes from (§9.2,
          Profiles): followed while the host runs *)
  model : string option;  (** the model sessions run on (the profile's); none: the agent's own *)
}

type policy = Permissions.policy


(* A queued prompt, and the notifications it delivers (acknowledged once
   the turn that delivered them ends). *)
(* The sessions' types (Sessions), in scope here. *)
(* Where its agents live, and the forge following of its pull requests
   (sandboxes only): built once the host exists, since their callbacks
   reach it. *)
type stack = { agents : Agents.t; following : Forge_follow.t option }

type t = {
  config : config;
  client : C.t;
  me : Principal.t;
  stack : stack Eio.Promise.t;
      (** where its agents live (Local, or the sandboxes' links): resolved
          once, in run, right after the host is built *)
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  runner : Runner.t;  (** sessions at work, the saved state, the turns left running (Runner) *)
  starts : Starts.t;  (** starting and stopping sessions (Starts) *)
  notify : Notify.t;  (** what is done with each notification (Notify) *)
  poke : unit -> unit;  (** asks the sandbox reconciler for a pass *)
  sessions : Sessions.t;  (** the registry (Sessions) *)
  visit_end : Visit_end.t;  (** reviews and answers on others' tasks: their ends and bounds (Visit_end) *)
  waiting : Waiting.t;  (** what waits for a task's session: feedback, resumes (Waiting) *)
  delivery : Delivery.t;  (** what is being delivered, held, retried (Delivery) *)
  policy : policy ref;  (** the permission policy now: the configuration's, then the profile's *)
  asking : Permissions.t;  (** the permission requests (Permissions), over the policy now *)
  mutable sandbox_spec : Sandbox.config option;  (** the sandboxes' settings now, likewise *)
  model : string option ref;  (** the model sessions should run on now, likewise *)
  sw : Eio.Switch.t;
  git : string list -> (string, string) result;  (** run git with these arguments: its output *)
  git_isolated : string list -> (string, string) result;
      (** the same without the operator's configuration (Code: what a sandbox sent) *)
  opening : Session_open.t;  (** opening sessions: the tools' servers (Session_open) *)
  log : string -> unit;
}




(* The stack, once built (at once, after the host: anything asking
   meanwhile waits). The rule that keeps this from waiting for ever:
   nothing called in the building fiber itself, between the promise's
   creation and its resolution, may ask for the stack (it would wait on
   itself); fibers forked during the build may, and go on once it is
   resolved. *)
let agents t = (Eio.Promise.await t.stack).agents


(* The sink: escaped and bounded, one line (a837m2e8). *)
let default_log = Log_text.sink ~prefix:"coalesce agent host: "

(* The agent's output, one log line per line of it, each under the prefix
   that says it is the agent's (a837m2e8): a line it sends that reads like
   the host's own still starts with "agent: ", and the sink escapes the
   rest. *)
let agent_lines ?(prefix = "agent: ") log m = List.iter (fun l -> log (prefix ^ l)) (String.split_on_char '\n' m)

let errors t what = function Ok x -> Some x | Error e -> t.log (Format.asprintf "%s: %a" what C.pp_error e); None

let ask_permission ?task t = Permissions.ask ?task t.asking
let random_hex = Secret.hex

(** Another host took this principal's lease while ours had lapsed (SPEC
    §9.2, Leases): this host stops; one host per principal runs, and the
    caller should not restart this one while the other holds it. *)
exception Lease_lost of string

(** The host's local agent (no sandboxes: one agent for every session)
    exited: the host stops, for its supervisor to start it again, rather
    than run on with nothing behind it (84jyqfmf §2.7). *)
exception Agent_exited of string

let () =
  Printexc.register_printer (function
    | Agent_exited why -> Some ("the agent exited (" ^ why ^ "): the host stops; start it again")
    | Lease_lost why -> Some ("lease lost: " ^ why)
    | _ -> None)

(* A background loop of the host, kept going: an exception in it (a
   transport failure, a bug) is logged and the loop starts again (each
   begins with a wait); only cancellation and a lost lease stop it
   (84jyqfmf §2.7). *)
let rec forever log what f =
  match f () with
  | v -> v
  | exception ((Eio.Cancel.Cancelled _ | Lease_lost _ | Agent_exited _) as e) -> raise e
  | exception e ->
      log (Printf.sprintf "%s: %s (going on)" what (Printexc.to_string e));
      forever log what f

let fatal = function Lease_lost _ | Agent_exited _ -> true | _ -> false
let handle_guarded t (n : Notification.t) = Notify.guarded t.notify ~fatal n

(* One state file (and mirror) per server, principal and project, in
   [dir] (6wfv0g6f: by handle, so that a new token of the same principal
   keeps its turns in flight and its mirror). [who]: the principal's
   handle; before 6wfv0g6f, its token. *)
let state_file_name ~dir ~server ~who ~project =
  Filename.concat dir (Printf.sprintf "coalesce/host-%s-%s.json" (Digest.to_hex (Digest.string (server ^ "\n" ^ who))) project)

(* The state file and the project's mirror beside it, named as before
   6wfv0g6f (after the token): renamed once to the new name (after the
   principal), with the lease held, so that no other host of the principal
   uses either meanwhile. Found only under the token this host runs with: a
   token changed at the same upgrade leaves the old ones where they are
   (turns in flight forgotten, the mirror cloned again), as before. *)
let mirror_dir f = Filename.concat (Filename.concat (Filename.dirname f) "mirrors") (Filename.remove_extension (Filename.basename f) ^ ".git")

let migrate_state ~log ~legacy (sb : sandboxes) =
  let mirror = mirror_dir in
  if legacy <> sb.state_file && Sys.file_exists legacy && not (Sys.file_exists sb.state_file) then begin
    (try
       Sys.rename legacy sb.state_file;
       log (Printf.sprintf "state file renamed after the principal: %s -> %s" legacy sb.state_file)
     with Sys_error e -> log ("renaming the state file: " ^ e));
    let om = mirror legacy and nm = mirror sb.state_file in
    if Sys.file_exists om && not (Sys.file_exists nm) then
      try
        Sys.rename om nm;
        log (Printf.sprintf "mirror renamed after the principal: %s -> %s" om nm)
      with Sys_error e -> log ("renaming the mirror: " ^ e)
  end

let access_gone ?(log = default_log) ?every ?within ~clock ~client ~dir ~token ~project ~control () =
  match Last_access.find ~log ~dir ~token ~project with
  | None -> ()
  | Some (state_file, a) -> (
      (* Another server behind the address, or a proxy, may answer 401 too. *)
      match C.server_id client with
      | Ok (Some id) when id = a.server ->
          log (Printf.sprintf "%s is no longer authorised (token revoked, or disabled); suspending its sandboxes, then stopping" (Handle.to_string a.me));
          let t = Cut_off.make ~now:(fun () -> Eio.Time.now clock) ~control:(control ()) ~server:(Some a.server) ~project ~me:a.me ~log () in
          let left = Cut_off.stop ?every ?within ~clock t in
          Cut_off.say_left log left;
          if Cut_off.settled left then Last_access.remove ~log ~state_file ~token
      | Ok _ -> log "the server that refused this host isn't the one it last ran for: its sandboxes are left as they are"
      | Error e -> log (Format.asprintf "the server's identity: %a: its sandboxes are left as they are" C.pp_error e))

let run ?(log = default_log) ?(lease_ttl = 60) ?(local_sweep = 60.) ?legacy_state_file ?(profile_interval = 30.) ?(stale_timeout = 1800.) ?(stale_every = 15.) ?(push_wait = 1800.) ?git_ceiling ?push_retry ?(fetch_retry = (30., 300.)) ?collect_hold ?(retry_every = 15.) ?(held_wait = (15., 300.)) ?held_said ?start_waits ?cut_off ?token ~sw ~net ~fs ~process_mgr ~clock ~client ~server config =
  let me = match C.whoami client with Ok p -> p | Error e -> failwith (Format.asprintf "%a" C.pp_error e) in
  (* Step 3.0's shadow, once made (below, with the sandboxes): asked by
     the reconciler's gate, poked by a turn's end and an export's outcome. *)
  let shadow_t : Shadow.t option ref = ref None in
  let poke_shadow () = Option.iter Shadow.poke !shadow_t in
  (* One host per principal (SPEC §9.2, "Leases and presence"): its lease,
     taken before anything else, renewed every third of its lifetime, and
     released when the host stops. While it holds it, the principal shows
     online. *)
  let holder = Secret.hex 16 in
  let host = Printf.sprintf "%s (pid %d)" (Unix.gethostname ()) (Unix.getpid ()) in
  (* A lease held by a host of this machine whose process is gone (a
     crash, which releases nothing): taken over, rather than waiting for it
     to lapse. *)
  let gone_here (details : (string * Yojson.Safe.t) list) =
    match List.assoc_opt "host" details with
    | Some (`String h) -> (
        match Scanf.sscanf_opt h "%s@ (pid %d)" (fun m p -> (m, p)) with
        | Some (m, pid) when m = Unix.gethostname () && pid <> Unix.getpid () -> (
            match Unix.kill pid 0 with () -> false | exception Unix.Unix_error (Unix.ESRCH, _, _) -> true | exception _ -> false)
        | _ -> false)
    | _ -> false
  in
  let first_offers = match config.sandboxes with Some sb -> Result.to_option (Control_plane.offers sb.control) | None -> None in
  (match C.lease ?offers:first_offers client me.handle ~holder ~host ~ttl:lease_ttl with
  | Ok () -> ()
  | Error (C.Api { status = 409; details; _ }) when gone_here details -> (
      log "taking over the lease of a host of this machine that is gone";
      match C.lease ~force:true client me.handle ~holder ~host ~ttl:lease_ttl with
      | Ok () -> ()
      | Error e -> failwith (Format.asprintf "taking %s's lease: %a" (Handle.to_string me.handle) C.pp_error e))
  | Error (C.Api { status = 409; message; _ }) -> failwith message
  | Error e -> failwith (Format.asprintf "taking %s's lease: %a" (Handle.to_string me.handle) C.pp_error e));
  (* Released on the way out, within a short deadline (pgp27de4): a stop
     is prompt whatever the server; the lease lapses by itself otherwise. *)
  Eio.Switch.on_release sw (fun () ->
      Eio.Cancel.protect (fun () ->
          try ignore (C.release_lease ~deadline:Coalesce_request.Deadline.release_at_stop client me.handle ~holder) with _ -> ()));
  (* What the control plane offers (agent kinds, models, images), reported
     with each renewal: the server's profile editor lists them (§9.2). *)
  let offers () =
    match config.sandboxes with
    | Some sb -> ( match Control_plane.offers sb.control with Ok o -> Some o | Error _ -> None)
    | None -> None
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec renew () =
        Eio.Time.sleep clock (float_of_int lease_ttl /. 3.);
        (match C.lease ?offers:(offers ()) client me.handle ~holder ~host ~ttl:lease_ttl with
        | Ok () -> ()
        | Error (C.Api { status = 409; message; _ }) ->
            (* Another host took it while ours had lapsed: this one stops. *)
            log ("lease lost: " ^ message);
            raise (Lease_lost message)
        | Error e -> log (Format.asprintf "renewing the lease: %a" C.pp_error e));
        renew ()
      in
      renew ());
  (* The lease held: the state file and the mirror are this host's. *)
  (match (config.sandboxes, legacy_state_file) with Some sb, Some legacy -> migrate_state ~log ~legacy sb | _ -> ());
  (* Who it is, before the first sandbox, for a start without access. *)
  (match (config.sandboxes, token) with
  | Some sb, Some token -> (
      match C.server_id client with
      | Ok (Some id) -> Last_access.write ~log ~state_file:sb.state_file ~token { me = me.handle; server = id; project = config.project }
      (* An older server: no sandbox is ours by its label. *)
      | Ok None -> ()
      | Error e -> log (Format.asprintf "the server's identity: %a" C.pp_error e))
  | _ -> ());
  let sessions = Sessions.create ~log in
  (* A session's update, to its transcript. One for a session this link
     has not opened (an earlier link's, replayed to a later attach) is
     dropped, unlogged: a log per chunk would be noise. *)
  let state = Host_state.create ~file:(Option.map (fun (sb : sandboxes) -> sb.state_file) config.sandboxes) ~log in
  (* An update of the agent's own work while a prompt is in flight: it
     took that prompt (e9qa1d9t; Host_state.prompted). *)
  let took ~conn ~session =
    match Sessions.find_sid sessions ~conn ~sid:session with
    | Some s' -> (
        match Host_state.find state s'.task with
        | Some a when a.session = session && a.prompt <> None ->
            (* This turn's, whether or not the session had one before
               (k55p5xwm). *)
            Sessions.took s';
            if not a.prompted then Host_state.prompt_taken state s'.task ~session
        | _ -> ())
    | None -> ()
  in
  let on_update ~conn ~session = function
    | Acp.Message_chunk s -> (
        took ~conn ~session;
        match Sessions.find_sid sessions ~conn ~sid:session with
        | Some s' -> Sessions.Transcript.add s'.transcript s
        | None -> ())
    | Acp.Other kind -> if Host_state.took_kind kind then took ~conn ~session
  in
  (* The stack is built after the host (its callbacks reach it): the
     verdict hook reads it then. *)
  let stack, set_stack = Eio.Promise.create () in
  (* The host's own entry writes: marked as its (SPEC §5.1); the tools it
     serves its agent use the plain client. *)
  let poster = C.As_host.of_client client in
  let base : Host_ctx.t = { client; poster; project = config.project; me = me.handle; log } in
  (* Whose rounds a host will push (e576j2md): one, shared by the
     reconciler (which refreshes it each pass) and the sessions. *)
  let push = Push_expected.create client ~project:config.project in
  let push_waits = Push_wait.create ~delay:push_wait in
  let opening =
    Session_open.create
      {
        base;
        session_kind = (fun id -> Option.map (fun (s : Sessions.session) -> s.kind) (Sessions.find sessions id));
        verdict_given =
          (fun task ~approve body ->
            Option.iter (fun f -> Forge_follow.verdict f task ~approve body) (Eio.Promise.await stack).following);
        opened = (fun task ~channel ~session -> Host_state.opened state task ~channel ~session);
      }
  in
  let visit_end = Visit_end.create base in
  let policy = ref config.permissions in
  let clock_r = (clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  (* The sandbox reconciler's wake-up (read only with sandboxes). *)
  let wake = Eio.Stream.create 1 in
  let cut_off = match cut_off with Some c -> c | None -> Cut_off.request () in
  let waiting = Waiting.create () in
  let model = ref config.model in
  let poke () = if Eio.Stream.length wake = 0 then Eio.Stream.add wake () in
  let delivery =
    Delivery.create ~log
      ~ack:(fun ids -> match C.ack client (`Ids ids) with Ok _ -> () | Error e -> log (Format.asprintf "ack: %a" C.pp_error e))
  in
  (* What leads a task's prompt: nothing until the workstreams' context exists
     (with sandboxes: the mirror and the forge). *)
  let lead = ref (fun ~fresh:_ ~root:_ _ -> Ok None) in
  let runner =
    Runner.create
      {
        base;
        sw;
        clock = clock_r;
        sessions;
        state;
        delivery;
        opening;
        visit_end;
        agents = (fun () -> (Eio.Promise.await stack).agents);
        model = (fun () -> !model);
        poke;
        waiting;
        turn_ended = poke_shadow;
        awaits = (stale_timeout, stale_every);
        lead = (fun ~fresh ~root task -> !lead ~fresh ~root task);
      }
  in
  let starts =
    Starts.create
      {
        Starts.base;
        sw;
        clock = clock_r;
        opening_wait = Starts.opening_wait;
        fatal;
        runner;
        sessions;
        waiting;
        visit_end;
        opening;
        agents = (fun () -> (Eio.Promise.await stack).agents);
        poke;
        push;
      }
  in
  let notify = Notify.create { Notify.base; runner; starts; sessions; delivery } in
  let t =
    {
      config;
      client;
      me;
      stack;
      clock = clock_r;
      runner;
      starts;
      notify;
      poke;
      sessions;
      visit_end;
      waiting;
      delivery;
      policy;
      asking =
        { client; poster; project = config.project; me; clock = clock_r; sessions; state; policy = (fun () -> !policy); log };
      sandbox_spec = Option.map (fun (sb : sandboxes) -> sb.spec) config.sandboxes;
      model;
      opening;
      sw;
      git = Code.process_runner ?ceiling:git_ceiling ~process_mgr ~isolated:false;
      git_isolated = Code.process_runner ?ceiling:git_ceiling ~process_mgr ~isolated:true;
      log;
    }
  in
  let on_permission ~task ~conn ~session (p : Acp.permission) = ask_permission ?task t ~conn ~sid:session p in
  (* The stack, from the host: one or the other. *)
  let built =
  match config.sandboxes with
  | None ->
      (* One local agent process for every session. *)
      (* The agent gets no coalesce credential (it uses the tools the host
         serves): no COALESCE_* variable from the host's environment. *)
      let env =
        let overrides =
          (* Nor through the CLI's default configuration file, which may hold
             the token of the human running the host. *)
          [ ("COALESCE_CONFIG", "/dev/null") ]
          @ config.env
          (* The agent's own commits are its, not those of the human whose git
             configuration it inherits. *)
          @ List.concat_map
              (fun who ->
                [
                  ("GIT_" ^ who ^ "_NAME", Handle.to_string me.handle);
                  ("GIT_" ^ who ^ "_EMAIL", Handle.to_string me.handle ^ "@coalesce");
                ])
              [ "AUTHOR"; "COMMITTER" ]
        in
        Child_env.make overrides
      in
      let conn = random_hex 16 in
      let acp, proc =
        Acp.start ~sw ~process_mgr ~env ~on_update:(on_update ~conn) ~on_permission:(on_permission ~task:None ~conn)
          ~on_mcp:(Session_open.on_mcp opening ~conn) ~log:(agent_lines log) config.argv
      in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let why =
            match Process_group.await proc with
            | `Exited n -> Printf.sprintf "exit code %d" n
            | `Signaled n -> Printf.sprintf "signal %d" n
          in
          log ("the agent exited: " ^ why);
          raise (Agent_exited why));
      (* An agent that fails at start (a wrong command): said by its exit
         status, not by the initialize it never answered. *)
      let info =
        try Acp.initialize acp
        with
        | e when Acp.is_gone e ->
          let why =
            match Process_group.await proc with
            | `Exited n -> Printf.sprintf "exit code %d" n
            | `Signaled n -> Printf.sprintf "signal %d" n
          in
          raise (Agent_exited why)
        (* Still running, so not its exit to wait for (416jscq6). *)
        | Acp.Rpc_error { code = Silent; message } -> failwith ("the agent: " ^ message)
      in
      let mcp_mode =
        if info.mcp_acp then `Acp
        else if info.mcp_http then `Http (Mcp_http.start ~sw ~net ~log (Session_open.find opening))
        else `None
      in
      log
        (Printf.sprintf "%s on %s, as %s (agent: %s; coalesce tools %s)" config.project server
           (Handle.to_string me.handle)
           (Host_text.reopening info)
           (Host_text.describe_mode mcp_mode));
      let link =
        Sessions.make_link ~conn ~acp ~load_session:info.load_session ~resume_session:info.resume_session ~mcp_mode
          ~root:(None) ~confined:(false) ~own_tools:By_title
      in
      let local : Local.ctx = { client; poster; project = config.project; me = me.handle; repo = config.repo; worktrees = config.worktrees; git = t.git; log } in
      (* No relay: a local agent's permission requests are never resent,
         so a question of ours open at the start is one nobody waits on
         (5cwtj0p0). *)
      (match C.tasks client config.project { C.no_filter with owner = Some me.handle } with
      | Error e -> log (Format.asprintf "listing tasks for open permission questions: %a" C.pp_error e)
      | Ok l ->
          List.iter
            (fun (v : Task_view.t) ->
              if v.task.waiting <> None then
                Permissions.close_if_ours base ~sessions v.task.id ~why:"the agent host restarted, and a local agent's requests are not resent")
            l);
      let swept = Local.sweep_state () in
      (* A done task integrated without a later turn (vaz0thbc). *)
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec loop () =
            Eio.Time.sleep clock local_sweep;
            (try Local.sweep local swept ~registered:(Sessions.mem sessions) with Eio.Io _ as e -> log ("the integration sweep: " ^ Printexc.to_string e));
            loop ()
          in
          forever log "the integration sweep" loop);
      {
        agents = Local.agents local swept ~protocol:(Host_text.protocol ~sandboxes:false ~project:config.project ~me) link;
        following = None;
      }
  | Some sb ->
      (* A sandbox per task, kept here (so that one is not suspended in the
         middle of a turn), and an agent connection per sandbox. *)
      let spec = sb.spec in
      let by_id = List.fold_left (fun m (v : Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty in
      let tasks () = C.tasks client config.project C.no_filter |> Result.map by_id |> Result.map_error (Format.asprintf "%a" C.pp_error) in
      let views () = match errors t "tasks" (C.tasks client config.project C.no_filter) with Some l -> by_id l | None -> Id.Map.empty in
      (* A turn left running in the workstream of [r] (by an earlier run, from
         its state file, or on a link lost since): the agent is in it, perhaps
         waiting for a permission, before this run has even attached. The
         reconciler keeps such a sandbox, and attaching goes ahead (the relay
         then sends the permission request again). The workstream root of a
         task (one sandbox per workstream): over one index of the views read
         now. *)
      let stale_turn_in r =
        let idx = Workstreams.index ~me:me.handle (views ()) in
        Runner.stale_turn_in t.runner ~root_of:(Sandbox_rules.root_of idx) r
      in
      (* Two questions, on purpose (coalesce-a2's review of 9668aed):

         [may_be_in_turn]: for not suspending or removing a sandbox (the
         reconciler, [running]). A wrong "idle" kills an agent mid-turn, a
         wrong "busy" only keeps a sandbox: conservative, it counts an
         turn left running too.

         [in_turn_here]: for exporting. A wrong "idle" is harmless (the
         control plane answers turn_in_progress), a wrong "busy" blocks the
         work: only the sessions in a turn. A turn left running
         that nothing resolves (its task no longer in progress, nothing
         attaching) must not hold a round back for ever. *)
      let in_turn_here root = Sessions.exists sessions (fun s -> s.link.root = Some root && Sessions.in_turn s) in
      let may_be_in_turn root = in_turn_here root || stale_turn_in root in
      (* Whether the project has code to push: known once the mirror is set
         up (below). *)
      let has_code = ref (fun () -> false) in
      (* What is known of the code in a sandbox: once the links are made
         (below). *)
      let code_in = ref (fun ~root:_ _ -> Seed_hold.Not_known) in
      (* The shadow's gate on a destroy, set once the shadow is made below. *)
      let shadow_collect = ref None in
      (* The exporter's [export_tasks], set once it is made below: the
         shadow's comparisons decide the exports (80f2dfbq, B2b-1). *)
      let shadow_export = ref None in
      (* And the task rows' hooks (B2b-2a), from the same exporter. *)
      let shadow_rows = ref None in
      (* And the pull requests observed at the forge (B3: Pr_watch). *)
      let shadow_pr = ref None in
      let pr_source () = Option.value !shadow_pr ~default:Shadow.no_pr in
      let gate =
        {
          Sandbox.collect =
            (fun ~root ~destroy ->
              match !shadow_collect with Some f -> f ~root ~destroy | None -> `Kept "the shadow is not started yet");
          (* Before the shadow's first comparison: kept, nothing swept. *)
          keep =
            (fun ~root ~turn ~suspended ->
              match !shadow_t with Some sh -> Shadow.keep sh ~root ~turn ~suspended | None -> if suspended then As_it_is else Hold);
          candidate = (fun ~root -> match !shadow_t with Some sh -> Shadow.candidate sh root | None -> false);
          sweep = (fun () -> Option.bind !shadow_t Shadow.sweep);
        }
      in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let slot_purpose (s : Sessions.session) : Sandbox_rules.purpose =
            match s.kind with Own -> Work | Review -> Review s.round | Answer -> Answer
          in
          (* It keeps itself going (each pass guarded); called once, as
             it forks its event streams. *)
          Sandbox.run ~gate ?collect_hold ~collect:(if sb.spec.collect_volumes then `On else `Report)
            ~recreates:(Recreate_log.create ~file:(Some (Recreate_log.file_for ~state_file:sb.state_file)) ~log)
            ~log:(fun m -> log ("sandboxes: " ^ m))
            ~busy:(fun r ->
              may_be_in_turn r)
            (* A turn left running, too (q54awap0): on a done
               task no session is open, and [keep] lets go of a sandbox read
               busy three passes in a row: its agent, removed mid-turn. *)
            (* By slot (s1f4mb1t): a session of round 2's review keeps no
               sandbox of round 1's. A turn left running: whose sandbox it is
               in is not known, so every one of its task's. *)
            ~attached:(fun (s : Sandbox_rules.slot) ->
              Sessions.exists sessions (fun x -> x.link.root = Some s.task && slot_purpose x = s.purpose) || stale_turn_in s.task)
            ~code:(fun () -> !has_code ()) ~push
            ~code_in:(fun ~root r -> !code_in ~root r)
            ?held_said ?start_waits
            ~ended:(fun v ->
              let given_up kind = match Visits.owed ~me:me.handle kind v with Some o -> Visit_end.given_up t.visit_end o | None -> false in
              given_up Review || given_up Answer)
            ~wake ~cut_off ~sw ~clock ~client
            ~current:(fun () -> Option.value t.sandbox_spec ~default:spec)
            ~control:sb.control spec;
          `Stop_daemon);
      (* Each attach's epoch, higher than any earlier one's, this run's
         or an earlier host's: from the start time, in milliseconds. *)
      let epochs = Epoch.generator ~now:Unix.gettimeofday in
      (* The turns an earlier run left running, each with its owner. *)
      Runner.await_earlier_turns t.runner;
      let on_stale ~root id msg = Runner.on_stale t.runner ~root id msg in
      (* The server's identity (bcne8w4x): whose sandboxes are ours. An
         older server gives none: nothing is ours, nothing is stopped or
         removed (the reconciler says so). *)
      let server_id = match C.server_id client with Ok id -> id | Error e -> failwith (Format.asprintf "the server's identity: %a" C.pp_error e) in
      let sandboxes = Control_plane.of_task sb.control ~server:server_id ~project:config.project ~me:me.handle in
      (* The project's code (SPEC §10.4, Code): a mirror of its repository,
         and the sandboxes' copies of the base branch kept up to date. *)
      let dir = mirror_dir sb.state_file in
      let mirrors = Filename.dirname dir in
      let code = ref None and code_lock = Eio.Mutex.create () in
      (* The project's mirror: set up once, by one fiber at a time (the
         reconciler's pass and a session's attach could both be first); only
         a success is kept, so a failure (the network down) is tried again. *)
      (* Where the code is read (80f2dfbq, B1a): no repository only as the
         project's configuration says so; its mirror once made; else not
         ready. *)
      let get_source () =
        Eio.Mutex.use_ro code_lock @@ fun () ->
        match !code with
        | Some c -> Shadow.of_mirror c
        | None ->
            Shadow.source_of_project
              (Result.map_error (Format.asprintf "%a" C.pp_error) (C.project client config.project))
              ~mirror:(fun (r : V1.Project_info.repository) ->
                match Coalesce_fsutil.Dirs.make mirrors with
                | Error e ->
                    log ("the mirrors' directory: " ^ e);
                    Error ("the mirrors' directory: " ^ e)
                | Ok () -> (
                    let first, longest = fetch_retry in
                    let backoff = { Code.now = (fun () -> Eio.Time.now clock); first; longest; log } in
                    match Code.mirror ~isolated:t.git_isolated ~backoff ~git:t.git ~dir ~url:r.url ~branch:r.branch () with
                    | Ok c ->
                        code := Some c;
                        Ok c
                    | Error e ->
                        log ("the project's repository: " ^ Log_text.shown ~max:1000 e);
                        Error e))
      in
      let get_code () = Shadow.mirror_of (get_source ()) in
      (has_code := fun () -> Option.is_some (get_code ()));
      (* The typed value, always written (80f2dfbq, B1a: no shadow
         setting); today's fields still decide what B1b to B5 move. *)
      begin
        let sh =
          Shadow.create ~file:(Some (Filename.concat (Filename.dirname sb.state_file) "shadow-unknown-turns")) ~state_read:(Host_state.read state)
            ~log
        in
        shadow_t := Some sh;
        (shadow_collect :=
           Some
             (fun ~root ~destroy ->
               let code = get_source () in
               let fetch () = match Shadow.mirror_of code with Some c -> Code.fetch c | None -> Error "no mirror" in
               Shadow.collect ~pr:(pr_source ()) sh ~client ~control:sb.control ~project:config.project ~me:me.handle ~code ~fetch ~root ~destroy));
        Eio.Fiber.fork_daemon ~sw (fun () ->
            let rec loop () =
              let code = get_source () in
              let fetch () = match Shadow.mirror_of code with Some c -> Code.fetch c | None -> Error "no mirror" in
              (* Any turn left running, whatever its root. *)
              let earlier_turn () = Runner.any_stale_turn t.runner in
              let export ~root items = Option.iter (fun f -> f ~root items) !shadow_export in
              let rows = Option.value !shadow_rows ~default:Shadow.no_rows in
              Shadow.pass sh ~changed:poke ~export ~rows ~pr:(pr_source ()) ~client ~control:sb.control ~project:config.project ~me:me.handle ~code ~fetch ~busy:may_be_in_turn ~earlier_turn;
              Shadow.wait sh ~clock ~interval:profile_interval;
              loop ()
            in
            loop ())
      end;
      (* A done task's work out: export coalesce/<task> from the sandbox,
         check it, fetch it into the mirror and push it; then link it from
         the task and say so. The task's typed work records it (at the
         forge at the head pushed, or nothing to push), so that each task
         is exported once. *)
      (* Its pull request (SPEC §10.4, Pull requests): after a push, the
         open one for the branch, or a new one; the task's field [pr] says
         which. *)
      (* A task in review (SPEC §3.2) whose current round's work this host
         has not pushed yet (its typed work not at the forge for that round). *)
      (* The exports (Exporter), over their context. *)
      (* The workstreams' code (Workstream): their exports (Exporter) and
         their pull requests' following (Forge_follow). *)
      let ws : Workstream.t =
        {
          client;
          poster;
          project = config.project;
          me = me.handle;
          forge = sb.forge;
          code = get_code;
          views;
          feedback = (fun v text -> Starts.give_feedback t.starts v text);
          log;
        }
      in
      (* What leads a session's first prompt, now that the mirror and the forge
         are known: what became of its earlier work (76bc52rg), and where its
         pushed work is when its sandbox was made again with it beside the
         checkout (twfe5hap, row 8), or that its sandbox's branch lacks some
         of it (hwxkwtg1): read from the sandbox itself
         (upstream/coalesce/<id> there, and the local branch of that name), so
         nothing to remember, a restart forgetting nothing; said at each start
         while it holds. Made as the prompt goes, after its gate has brought
         in the branches owed ({!Attach_links.owed_in}, rtfvdnq5): one absent
         then was not pushed. What cannot be read holds the prompt: without
         it, the agent may start again from the base. Nothing to read without
         a repository; and its mirror not ready, a task whose work the board
         says was pushed waits for it. *)
      let pushed_beside ?code ~root (v : Task_view.t) =
        let ( let* ) = Result.bind in
        let branch = Code.Task_branch.of_task v.task.id in
        let b = (branch :> string) in
        let* rs = Result.map_error (fun e -> "its sandbox cannot be read: " ^ e) (sandboxes root) in
        let* r =
          Option.to_result ~none:"its sandbox is not running"
            (List.find_opt (fun (r : Control_plane.record) -> (not (Control_plane.is_visit r)) && Control_plane.State.is_running r.state) rs)
        in
        let* g = Result.map_error (fun e -> "its sandbox's git state cannot be read: " ^ e) (Control_plane.git_status sb.control r.id) in
        let local = Option.bind g (fun g -> List.assoc_opt b g.branches) and pushed = Option.bind g (fun g -> List.assoc_opt b g.upstream) in
        match (local, pushed, code) with
        | _, None, _ | Some _, Some _, None -> Ok None
        | None, Some _, _ ->
            Ok
              (Some
                 (Shown.literal
                    (Printf.sprintf
                       "Your earlier work on this task is not checked out: your pushed branch is beside what is, at upstream/%s. Start from it, not from the base: git switch -c %s upstream/%s."
                       b b b)))
        (* Its own branch, which may be behind what another pushed on it
           (hwxkwtg1). Not once that is gone from the repository: what became
           of it is said above. *)
        | Some local, Some pushed, Some c -> (
            let* there = Code.has_branch c branch in
            match if there then Earlier_work.standing c ~me:me.handle (Some v) ~local ~pushed else Has_it with
            | Has_it -> Ok None
            | Behind ->
                Ok
                  (Some
                     (Shown.literal
                        (Printf.sprintf
                           "Your branch %s is behind the work pushed on it, by another or from elsewhere, which is at upstream/%s. Take that in before going on: git switch %s && git merge --ff-only upstream/%s."
                           b b b b)))
            | May_lack_it ->
                Ok
                  (Some
                     (Shown.literal
                        (Printf.sprintf
                           "Work was pushed on your branch %s that it may not have, at upstream/%s. Look at: git log %s..upstream/%s. If it lists none, go on. If it lists commits, merge them before going on, and never rewrite what is pushed: git switch %s && git merge upstream/%s."
                           b b b b b b))))
      in
      (lead :=
         fun ~fresh ~root task ->
           let ( let* ) = Result.bind in
           let* v = Result.map_error (Format.asprintf "the task cannot be read: %a" C.pp_error) (C.task client config.project task) in
           let source = get_source () in
           match source with
           | No_repository -> Ok None
           | Not_ready why when Earlier_work.pushed_head v <> None -> Error ("the project's code is not known: " ^ why)
           | Mirror _ | Not_ready _ -> (
               let* earlier = Earlier_work.check ws ~fresh v in
               let* beside = match root with Some root -> pushed_beside ?code:(Shadow.mirror_of source) ~root v | None -> Ok None in
               let told () = Option.iter (fun (head, _) -> Earlier_work.mark ws v head) earlier in
               match List.filter_map Fun.id [ Option.map snd earlier; beside ] with
               | [] -> Ok None
               | l -> Ok (Some (Shown.concat (Shown.literal "\n\n") l, told))));
      let exporter =
        Exporter.create ?sponsor:me.sponsor ?push_retry ~on_outcome:poke_shadow ws ~server ~control:sb.control ~fs:(fs :> Eio.Fs.dir_ty Eio.Path.t)
          ~clock:(clock :> float Eio.Time.clock_ty Eio.Resource.t) ~sandboxes
      in
      (* The exports the typed comparison decides (80f2dfbq, B2b-1). *)
      shadow_export := Some (Exporter.export_tasks exporter);
      let pr_watch = Pr_watch.create ws ~clock:(clock :> float Eio.Time.clock_ty Eio.Resource.t) in
      shadow_pr := Some (fun ?gone v ~head -> Pr_watch.observe ?gone pr_watch v ~head);
      shadow_rows :=
        Some
          {
            Shadow.forge = (fun () -> Exporter.forge exporter);
            has_forge = Option.is_some sb.forge;
            now = (fun () -> Timestamp.of_unix_seconds (Eio.Time.now clock));
            notice_after = Exporter.notice_after exporter;
            push = Exporter.push_pending exporter;
            pull_request = (fun v head -> Exporter.open_pr exporter v ~head ~on_change:(Pr_watch.record pr_watch v.task.id));
            say = (fun v ~pr s -> Exporter.say exporter v ~pr s);
          };
      let following = Forge_follow.create ws in
      let follow_reviews () = Forge_follow.follow_reviews following in
      (* The tasks with a session in a sandbox, by its slot (twfe5hap, row 11):
         a workstream's, its root and the saved sessions of its own tasks
         whose root it is; a visit's, the visit's session alone. Never a
         session of the root's other sandbox. *)
      let slot_tasks ~root ~(purpose : Sandbox_rules.purpose) =
        let idx = Workstreams.index ~me:me.handle (views ()) in
        List.sort_uniq Id.compare
          (match purpose with
          | Work ->
              List.filter
                (fun st -> Id.equal (Sandbox_rules.root_of idx st) root && Session_open.kind_of t.opening st = Own)
                (root :: Runner.saved_tasks t.runner)
          | Review _ -> List.filter (fun st -> Session_open.kind_of t.opening st = Review) [ root ]
          | Answer -> List.filter (fun st -> Session_open.kind_of t.opening st = Answer) [ root ])
      in
      (* The workstreams' agents (Attach_links): what happens to sessions
         is the host's, given as functions. *)
      let links =
        Attach_links.create
          {
            control = sb.control;
            connect = (fun ~log ~state cfg -> Attach.connect ~log ~sw ~net ~clock ~state cfg);
            clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t);
            fs = (fs :> Eio.Fs.dir_ty Eio.Path.t);
            sw;
            epochs;
            me = me.handle;
            server = server_id;
            project = config.project;
            tasks;
            views;
            may_be_in_turn;
            code = get_code;
            expects_push = Push_expected.expects push;
            open_acp =
              (fun ~task ~conn ~epoch ~send ~receive ~on_gone ->
                Acp.over ~id_prefix:(Epoch.to_string epoch) ~on_stale:(on_stale ~root:task) ~on_gone ~sw ~send ~receive
                  ~on_update:(on_update ~conn) ~on_permission:(on_permission ~task:(Some task) ~conn)
                  ~on_mcp:(Session_open.on_mcp opening ~conn)
                  ~log:(agent_lines ~prefix:(Id.to_string task ^ ": agent: ") log)
                  ());
            (* The sessions an earlier run had in this workstream: their
               tools first (the relay replays their unanswered calls), and
               their turns over if this is another agent. *)
            prepare =
              (fun ~root ~purpose ~conn ->
                (* A review's tools: the round its sandbox is for, not the
                   task's as it is now (s1f4mb1t). *)
                let round = match purpose with Review r -> r | Work | Answer -> None in
                List.iter
                  (fun st ->
                    (match Runner.saved t.runner st with
                    | Some a when a.channel <> conn ->
                        (* Another agent: the earlier one's permission
                           request cannot come into it, whether a session is
                           then reopened, or opened, or not. *)
                        Runner.agent_gone t.runner st ~why:"another agent runs in its sandbox, which the earlier request cannot reach"
                    | _ -> ());
                    Session_open.register ?round ~kind:(Session_open.kind_of t.opening st) t.opening ~conn st)
                  (slot_tasks ~root ~purpose));
            on_no_agent =
              (fun ~root ~purpose -> List.iter (fun st -> Runner.agent_gone t.runner st ~why:"its agent is gone") (slot_tasks ~root ~purpose));
            on_link_end =
              (fun ~root ~ended link why ->
                log (Printf.sprintf "%s: %s" (Id.to_string root) why);
                Runner.link_ended t.runner link ended);
            held_wait;
            on_attached = (fun () -> Runner.wake_retry t.runner);
            log;
          }
      in
      code_in := Attach_links.code_in links;
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec loop () =
            Eio.Time.sleep clock sb.follow;
            (try follow_reviews () with Eio.Io _ as e -> log ("reviews: " ^ Printexc.to_string e));
            (* The mirror's pending refs no waiting push needs (xg1zbkm4). *)
            (try Exporter.sweep_pending exporter with Eio.Io _ as e -> log ("pending refs: " ^ Printexc.to_string e));
            (* Feedback waiting for its session: its agent asked for, so
               that the attach (once its sandbox runs) wakes the resume. *)
            List.iter (fun id -> ignore ((agents t).link_for id)) (Waiting.waiting t.waiting);
            (* Exports and the pushes waiting from the mirror are the task
               rows' (Shadow.pass, 80f2dfbq B2b-1 and B2b-2a): a turn's
               end, or an outcome, pokes it. The pull requests missing
               after their push stay here until B3. *)
            (* The pull requests are the task rows' too (F-2, B3b). *)
            (* Reviews it owes without a session yet (its sandbox was not
               running when asked, or the host restarted). *)
            List.iter
              (* It checks the bound before looking for a link: a review given
                 up starts no attach. *)
              (fun id -> if not (Sessions.mem t.sessions id) then Starts.start_review_session t.starts id ~acks:[])
              (Sandbox_rules.reviewing ~expects_push:(Push_expected.expects push) ~me:me.handle (views ()));
            (* Reviews waiting for their round's push (e576j2md): said
               once a round, after [push_wait], to the owner's sponsor. *)
            let now = Eio.Time.now clock in
            Id.Map.iter
              (fun id (v : Task_view.t) ->
                if
                  v.leaf
                  && Owed.awaiting_verdict ~me:me.handle v
                  && (not (Owed.pushed v))
                  && Push_expected.expects push v
                  && Push_wait.due push_waits ~now id ~round:v.task.round
                  && Visit_end.say_push_awaited t.visit_end v
                then Push_wait.told push_waits id ~round:v.task.round)
              (views ());
            (* Answers it owes without a session yet: the same, and also a
               question that outlived a review, which nothing notifies. (A
               local host has no such loop: it turns a question back when
               notified, the one way a question reaches it.) *)
            (* It looks for the link itself, only when a visit is needed (a
               question it turns back needs none). *)
            List.iter
              (fun id -> if not (Sessions.mem t.sessions id) then Starts.start_answer_session t.starts id ~acks:[])
              (Sandbox_rules.answering ~review_runs:(Starts.review_runs t.starts) ~me:me.handle (views ()));
            loop ()
          in
          forever log "the follow loop" loop);
      (* The base branch moving: the live sandboxes follow (only their
         upstream refs; the agent's work is never touched). *)
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec follow () =
            Eio.Time.sleep clock sb.follow;
            Attach_links.follow_main links;
            follow ()
          in
          forever log "following main" follow);
      (* Agents in sandboxes: the workspace volume, the work exported after
         each turn (SPEC §10.4, Code), nothing more once done. *)
      let agents : Agents.t =
        {
          protocol = Host_text.protocol ~sandboxes:true ~project:config.project ~me;
          reviews = true;
          answers = true;
          link_for = Attach_links.link_for links;
          owed_in = Attach_links.owed_in links;
          relink = Attach_links.relink links;
          idle = Attach_links.idle links;
          workdir = (fun _ -> Ok "/workspace");
          after_turn = (fun _ -> poke_shadow ());
          finished = (fun _ _ -> ());
          exclusive = { run = (fun _ f -> f ()) };
        }
      in
      log
        (Printf.sprintf "%s on %s, as %s: sessions in sandboxes on %s (epochs from %d)" config.project server
           (Handle.to_string me.handle) (Control_plane.base sb.control) (Epoch.start epochs));
      { agents; following = Some following }
  in
  Eio.Promise.resolve set_stack built;
  (* The principal's profile (§9.2, Profiles), followed, under the
     operator's ceilings (d1pma4vc): a new permission policy applies at once; new sandbox settings apply to the sandboxes
     created from then on (abscind fixes image, agent and egress at
     creation), which the running workstreams are told; another runtime or
     profile needs a restart. *)
  Option.iter
    (fun name ->
      (* What the operator's ceilings lowered or refused in the profile
         (d1pma4vc): logged, and said on the board to the sponsor, naming
         this host (principal and machine, as several hosts with other
         ceilings may follow one profile), once for each distinct set: at
         start, then at each change. *)
      let ceiling_said = ref [] in
      let say_lowered (p : Profile.t) lowered =
        if lowered <> !ceiling_said then begin
          ceiling_said := lowered;
          if lowered <> [] then begin
            let lines = List.map Ceiling.lowered_to_string lowered in
            log (Printf.sprintf "profile %s, under this host's ceilings: %s" p.name (String.concat "; " lines));
            let machine = try Unix.gethostname () with Unix.Unix_error _ -> "this machine" in
            ignore
              (errors t "ceiling notice"
                 (C.As_host.post poster config.project Entry.Project Message
                    (Printf.sprintf
                       "%s**Profile %s, under its operator's ceilings** on the host of %s on %s (%s):\n\n%s"
                       (match me.sponsor with Some h -> "@" ^ Handle.to_string h ^ " " | None -> "")
                       p.name (Handle.to_string me.handle) machine (Ceiling.describe config.ceiling)
                       (String.concat "\n" (List.map (fun l -> "- " ^ l) lines)))))
          end
        end
      in
      let current = ref (match C.profile client name with Ok p -> Some p | Error _ -> None) in
      Option.iter (fun p -> say_lowered p (snd (Ceiling.of_profile config.ceiling p))) !current;
      (* Why the profile cannot be followed now (invalid, csdm1w1t): said
         once for each reason, the host keeping what it has. *)
      let said = ref None in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec watch () =
            Eio.Time.sleep clock profile_interval;
            (match C.whoami client with
            | Ok p when p.profile <> Some name ->
                log
                  (Printf.sprintf "the principal's profile is now %s, not %s: restart the host to run as it says"
                     (Option.value p.profile ~default:"none") name)
            | Error _ -> ()
            | Ok _ -> (
                match (C.profile client name, !current) with
                | Ok n, Some o when n <> o ->
                    current := Some n;
                    (* Every setting through the ceilings, never a field of
                       the profile's as it is. *)
                    let ns, lowered = Ceiling.of_profile config.ceiling n in
                    let os, _ = Ceiling.of_profile config.ceiling o in
                    say_lowered n lowered;
                    if Ceiling.permissions ns <> Ceiling.permissions os then begin
                      t.policy := Ceiling.permissions ns;
                      log
                        (Printf.sprintf "profile %s: permissions %s, from now on" name
                           (Profile.policy_to_string (Ceiling.permissions ns :> Profile.policy)))
                    end;
                    if n.model <> o.model then begin
                      model := n.model;
                      t.sandbox_spec <- Option.map (fun (sp : Sandbox.config) -> { sp with model = n.model }) t.sandbox_spec;
                      log (Printf.sprintf "profile %s: model %s, for running sessions from their next turn" name
                             (Option.value n.model ~default:"(the agent's default)"));
                      Sessions.iter t.sessions (fun s -> if s.link.alive then Runner.apply_model t.runner s)
                    end;
                    if n.runtime <> o.runtime then
                      log (Printf.sprintf "profile %s: its runtime changed: restart the host to apply it" name);
                    (* A local command is the operator's (csdm1w1t): it
                       changes nothing, unless the host trusts the
                       profile's, and then at its next restart. *)
                    if n.command <> o.command then
                      log
                        (Printf.sprintf
                           "profile %s: its command changed: a host started with --trust-profile-command runs the new \
                            one at its next restart; otherwise this host's --exec is unchanged"
                           name);
                    (* The sandboxes' part only: a new policy alone is no
                       new sandbox setting. *)
                    if (not (Ceiling.same_sandbox ns os)) || n.agent <> o.agent then begin
                      t.sandbox_spec <-
                        Option.map (fun (s : Sandbox.config) -> { s with settings = ns; agent = n.agent }) t.sandbox_spec;
                      log (Printf.sprintf "profile %s: new sandbox settings, for the sandboxes created from now on" name);
                      (* The workstreams whose sandbox keeps the old ones. *)
                      Sessions.iter t.sessions
                        (fun s ->
                          match s.link.root with
                          | Some r when s.link.alive && Id.equal r s.task ->
                              ignore
                                (errors t "note"
                                   (C.As_host.post poster config.project (Entry.Task r) Note
                                      (Printf.sprintf
                                         "The profile **%s** changed its sandbox settings (image, agent or egress). This \
                                          workstream's sandbox keeps the old ones until it is recreated (when it is \
                                          suspended and resumed, or removed)."
                                         name)))
                          | _ -> ());
                      t.poke ()
                    end
                | Ok n, None -> current := Some n
                | Error e, _ ->
                    let why = Format.asprintf "%a" C.pp_error e in
                    if !said <> Some why then begin
                      said := Some why;
                      log (Printf.sprintf "profile %s: %s; the host keeps its settings meanwhile" name why)
                    end
                | Ok _, _ -> ()));
            watch ()
          in
          forever log "watching the profile" watch))
    config.profile;
  (* Sessions of an earlier run: the tasks this principal has in progress
     with a recorded session. *)
  (match
     C.tasks client config.project
       { C.no_filter with owner = Some me.handle; status = Some "in_progress" }
   with
  | Error e -> log (Format.asprintf "listing tasks in progress: %a" C.pp_error e)
  | Ok l ->
      List.iter
        (fun (v : Task_view.t) ->
          if v.task.hosted.session <> None then
            Starts.guarded_resume t.starts v.task.id (fun () -> ignore (Starts.resume_session t.starts v ~prompt:None ~acks:[])))
        l);
  (* What a turn left running delivered, kept until its session's resume
     (p313z66r): handled here at once, while that session is registered. The
     inbox looks again a second later: the session may have ended with its
     agent by then (its question asked, its sandbox suspended), and the
     assignment would start another. Not read: left to the inbox. *)
  let release task =
    match Delivery.delivered_on t.delivery task with
    | [] -> ()
    | ids ->
        let l =
          match C.inbox ~project:config.project client with
          | Ok l -> List.filter (fun (n : Notification.t) -> List.mem n.id ids) l
          | Error e ->
              log (Format.asprintf "%s: what its earlier turn delivered: %a" (Id.to_string task) C.pp_error e);
              []
        in
        Runner.release_delivered t.runner task;
        (* Not released (still awaited, or to be resumed): not started. *)
        List.iter (fun n -> if Delivery.start t.delivery n then handle_guarded t n) l
  in
  (* Held notifications, handled again from time to time. *)
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec retry () =
        (* Every [retry_every], or as soon as an agent becomes reachable. *)
        Delivery.await_retry t.delivery ~clock ~every:retry_every;
        (* Sessions of an earlier run whose agent was not reachable yet. *)
        let pending = Waiting.take_resumes t.waiting in
        List.iter
          (fun task ->
            Starts.guarded_resume t.starts task (fun () -> Starts.resume_pending t.starts task);
            release task)
          pending;
        List.iter (handle_guarded t) (Delivery.take_held t.delivery);
        retry ()
      in
      forever t.log "the retry loop" retry);
  let rec loop backoff =
    match C.inbox ~project:config.project ~wait:60 client with
    | Error (C.Api { status = 401; _ } as e) ->
        (* Its token revoked, or its principal disabled (SPEC §1.3): its
           sandboxes are suspended (the reconciler does it), then the host
           stops. What may still run is said here: the board refuses us. *)
        log (Format.asprintf "inbox: %a: no longer authorised; suspending the sandboxes, then stopping" C.pp_error e);
        if config.sandboxes <> None then begin
          let left = Cut_off.now cut_off in
          Cut_off.say_left log left;
          (* Not again at the next start. *)
          match (config.sandboxes, token) with
          | Some sb, Some token when Cut_off.settled left -> Last_access.remove ~log ~state_file:sb.state_file ~token
          | _ -> ()
        end;
        failwith "this host's principal is no longer authorised (token revoked, or disabled)"
    | Error e ->
        log (Format.asprintf "inbox: %a" C.pp_error e);
        Eio.Time.sleep clock backoff;
        loop (Float.min 60. (backoff *. 2.))
    | Ok l ->
        List.iter
          (fun (n : Notification.t) ->
            if Delivery.start t.delivery n then handle_guarded t n)
          l;
        (* Everything still in the inbox is being delivered: wait for new
           ones without spinning. *)
        if l <> [] && Delivery.all_tracked t.delivery l then
          Eio.Time.sleep clock 1.;
        loop 1.
  in
  loop 1.
