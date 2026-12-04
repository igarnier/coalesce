(* The agent dispatcher (SPEC §10.3), behind [coalesce watch --exec]. It
   works one principal's share of a project's task tree in dependency
   order: it claims each ready leaf (O5b), runs a command for it, and wakes
   up for more work on the inbox (long-poll, §6.3) and on a timer. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

(** A stop request (Ctrl-C, SIGTERM). [request] is safe to call from a
    signal handler. *)
module Stop = struct
  type t = { mutable requested : bool; cond : Eio.Condition.t }

  let create () = { requested = false; cond = Eio.Condition.create () }

  let request t =
    t.requested <- true;
    Eio.Condition.broadcast t.cond

  let requested t = t.requested
  let await t = Eio.Condition.loop_no_mutex t.cond (fun () -> if t.requested then Some () else None)
end

type selection =
  | Mine  (** ready leaves owned by the caller *)
  | Any_owner  (** ready [todo] leaves whatever their owner *)

type config = {
  project : string;
  select : selection;
  jobs : int;  (** commands running at the same time, ≥ 1 *)
  once : bool;  (** work until nothing is ready or running, then return *)
  resume : bool;  (** also run, once, ready leaves the caller already has in progress *)
  interval : float;  (** seconds between rescans without notifications *)
}

let config ?(select = Mine) ?(jobs = 1) ?(once = false) ?(resume = false) ?(interval = 60.) project =
  { project; select; jobs = max 1 jobs; once; resume; interval = Float.max 1. interval }

(** Runs the work for one claimed task and waits for it. [env] holds the
    variables to add to the inherited environment; when [stop] is
    requested, the runner should make the work end soon. *)
type runner = Task_view.t -> env:(string * string) list -> stop:Stop.t -> Eio.Process.exit_status

(* The dispatcher's environment, its COALESCE_* included: the command acts
   as the same principal (SPEC §10.3). *)
let child_env overrides = Child_env.make ~keep_credentials:true overrides

(** Run [command] with [/bin/sh -c], inheriting the standard streams and
    the working directory. On a stop request the command gets SIGTERM, then
    SIGKILL after [grace] seconds. *)
let shell ~process_mgr ~clock ?(grace = 10.) command : runner =
 fun _ ~env ~stop ->
  Eio.Switch.run @@ fun sw ->
  let p =
    Eio.Process.spawn ~sw process_mgr ~env:(child_env env) ~executable:"/bin/sh" [ "/bin/sh"; "-c"; command ]
  in
  Eio.Fiber.first
    (fun () -> Eio.Process.await p)
    (fun () ->
      Stop.await stop;
      Eio.Process.signal p Sys.sigterm;
      Eio.Time.sleep clock grace;
      Eio.Process.signal p Sys.sigkill;
      Eio.Process.await p)

type ending = Finished | Stopped | Host_online
type summary = { ran : int; failed : int; ended : ending }

(* Whether [me]'s agent host is online: it holds [me]'s lease (SPEC §9.2),
   as the server's presence says. *)
let host_online (l : Presence.t list) me = List.exists (fun (p : Presence.t) -> Handle.equal p.handle me && p.online) l

(* Why it refuses, or stops (acan3ace). *)
let host_online_text me =
  Printf.sprintf
    "%s's agent host is online: a dispatcher and an agent host of one principal would both work its tasks (SPEC §10.3); \
     stop one of them (a host that stopped shows online until its lease lapses, at most 60 s)"
    (Handle.to_string me)

let describe_status = function
  | `Exited n -> Printf.sprintf "exited with status %d" n
  | `Signaled s ->
      let name =
        if s = Sys.sigterm then "SIGTERM"
        else if s = Sys.sigkill then "SIGKILL"
        else if s = Sys.sigint then "SIGINT"
        else string_of_int s
      in
      "was killed by signal " ^ name

(* Any exception from a client call is a transport problem. *)
let guard f =
  match f () with
  | r -> r
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception e -> Error (C.Transport (Printexc.to_string e))

let is_transient = function C.Transport _ | C.Decode _ -> true | C.Api e -> e.status >= 500
let is_auth = function C.Api e -> e.status = 401 || e.status = 403 | _ -> false
let next_backoff d = Float.min 60. (d *. 2.)

(* In [once] mode, a call is retried this many times before giving up. *)
let max_attempts = 6

(* The sink: escaped and bounded, one line (a837m2e8). *)
let default_log = Log_text.sink ~prefix:"coalesce watch: "

(** Work the tree (SPEC §10.3) until [config.once] finds nothing left, a
    stop is requested, or an error that retrying cannot fix (bad token,
    unknown project, or with [once] a server that stays unreachable).
    [retry_delay] is the first delay of the exponential backoff. *)
let run ~clock ~(client : C.t) ?(log = default_log) ?(stop = Stop.create ()) ?(retry_delay = 1.) config
    (runner : runner) =
  let logf fmt = Format.kasprintf log fmt in
  let p = config.project in
  let pause d = Eio.Fiber.first (fun () -> Eio.Time.sleep clock d) (fun () -> Stop.await stop) in
  (* Retry [f] on transient errors with exponential backoff: forever in the
     long-running mode, [max_attempts] times with [once]. *)
  let retrying what f =
    let rec go attempt delay =
      match guard f with
      | Ok x -> Ok x
      | Error e when is_transient e && (not (Stop.requested stop)) && ((not config.once) || attempt < max_attempts) ->
          logf "%s: %a; retrying in %.0fs" what C.pp_error e delay;
          pause delay;
          go (attempt + 1) (next_backoff delay)
      | Error e -> Error e
    in
    go 1 retry_delay
  in
  match retrying "whoami" (fun () -> C.whoami client) with
  | Error e -> if Stop.requested stop then Ok { ran = 0; failed = 0; ended = Stopped } else Error e
  | Ok principal -> (
      let me = principal.handle in
      (* One runner per principal (acan3ace): none while its agent host is
         online, at the start and at each pass (below). *)
      match retrying "presence" (fun () -> C.presence client) with
      | Error e -> if Stop.requested stop then Ok { ran = 0; failed = 0; ended = Stopped } else Error e
      | Ok l when host_online l me ->
          logf "refusing: %s" (host_online_text me);
          Ok { ran = 0; failed = 0; ended = Host_online }
      | Ok _ ->
      let host_came = ref false in
      let running = Hashtbl.create 8 in
      let tried = ref Id.Set.empty and skip = ref Id.Set.empty in
      let ran = ref 0 and failed = ref 0 in
      let kicked = ref false and kick = Eio.Condition.create () in
      let wake () =
        kicked := true;
        Eio.Condition.broadcast kick
      in
      let base_env =
        [ ("COALESCE_PROJECT", p); ("COALESCE_SERVER", C.server client) ]
        @ match C.token_for_child client with Some t -> [ ("COALESCE_TOKEN", t) ] | None -> []
      in
      let note id text =
        match retrying "recording an entry" (fun () -> C.post client p (Entry.Task id) Entry.Note text) with
        | Ok _ -> ()
        | Error e -> logf "%s: could not record %S: %a" (Id.to_string id) text C.pp_error e
      in
      (* Run the command for a claimed task in its own fiber. *)
      let execute ~sw (v : Task_view.t) =
        let id = v.task.id in
        let ids = Id.to_string id in
        Hashtbl.replace running id ();
        tried := Id.Set.add id !tried;
        incr ran;
        Eio.Fiber.fork ~sw @@ fun () ->
        Fun.protect ~finally:(fun () ->
            Hashtbl.remove running id;
            wake ())
        @@ fun () ->
        logf "%s: running (%s)" ids v.task.title;
        let status =
          match runner v ~env:(("COALESCE_TASK", ids) :: base_env) ~stop with
          | s -> Ok s
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          | exception e -> Error (Printexc.to_string e)
        in
        match status with
        | Ok (`Exited 0) -> (
            logf "%s: the command succeeded" ids;
            match guard (fun () -> C.task client p id) with
            | Ok t when Eff.is_terminal t.effective_status -> ()
            | Ok t ->
                note id
                  (Printf.sprintf
                     "`coalesce watch`: the command exited successfully, but the task is still %s."
                     (Eff.to_string t.effective_status))
            | Error _ -> ())
        | Ok s ->
            incr failed;
            let interrupted = Stop.requested stop in
            logf "%s: the command %s%s" ids (describe_status s) (if interrupted then " (stopping)" else "");
            note id
              (Printf.sprintf
                 "`coalesce watch`: the command %s%s. The task stays in progress: the dispatcher does not \
                  run it again, except when restarted with `--resume`."
                 (describe_status s)
                 (if not interrupted then ""
                  else if !host_came then ", interrupted because its principal's agent host came online"
                  else ", interrupted because the dispatcher was stopped"))
        | Error m ->
            incr failed;
            logf "%s: could not run the command: %s" ids m;
            note id
              (Printf.sprintf
                 "`coalesce watch`: could not run the command: %s. The task stays in progress." m)
      in
      let claim (v : Task_view.t) =
        let id = v.task.id in
        let rec go attempt delay retried =
          match guard (fun () -> C.claim client p id ~steal:false) with
          | Ok { revision = Some _; task = Some v } -> `Claimed v
          (* A no-op: the caller already has it in progress, maybe through
             our own earlier attempt whose response was lost. *)
          | Ok { revision = None; task = Some v } -> if retried then `Claimed v else `Lost "it is already in progress"
          | Ok { task = None; _ } -> `Skip "the task is gone"
          | Error (C.Api { status = 409; _ }) -> `Lost "someone else claimed it first"
          | Error e when is_auth e -> `Fatal e
          | Error e when is_transient e && (not (Stop.requested stop)) && ((not config.once) || attempt < max_attempts)
            ->
              logf "%s: claim: %a; retrying in %.0fs" (Id.to_string id) C.pp_error e delay;
              pause delay;
              go (attempt + 1) (next_backoff delay) true
          | Error e when is_transient e -> `Fatal e
          | Error e -> `Skip (Format.asprintf "%a" C.pp_error e)
        in
        go 1 retry_delay false
      in
      let candidates tasks =
        List.filter
          (fun (v : Task_view.t) ->
            let id = v.task.id in
            v.leaf
            && Task_view.is_ready v.readiness
            && (not (Hashtbl.mem running id))
            && (not (Id.Set.mem id !skip))
            &&
            match (Task.status v.task) with
            | Todo -> not (config.once && Id.Set.mem id !tried)
            | In_progress -> config.resume && Handle.equal v.task.owner me && not (Id.Set.mem id !tried)
            | In_review | Done | Cancelled | Open -> false)
          tasks
        |> List.stable_sort (fun (a : Task_view.t) (b : Task_view.t) ->
               match compare a.task.priority b.task.priority with 0 -> Id.compare a.task.id b.task.id | c -> c)
      in
      (* Claim and start candidates while there are free slots. Returns
         how many were started. *)
      let rec start_some ~sw started = function
        | [] -> Ok started
        | _ when Hashtbl.length running >= config.jobs || Stop.requested stop -> Ok started
        | (v : Task_view.t) :: rest -> (
            let ids = Id.to_string v.task.id in
            if (Task.status v.task) = In_progress then begin
              logf "%s: resuming" ids;
              execute ~sw v;
              start_some ~sw (started + 1) rest
            end
            else
              match claim v with
              | `Claimed v ->
                  execute ~sw v;
                  start_some ~sw (started + 1) rest
              | `Lost why ->
                  logf "%s: skipped: %s" ids why;
                  start_some ~sw started rest
              | `Skip why ->
                  logf "%s: skipped: %s" ids why;
                  skip := Id.Set.add v.task.id !skip;
                  start_some ~sw started rest
              | `Fatal e -> Error e)
      in
      let wait_event timeout =
        if not !kicked then
          Eio.Fiber.any
            [
              (fun () -> Eio.Condition.loop_no_mutex kick (fun () -> if !kicked then Some () else None));
              (fun () -> Stop.await stop);
              (fun () -> Eio.Time.sleep clock timeout);
            ]
      in
      let owner = match config.select with Mine -> Some me | Any_owner -> None in
      let rec loop ~sw =
        if Stop.requested stop then Ok ()
        else begin
          kicked := false;
          (* Its agent host come online: stop as a signal does. Presence
             unread: retried like any read (each retry logged, nothing
             claimed meanwhile; a rejected token, fatal). *)
          match retrying "presence" (fun () -> C.presence client) with
          | Error e -> Error e
          | Ok l when host_online l me ->
              logf "stopping: %s" (host_online_text me);
              host_came := true;
              Stop.request stop;
              Ok ()
          | Ok _ ->
          match
            retrying "listing ready tasks" (fun () ->
                C.tasks client p { C.no_filter with readiness = Some State.Readiness.Ready; leaf = Some true; owner })
          with
          | Error e -> Error e
          | Ok tasks -> (
              match start_some ~sw 0 (candidates tasks) with
              | Error e -> Error e
              | Ok started ->
                  if config.once && started = 0 && Hashtbl.length running = 0 then Ok ()
                  else begin
                    wait_event config.interval;
                    loop ~sw
                  end)
        end
      in
      (* Scheduling notifications, which mean "maybe more work": consumed
         and acknowledged. The rest (messages, mentions, broken or reopened
         prerequisites, lost tasks) is left for the agent and the humans. *)
      let consumed (n : Notification.t) =
        n.project = p
        &&
        let open Event.Name in
        match n.kind with
        | Known (Task_ready | Prereq_done) -> true
        | Known Owner_changed -> List.assoc_opt "owner" n.fields = Some (Handle.to_string me)
        | Known
            ( Prereq_cancelled | Prereq_reopened | Task_done | Task_cancelled | Task_edited | Replied | Closed
            | Message_posted | Mentioned | Asked | Review_task_changed | Review_requested )
        | Unknown _ ->
            false
      in
      let rec poll delay =
        let wait = max 1 (min 300 (int_of_float config.interval)) in
        match
          guard (fun () ->
              Eio.Time.with_timeout_exn clock (float_of_int wait +. 30.) (fun () -> C.inbox ~project:p ~wait client))
        with
        | Error e ->
            logf "inbox: %a; retrying in %.0fs" C.pp_error e delay;
            Eio.Time.sleep clock delay;
            poll (next_backoff delay)
        | Ok l ->
            let mine, others = List.partition consumed l in
            if mine <> [] then begin
              wake ();
              ignore (guard (fun () -> C.ack client (`Ids (List.map (fun (n : Notification.t) -> n.id) mine))))
            end;
            (* Unacknowledged notifications make the long-poll return at
               once: fall back to polling. *)
            if others <> [] then Eio.Time.sleep clock (Float.min config.interval 5.);
            poll retry_delay
      in
      logf "watching project %s as %s%s" p (Handle.to_string me) (if config.once then " (once)" else "");
      let fatal =
        Eio.Switch.run @@ fun sw ->
        if not config.once then Eio.Fiber.fork_daemon ~sw (fun () -> poll retry_delay);
        let fatal =
          match loop ~sw with
          | Error e when not (Stop.requested stop) ->
              (* Give up: stop the running commands too. *)
              logf "giving up: %a" C.pp_error e;
              Stop.request stop;
              Some e
          | _ -> None
        in
        if Hashtbl.length running > 0 then logf "waiting for %d running command(s)" (Hashtbl.length running);
        fatal
      in
      match fatal with
      | Some e -> Error e
      | None ->
          let ended = if !host_came then Host_online else if Stop.requested stop then Stopped else Finished in
          Ok { ran = !ran; failed = !failed; ended })
